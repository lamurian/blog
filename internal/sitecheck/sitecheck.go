// Package sitecheck checks a built site for the faults that the quality bar
// forbids: broken internal links and anchors, email addresses, links that
// escape the base path, and forbidden strings.
//
// Run it against a build, with absolute paths, and without the test cache,
// which does not notice changes outside the module:
//
//	SITE_DIR=/path/to/public SITE_BASE=/blog/ SITE_FORBID=/path/to/list \
//	  go test -count=1 ./internal/sitecheck
//
// Known limits, where a fault can pass:
//   - a deck's code spans are found by pairing backticks, which is rougher than
//     remark, so a link next to a stray backtick can be skipped;
//   - JavaScript string escapes are not decoded;
//   - a forbidden string split by block or unlisted tags is not found;
//   - links in sitemap.xml and in og:image and similar meta tags are not
//     checked;
//   - accents are folded for Latin letters only, so other scripts match only
//     when both sides are composed the same way.
package sitecheck

import (
	"bytes"
	"encoding/json"
	"fmt"
	"html"
	"io/fs"
	"net/url"
	"os"
	"path"
	"path/filepath"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"unicode"
	"unicode/utf8"

	sitetext "github.com/lamurian/blog/internal/text"
)

const (
	ruleLink   = "broken internal link"
	ruleAnchor = "broken anchor"
	ruleEscape = "link escapes SITE_BASE"
	ruleEmail  = "email address"
	ruleForbid = "forbidden string"

	maxListed = 50
)

var rules = []string{ruleLink, ruleAnchor, ruleEscape, ruleEmail, ruleForbid}

type fault struct{ rule, file, detail string }

// link is a reference as written in a file.
type link struct {
	ref string
	css bool // from a style sheet, where "#x" does not name a part of the file
}

type page struct {
	links   []link
	anchors map[string]bool
	slides  int // number of slides of a remark deck
}

type checker struct {
	base   string // "/" or "/blog/"
	host   string // the site's own host, from the home page's canonical link
	files  map[string]bool
	pages  map[string]*page
	forbid *matcher
	faults []fault
	seen   map[fault]bool
}

func (c *checker) add(rule, file, detail string) {
	f := fault{rule, file, detail}
	if !c.seen[f] {
		c.seen[f] = true
		c.faults = append(c.faults, f)
	}
}

// check reads the site in dir, served under the path base.
func check(dir, base string, forbid *matcher) ([]fault, error) {
	c := &checker{
		base:   "/" + strings.Trim(base, "/") + "/",
		files:  map[string]bool{},
		pages:  map[string]*page{},
		forbid: forbid,
		seen:   map[fault]bool{},
	}
	if c.base == "//" {
		c.base = "/"
	}
	var names []string
	err := filepath.WalkDir(dir, func(p string, d fs.DirEntry, err error) error {
		if err != nil || d.IsDir() {
			return err
		}
		rel, err := filepath.Rel(dir, p)
		rel = filepath.ToSlash(rel)
		names = append(names, rel)
		c.files[rel] = true
		return err
	})
	if err != nil {
		return nil, err
	}
	for _, name := range names {
		data, err := os.ReadFile(filepath.Join(dir, filepath.FromSlash(name)))
		if err != nil {
			return nil, err
		}
		c.read(name, data)
	}
	if !c.files["index.html"] {
		return nil, fmt.Errorf("no index.html in SITE_DIR")
	}
	// Without it, absolute links to the site itself would pass unchecked.
	if c.host == "" {
		return nil, fmt.Errorf("index.html has no canonical link with a host, so the site's own host is unknown")
	}
	for _, name := range names {
		if p := c.pages[name]; p != nil {
			for _, l := range p.links {
				c.resolve(name, l)
			}
		}
	}
	return c.faults, nil
}

// textFiles are read as text whatever their content.
var textFiles = map[string]bool{
	".html": true, ".htm": true, ".css": true, ".js": true, ".json": true, ".xml": true,
	".svg": true, ".map": true, ".txt": true, ".md": true, ".csv": true, ".tsv": true,
	".r": true, ".rmd": true, ".rmarkdown": true,
}

// read collects the links and anchors of one file and checks its name and text.
func (c *checker) read(name string, data []byte) {
	c.content(name, name)
	ext := strings.ToLower(path.Ext(name))
	if !textFiles[ext] && bytes.IndexByte(data[:min(len(data), 8000)], 0) >= 0 {
		return // binary
	}
	// Dropping NUL also makes plain UTF-16 text readable.
	text := strings.ReplaceAll(string(data), "\x00", "")
	switch ext {
	case ".html", ".htm":
		c.readHTML(name, text)
		return
	case ".css":
		c.pages[name] = &page{links: cssLinks(text, true)}
	case ".json":
		var v any
		if json.Unmarshal([]byte(text), &v) == nil {
			eachString(v, func(s string) { c.content(name, s) })
		}
	}
	c.content(name, html.UnescapeString(text))
}

// content checks one decoded piece of a file's text.
func (c *checker) content(name, s string) {
	c.emails(name, s)
	c.forbidden(name, s)
}

func eachString(v any, f func(string)) {
	switch v := v.(type) {
	case string:
		f(v)
	case []any:
		for _, e := range v {
			eachString(e, f)
		}
	case map[string]any:
		for k, e := range v {
			f(k)
			eachString(e, f)
		}
	}
}

// Elements that do not split a word in the visible text.
var inline = map[string]bool{
	"a": true, "abbr": true, "b": true, "bdi": true, "code": true, "em": true, "i": true,
	"mark": true, "small": true, "span": true, "strong": true, "sub": true, "sup": true,
	"u": true, "wbr": true,
}

func (c *checker) readHTML(name, src string) {
	p := &page{anchors: map[string]bool{}}
	c.pages[name] = p
	var visible strings.Builder
	raw := []byte(src)
	deck := ""
	for _, t := range tokenize(src) {
		switch t.kind {
		case textToken:
			switch t.name {
			case "script":
			case "style":
				p.links = append(p.links, cssLinks(t.text, false)...)
			default:
				visible.WriteString(t.text)
				if t.name == "textarea" && t.id == "source" {
					deck = t.text
				}
			}
			continue
		case startTag:
			p.element(t)
			if name == "index.html" && t.name == "link" && strings.EqualFold(t.get("rel"), "canonical") {
				if u, err := url.Parse(t.get("href")); err == nil {
					c.host = u.Host
				}
			}
			for _, a := range t.attrs {
				v := a.value
				// An address is allowed in the destination of a mailto link,
				// and only there.
				if (t.name == "a" || t.name == "area") && a.name == "href" &&
					strings.HasPrefix(strings.ToLower(strings.TrimSpace(v)), "mailto:") {
					for i := a.start; i < a.end; i++ {
						raw[i] = ' '
					}
					c.forbidden(name, v)
					if d, err := url.PathUnescape(v); err == nil {
						c.forbidden(name, d)
					}
					continue
				}
				c.content(name, v)
				if d, err := url.PathUnescape(v); err == nil && d != v {
					c.content(name, d)
				}
			}
		}
		if !inline[t.name] && t.kind != commentToken {
			visible.WriteByte('\n')
		}
	}
	if deck != "" {
		p.deck(deck)
	}
	c.content(name, html.UnescapeString(string(raw)))
	c.content(name, visible.String())
}

// element records the anchors and links of a start tag.
func (p *page) element(t token) {
	for _, a := range t.attrs {
		switch a.name {
		case "id":
			p.anchors[a.value] = true
		case "name":
			if t.name != "meta" {
				p.anchors[a.value] = true
			}
		case "href", "xlink:href", "src", "poster", "action":
			p.links = append(p.links, link{ref: a.value})
		case "data":
			if t.name == "object" {
				p.links = append(p.links, link{ref: a.value})
			}
		case "srcset":
			for _, u := range srcset(a.value) {
				p.links = append(p.links, link{ref: u})
			}
		case "style":
			p.links = append(p.links, cssLinks(a.value, false)...)
		case "content":
			if t.name == "meta" && strings.EqualFold(t.get("http-equiv"), "refresh") {
				if m := refreshURL.FindStringSubmatch(a.value); m != nil {
					p.links = append(p.links, link{ref: strings.Trim(m[1], `"' `)})
				}
			}
		}
	}
}

var (
	refreshURL = regexp.MustCompile(`(?i)^\s*[\d.]+\s*[;,]\s*url\s*=\s*(.*)$`)
	cssComment = regexp.MustCompile(`(?s)/\*.*?\*/`)
	cssURL     = regexp.MustCompile(`(?i)\burl\(\s*(?:"([^"]*)"|'([^']*)'|([^)"'\s]*))\s*\)`)
)

func cssLinks(s string, sheet bool) (links []link) {
	for _, m := range cssURL.FindAllStringSubmatch(cssComment.ReplaceAllString(s, " "), -1) {
		links = append(links, link{ref: m[1] + m[2] + m[3], css: sheet})
	}
	return links
}

// srcset returns the URLs of a srcset value. A URL may hold commas.
func srcset(s string) (urls []string) {
	for {
		s = strings.TrimLeft(s, " \t\r\n\f,")
		if s == "" {
			return urls
		}
		i := strings.IndexAny(s, " \t\r\n\f")
		if i < 0 {
			i = len(s)
		}
		u := s[:i]
		s = s[i:]
		if t := strings.TrimRight(u, ","); t != u {
			urls = append(urls, t)
			continue
		}
		urls = append(urls, u)
		if i = strings.IndexByte(s, ','); i < 0 {
			return urls
		}
		s = s[i:]
	}
}

var (
	codeFence     = regexp.MustCompile("^\\s*(```+|~~~+)")
	codeSpan      = regexp.MustCompile("`[^`]*`")
	htmlComment   = regexp.MustCompile(`(?s)<!--.*?-->`)
	slideBreak    = regexp.MustCompile(`(?m)^---?[ \t\r]*$`)
	slideProperty = regexp.MustCompile(`^\s*([-\w]+):(.*)$`)
	referenceLink = regexp.MustCompile(`(?m)^ {0,3}\[[^\]\n]+\]:[ \t]*<?([^\s>]+)`)
)

// deck adds what remark makes of a deck's source in the browser: its links,
// its slide names and its slide numbers.
func (p *page) deck(src string) {
	var b strings.Builder
	fence := ""
	for _, line := range strings.SplitAfter(src, "\n") {
		m := codeFence.FindStringSubmatch(line)
		switch {
		case fence == "" && m != nil:
			fence = m[1]
		case fence == "":
			b.WriteString(line)
		case m != nil && strings.HasPrefix(m[1], fence):
			fence = ""
		}
	}
	src = htmlComment.ReplaceAllString(codeSpan.ReplaceAllString(b.String(), " "), " ")

	for _, slide := range slideBreak.Split(src, -1) {
		counted := true
		for _, line := range strings.Split(strings.TrimLeftFunc(slide, unicode.IsSpace), "\n") {
			m := slideProperty.FindStringSubmatch(strings.TrimRight(line, "\r"))
			if m == nil {
				break
			}
			key, value := m[1], strings.TrimSpace(m[2])
			if key == "name" {
				p.anchors[value] = true
			}
			// remark shows neither layout nor excluded slides.
			if (key == "layout" || key == "exclude") && value == "true" {
				counted = false
			}
		}
		if counted {
			p.slides++
		}
	}
	for _, t := range tokenize(src) {
		if t.kind == startTag {
			p.element(t)
		}
	}
	for rest := src; ; {
		i := strings.Index(rest, "](")
		if i < 0 {
			break
		}
		rest = rest[i+2:]
		p.links = append(p.links, link{ref: destination(rest)})
	}
	for _, m := range referenceLink.FindAllStringSubmatch(src, -1) {
		p.links = append(p.links, link{ref: m[1]})
	}
	p.links = append(p.links, cssLinks(src, false)...)
}

// destination reads a Markdown link destination, which may hold paired
// parentheses, from the text after "](".
func destination(s string) string {
	s = strings.TrimLeft(s, " \t")
	if strings.HasPrefix(s, "<") {
		d, _, _ := strings.Cut(s[1:], ">")
		return d
	}
	depth := 0
	for i, r := range s {
		switch {
		case r == '(':
			depth++
		case r == ')' && depth > 0:
			depth--
		case r == ')' || unicode.IsSpace(r):
			return s[:i]
		}
	}
	return s
}

// resolve checks one link of the file name.
func (c *checker) resolve(name string, l link) {
	ref := strings.Trim(l.ref, " \t\r\n\f")
	u, err := url.Parse(ref)
	if err != nil {
		c.add(ruleLink, name, ref+" (not a URL)")
		return
	}
	switch u.Scheme {
	case "":
		if u.Host != "" && !strings.EqualFold(u.Host, c.host) {
			return
		}
	case "http", "https":
		if !strings.EqualFold(u.Host, c.host) {
			return
		}
	default:
		return // mailto, tel, data and the like
	}
	if l.css && strings.HasPrefix(ref, "#") {
		return
	}
	from := &url.URL{Scheme: "https", Host: c.host, Path: c.base + name}
	if strings.HasSuffix(from.Path, "/index.html") {
		from.Path = strings.TrimSuffix(from.Path, "index.html")
	}
	abs := from.ResolveReference(u)
	p := abs.Path
	if p == "" || p+"/" == c.base {
		p = c.base
	}
	rel, ok := strings.CutPrefix(p, c.base)
	if !ok {
		c.add(ruleEscape, name, ref)
		return
	}
	switch {
	case rel == "" || strings.HasSuffix(rel, "/"):
		rel += "index.html"
	case !c.files[rel]:
		rel += "/index.html" // a directory
	}
	if !c.files[rel] {
		c.add(ruleLink, name, ref)
		return
	}
	target, fragment := c.pages[rel], abs.Fragment
	// Only HTML pages have anchors. "#top" always works, and ":~:" starts a
	// text fragment.
	if target == nil || target.anchors == nil || fragment == "" ||
		strings.EqualFold(fragment, "top") || strings.HasPrefix(fragment, ":~:") || target.anchors[fragment] {
		return
	}
	if n, err := strconv.Atoi(fragment); err == nil && n >= 1 && n <= target.slides && strconv.Itoa(n) == fragment {
		return
	}
	c.add(ruleAnchor, name, ref)
}

// address is the pattern of testdata/README.md, without its version exemption.
var address = func() *regexp.Regexp {
	const (
		at    = `(?:\\*@|&#0*64;|&#[xX]0*40;|&commat;)`
		dot   = `(?:\\*\.|&#0*46;|&#[xX]0*2[eE];|&period;)`
		atom  = `(?:[\p{L}\p{M}\p{N}_%+-]|\\+[_%+-]|` + dot + `)+`
		label = `(?:[\p{L}\p{M}\p{N}-]|\\+-)+`
	)
	return regexp.MustCompile(`(?:` + atom + `')*` + atom + at + `(?:` + label + dot + `)+\p{L}[\p{L}\p{M}]+[\p{L}\p{M}\p{N}-]*`)
}()

// decode undoes entities, however often they were escaped, and the
// percent-encoded "@" of a URL.
func decode(s string) string {
	for strings.ContainsRune(s, '&') {
		d := html.UnescapeString(s)
		if d == s {
			break
		}
		s = d
	}
	return strings.ReplaceAll(s, "%40", "@")
}

// emails reports the addresses in a text. An address holds no space, so only
// the words around each "@" are matched, which keeps large sites fast.
func (c *checker) emails(name, s string) {
	const space = " \t\r\n\f"
	s = decode(s)
	for {
		i := strings.IndexByte(s, '@')
		if i < 0 {
			return
		}
		start := strings.LastIndexAny(s[:i], space) + 1
		end := strings.IndexAny(s[i:], space)
		if end < 0 {
			end = len(s) - i
		}
		for _, m := range address.FindAllString(s[start:i+end], -1) {
			c.add(ruleEmail, name, mask(m))
		}
		s = s[i+end:]
	}
}

var lastLabel = regexp.MustCompile(`\.[\p{L}\p{M}\p{N}-]+$`)

// mask hides an address, so that a public log does not publish it. An address
// may write its dots as entities, so it need not hold a ".".
func mask(s string) string {
	first, _ := utf8.DecodeRuneInString(s)
	return string(first) + "***@***" + lastLabel.FindString(s)
}

// hideEmails masks the addresses in text that is about to be printed.
func hideEmails(s string) string {
	if d := decode(s); address.MatchString(d) {
		return address.ReplaceAllStringFunc(d, mask)
	}
	return s
}

func (c *checker) forbidden(name, s string) {
	if c.forbid.empty() {
		return
	}
	c.forbid.find(normalize(s), func(line, _, _ int) {
		c.add(ruleForbid, name, fmt.Sprintf("SITE_FORBID line %d", line))
	})
}

// normalize makes matching ignore how a string is typed or typeset: case, line
// wrapping and kinds of space, accents composed or not, invisible characters,
// and Hugo's typographer, which curls quotes and turns "--", "---" and "..."
// into single characters.
func normalize(s string) string {
	var b strings.Builder
	b.Grow(len(s))
	dash := false
	for _, r := range strings.ToLower(s) {
		switch {
		case r == '\u00ad' || r >= '\u200b' && r <= '\u200d' || r == '\u2060' || r == '\ufeff':
			continue // soft hyphen and zero-width characters
		case r >= '\u0300' && r <= '\u036f':
			continue // combining accents
		case r == '-' || r >= '\u2010' && r <= '\u2015' || r == '\u2212':
			if !dash {
				b.WriteByte('-')
			}
			dash = true
			continue
		}
		dash = false
		if t, ok := typeset[r]; ok {
			b.WriteString(t)
		} else {
			b.WriteRune(r)
		}
	}
	return strings.Join(strings.Fields(b.String()), " ")
}

// typeset maps characters to their plain form: punctuation that Hugo renders,
// and precomposed Latin letters to the letter without its accent.
var typeset = func() map[rune]string {
	m := map[rune]string{'‘': "'", '’': "'", '“': `"`, '”': `"`, '«': "<<", '»': ">>", '…': "..."}
	for r := rune(0x80); r < 0x2000; r++ {
		if unicode.IsLower(r) {
			if base := sitetext.Slug(string(r)); len(base) == 1 {
				m[r] = base
			}
		}
	}
	return m
}()

type pattern struct {
	text string
	line int
}

// matcher finds many strings in one pass, by their first two bytes.
type matcher struct {
	buckets map[uint16][]pattern
	used    [1 << 16]bool
	short   []pattern // single bytes
}

// newMatcher takes the content of the SITE_FORBID file.
func newMatcher(list string) *matcher {
	m := &matcher{buckets: map[uint16][]pattern{}}
	for i, line := range strings.Split(list, "\n") {
		p := pattern{normalize(strings.TrimPrefix(line, "\ufeff")), i + 1}
		switch {
		case p.text == "":
		case len(p.text) == 1:
			m.short = append(m.short, p)
		default:
			k := uint16(p.text[0])<<8 | uint16(p.text[1])
			m.buckets[k] = append(m.buckets[k], p)
			m.used[k] = true
		}
	}
	return m
}

func (m *matcher) empty() bool { return m == nil || len(m.buckets)+len(m.short) == 0 }

func (m *matcher) find(s string, hit func(line, from, to int)) {
	for i := 0; i+1 < len(s); i++ {
		if k := uint16(s[i])<<8 | uint16(s[i+1]); m.used[k] {
			for _, p := range m.buckets[k] {
				if strings.HasPrefix(s[i:], p.text) {
					hit(p.line, i, i+len(p.text))
				}
			}
		}
	}
	for _, p := range m.short {
		if i := strings.Index(s, p.text); i >= 0 {
			hit(p.line, i, i+1)
		}
	}
}

// redact hides forbidden strings, percent-encoded ones included, in text that
// is about to be printed.
func (m *matcher) redact(s string) string {
	if m.empty() {
		return s
	}
	d, err := url.PathUnescape(s)
	if err != nil {
		d = s
	}
	d = normalize(d)
	lines := map[int]int{} // start of a hidden stretch to its list line
	hidden := make([]bool, len(d))
	found := false
	m.find(d, func(line, from, to int) {
		found = true
		lines[from] = line
		for i := from; i < to; i++ {
			hidden[i] = true
		}
	})
	if !found {
		return s
	}
	var b strings.Builder
	for i := 0; i < len(d); i++ {
		if !hidden[i] {
			b.WriteByte(d[i])
		} else if i == 0 || !hidden[i-1] {
			fmt.Fprintf(&b, "[line %d]", lines[i])
		}
	}
	return b.String()
}

var deckFile = regexp.MustCompile(`^lectures/(.*/)?slide/`)

// report lists the faults, those of the lecture decks under their own heading.
// It returns "" when there is none.
func report(faults []fault, forbid *matcher) string {
	slices.SortFunc(faults, func(a, b fault) int {
		return strings.Compare(a.file+"\x00"+a.detail, b.file+"\x00"+b.detail)
	})
	var b strings.Builder
	for _, deck := range []bool{false, true} {
		heading := "Site"
		if deck {
			heading = "Lecture decks"
		}
		for _, rule := range rules {
			var list []fault
			for _, f := range faults {
				if f.rule == rule && deckFile.MatchString(f.file) == deck {
					list = append(list, f)
				}
			}
			if len(list) == 0 {
				continue
			}
			if heading != "" {
				fmt.Fprintf(&b, "\n== %s ==\n", heading)
				heading = ""
			}
			fmt.Fprintf(&b, "%s: %d\n", rule, len(list))
			for _, f := range list[:min(len(list), maxListed)] {
				fmt.Fprintf(&b, "  %s: %s\n", forbid.scrub(f.file), shorten(forbid.scrub(f.detail)))
			}
			if n := len(list) - maxListed; n > 0 {
				fmt.Fprintf(&b, "  and %d more\n", n)
			}
		}
	}
	return b.String()
}

// scrub hides addresses and forbidden strings in text that is about to be
// printed.
func (m *matcher) scrub(s string) string { return m.redact(hideEmails(s)) }

func shorten(s string) string {
	if r := []rune(s); len(r) > 200 {
		return string(r[:200]) + "..."
	}
	return s
}
