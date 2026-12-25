package notes

import (
	"cmp"
	"html"
	"regexp"
	"slices"
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/lamurian/blog/internal/text"
)

const placeholder = "unpublished note"

// piece is one character as matching sees it, and the bytes it stands for.
type piece struct {
	r        rune
	from, to int
}

// fold makes characters that differ only in case equal.
func fold(r rune) rune { return unicode.ToLower(unicode.ToUpper(r)) }

// exact is s as names are matched: only case is ignored.
func exact(s string) []piece {
	p := make([]piece, 0, len(s))
	for i, r := range s {
		p = append(p, piece{fold(r), i, i + utf8.RuneLen(r)})
	}
	return p
}

var entity = regexp.MustCompile(`^&(?:#[0-9]+|#[xX][0-9a-fA-F]+|[A-Za-z][A-Za-z0-9]*);`)

// written maps what the transforms write back to what the author wrote.
var written = [][2]string{
	{"{{</*", "{{<"}, {"*/>}}", ">}}"}, {"{{%/*", "{{%"}, {"*/%}}", "%}}"},
	{`\vert `, "|"}, {`\(`, "$"}, {`\)`, "$"},
}

// loose is s as titles are matched: as it reads, whatever its spacing, quotes,
// escapes and case.
func loose(s string) []piece {
	p := make([]piece, 0, len(s))
	emit := func(r rune, from, to int) {
		switch {
		case r == '\u200b':
			return
		case unicode.IsSpace(r) || r == '\ufeff':
			if len(p) > 0 && p[len(p)-1].r == ' ' {
				p[len(p)-1].to = to
				return
			}
			r = ' '
		case strings.ContainsRune("“”„‟", r):
			r = '"'
		case strings.ContainsRune("‘’‚‛", r):
			r = '\''
		}
		p = append(p, piece{fold(r), from, to})
	}
next:
	for i := 0; i < len(s); {
		rest := s[i:]
		switch rest[0] {
		case '{', '*', '\\':
			for _, w := range written {
				if strings.HasPrefix(rest, w[0]) {
					for _, r := range w[1] {
						emit(r, i, i+len(w[0]))
					}
					i += len(w[0])
					continue next
				}
			}
			if len(rest) > 1 && rest[0] == '\\' && isPunct(rest[1]) {
				emit(rune(rest[1]), i, i+2)
				i += 2
				continue
			}
		case '&':
			if m := entity.FindString(rest); m != "" && html.UnescapeString(m) != m {
				for _, r := range html.UnescapeString(m) {
					emit(r, i, i+len(m))
				}
				i += len(m)
				continue
			}
		case '%': // a space or bracket in the fragment of a link
			if len(rest) > 2 && rest[1] >= '2' && rest[1] <= '7' {
				if h, l := unhex(rest[1]), unhex(rest[2]); l >= 0 {
					emit(rune(h<<4|l), i, i+3)
					i += 3
					continue
				}
			}
		case '\n': // with the block quote markers of the next line
			n := 1
			for j := 1; j < len(rest) && strings.IndexByte(" \t>", rest[j]) >= 0; j++ {
				n = j + 1
			}
			emit('\n', i, i+n)
			i += n
			continue
		}
		r, size := utf8.DecodeRuneInString(rest)
		emit(r, i, i+size)
		i += size
	}
	return p
}

func isPunct(c byte) bool { return c > ' ' && c < 0x7f && !isWord(rune(c)) }

func unhex(c byte) int { return strings.IndexByte("0123456789abcdef", c|0x20) }

func isWord(r rune) bool { return unicode.IsLetter(r) || unicode.IsDigit(r) }

func inName(r rune) bool {
	return r == '-' || r >= '0' && r <= '9' || r >= 'a' && r <= 'z'
}

// trie holds the names or titles to find, rune by rune.
type trie struct {
	next map[rune]*trie
	end  bool // one ends here
	// anywhere is set on a name whose file-name slug has a "-". Otherwise the
	// bare word is ordinary prose, and only file names and wikilinks go.
	anywhere bool
}

func (t *trie) add(key []piece) *trie {
	for _, p := range key {
		if t.next == nil {
			t.next = map[rune]*trie{}
		}
		if t.next[p.r] == nil {
			t.next[p.r] = &trie{}
		}
		t = t.next[p.r]
	}
	t.end = true
	return t
}

func (t *trie) find(key string) *trie {
	for _, r := range key {
		if t = t.next[fold(r)]; t == nil {
			return nil
		}
	}
	return t
}

// scrubber replaces the names and titles of the unpublished notes.
type scrubber struct {
	names, titles trie
	slugs         map[string]bool // of published notes: their links stay
}

// wordy reports whether a title is told apart from an ordinary word: its slug
// has a "-" or it has two words.
func wordy(title string) bool {
	words := 0
	for _, f := range strings.Fields(title) {
		if strings.ContainsFunc(f, isWord) {
			words++
		}
	}
	return words > 1 || strings.Contains(text.Slug(title), "-")
}

// titleKey is a title as it is looked for.
func titleKey(title string) []piece {
	return loose(strings.TrimSpace(text.Redact(title)))
}

func keyString(p []piece) string {
	r := make([]rune, len(p))
	for i := range p {
		r[i] = p[i].r
	}
	return string(r)
}

// hiddenNames collects what to replace, leaving out what a published note also
// has as its file name or title.
func hiddenNames(all []*note) *scrubber {
	files, titles := map[string]bool{}, map[string]bool{}
	for _, n := range all {
		if n.state == published {
			files[strings.ToLower(n.name())] = true
			files[text.Slug(n.name())] = true
			titles[keyString(titleKey(scalar(n.front["title"])))] = true
		}
	}
	s := &scrubber{slugs: map[string]bool{}}
	name := func(name string, anywhere bool) {
		if name != "" && !files[strings.ToLower(name)] {
			end := s.names.add(exact(name))
			end.anywhere = end.anywhere || anywhere
		}
	}
	for _, n := range all {
		if n.state == published {
			continue
		}
		slug := text.Slug(n.name())
		name(n.name(), strings.Contains(slug, "-"))
		name(slug, strings.Contains(slug, "-"))
		if !wordy(n.hiddenTitle) {
			continue
		}
		if key := titleKey(n.hiddenTitle); len(key) > 0 && !titles[keyString(key)] {
			s.titles.add(key)
		}
		if t := text.Slug(n.hiddenTitle); strings.Contains(t, "-") {
			name(t, true)
		}
	}
	return s
}

type span struct{ from, to int }

var (
	// The wikilink forms: directory, name, heading, label.
	anyWikilink = regexp.MustCompile(`\[\[(?:[^\[\]|#\n]*/)?(([^\[\]|#\n/]*?)(?:#[^\[\]|\n]*?)?)(?:\\?\|[^\]\n]*)?\]\]`)
	noteLink    = regexp.MustCompile(`\]\(/notes/([a-z0-9-]+)/`)
)

// find returns every place in s that holds a name or a title.
func (s *scrubber) find(str string) []span {
	var found []span
	p := exact(str)
	ends := func(i int) bool { return i >= len(p) || !inName(p[i].r) }
	for i := range p {
		if i > 0 && inName(p[i-1].r) {
			continue
		}
		for t, j := &s.names, i; j < len(p); j++ {
			if t = t.next[p[j].r]; t == nil {
				break
			}
			if !t.end {
				continue
			}
			e := j + 1
			md := e+3 <= len(p) && p[e].r == '.' && p[e+1].r == 'm' && p[e+2].r == 'd' && ends(e+3)
			if md {
				e += 3
			}
			if md || t.anywhere && ends(e) {
				found = append(found, span{p[i].from, p[e-1].to})
			}
		}
	}
	if strings.Contains(str, "[[") {
		for _, m := range anyWikilink.FindAllStringSubmatchIndex(str, -1) {
			// The name ends before the heading, unless the name has a "#".
			for _, g := range [][2]int{{m[4], m[5]}, {m[2], m[3]}} {
				if t := s.names.find(str[g[0]:g[1]]); t != nil && t.end {
					found = append(found, span{g[0], g[1]})
				}
			}
		}
	}
	if s.titles.next == nil {
		return found
	}
	p = loose(str)
	for i := range p {
		if i > 0 && isWord(p[i-1].r) {
			continue
		}
		for t, j := &s.titles, i; j < len(p); j++ {
			if t = t.next[p[j].r]; t == nil {
				break
			}
			if t.end && (j+1 == len(p) || !isWord(p[j+1].r)) {
				found = append(found, span{p[i].from, p[j].to})
			}
		}
	}
	return found
}

// replace hides every name and title in str. Places that overlap are replaced
// together, so that no part of a longer one remains.
func (s *scrubber) replace(str string) string {
	found := s.find(str)
	if len(found) == 0 {
		return str
	}
	var links []span // to published notes; the slug in them is not a mention
	for _, m := range noteLink.FindAllStringSubmatchIndex(str, -1) {
		if s.slugs[str[m[2]:m[3]]] {
			links = append(links, span{m[0], m[1]})
		}
	}
	found = slices.DeleteFunc(found, func(f span) bool {
		return slices.ContainsFunc(links, func(l span) bool { return l.from <= f.from && f.to <= l.to })
	})
	slices.SortFunc(found, func(a, b span) int { return cmp.Compare(a.from, b.from) })
	var b strings.Builder
	done := 0
	for i := 0; i < len(found); {
		from, to := found[i].from, found[i].to
		for i++; i < len(found) && found[i].from < to; i++ {
			to = max(to, found[i].to)
		}
		b.WriteString(str[done:from] + placeholder)
		done = to
	}
	b.WriteString(str[done:])
	return b.String()
}

// sameAs reports whether a link label is the title or file name of a note.
func sameAs(label string, hidden []*note) bool {
	key := func(s string) string {
		s = html.UnescapeString(s)
		if slug := text.Slug(s); slug != "" {
			return slug
		}
		return strings.ToLower(strings.TrimSpace(s))
	}
	k := key(label)
	return k != "" && slices.ContainsFunc(hidden, func(n *note) bool {
		return k == key(n.name()) || k == key(n.hiddenTitle)
	})
}
