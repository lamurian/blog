package notes

import (
	"html"
	"net/url"
	"path"
	"regexp"
	"strings"

	"github.com/lamurian/blog/internal/text"
)

// index finds the note a link points at.
type index struct {
	paths map[string]*note   // path without ".md"
	names map[string][]*note // file name without ".md"
	all   []*note
}

func newIndex(all []*note) *index {
	x := &index{paths: map[string]*note{}, names: map[string][]*note{}, all: all}
	for _, n := range all {
		x.paths[strings.TrimSuffix(n.path, ".md")] = n
		x.names[n.name()] = append(x.names[n.name()], n)
	}
	return x
}

// resolve returns the published note that target means from the directory dir.
// Without one, hidden holds the unpublished notes it may mean.
func (x *index) resolve(dir, target string) (found *note, hidden []*note) {
	if len(target) >= 3 && strings.EqualFold(target[len(target)-3:], ".md") {
		target = target[:len(target)-3]
	}
	if target == "" {
		return nil, nil
	}
	n := x.paths[path.Join(dir, target)]
	if n == nil {
		n = x.paths[strings.TrimPrefix(path.Clean(target), "/")]
	}
	name := path.Base(target)
	if same := x.names[name]; n == nil && len(same) > 0 {
		if len(same) > 1 {
			for _, m := range same {
				if m.state != published {
					hidden = append(hidden, m)
				}
			}
			return nil, hidden
		}
		n = same[0]
	}
	if n != nil {
		if n.state != published {
			return nil, []*note{n}
		}
		return n, nil
	}
	// A private note spelled with other capitals, or by its slug, is still
	// private rather than missing.
	slug := text.Slug(name)
	for _, m := range x.all {
		if m.state != published && (strings.EqualFold(m.name(), name) || slug != "" && text.Slug(m.name()) == slug) {
			hidden = append(hidden, m)
		}
	}
	return nil, hidden
}

var (
	// A label may hold one level of brackets.
	wikilink = regexp.MustCompile(`^\[\[[^\[\]|\n]*(?:\|(?:\\.|[^\[\]\n\\]|\[(?:\\.|[^\[\]\n\\])*\])*)?\]\]`)
	// What may follow the "]" of an inline link: a destination and a title.
	destination = regexp.MustCompile(`^\(\s*(<[^<>\n]*>|(?:\\.|[^\s()\\]|\((?:\\.|[^\s()\\])*\))*)` +
		`(?:\s+(?:"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|\((?:\\.|[^()\\])*\)))?\s*\)`)
	external  = regexp.MustCompile(`^(?:[A-Za-z][A-Za-z0-9+.-]*:|//|#)`)
	escape    = regexp.MustCompile("\\\\([!-/:-@\\[-`{-~])")
	inLabel   = strings.NewReplacer(`\`, `\\`, `[`, `\[`, `]`, `\]`)
	inAddress = strings.NewReplacer(" ", "%20", "(", "%28", ")", "%29", "<", "%3C", ">", "%3E")
)

// linker rewrites the links of one note.
type linker struct {
	from *note
	idx  *index
	body string
	mask []byte // body with code blanked out
}

// links rewrites the wikilinks and the relative Markdown links of body, and
// records the backlinks.
func links(body string, from *note, idx *index) string {
	code := scan(body)
	l := &linker{from: from, idx: idx, body: body, mask: code.mask}
	var b strings.Builder
	done := 0
	for _, block := range code.blocks {
		b.WriteString(body[done:block[0]])
		b.WriteString(l.span(block[0], block[1]))
		done = block[1]
	}
	b.WriteString(body[done:])
	return b.String()
}

// span rewrites body[from:to].
func (l *linker) span(from, to int) string {
	var b strings.Builder
	done := from
	for i := from; i < to; i++ {
		var end int
		var out string
		switch l.mask[i] {
		case '\\':
			i++
			continue
		case '[':
			out, end = l.at(i, to)
		}
		if end == 0 {
			continue
		}
		start := i
		// An embed becomes a link, unless its "!" is escaped.
		if start > done && l.mask[start-1] == '!' && (start < 2 || l.mask[start-2] != '\\') {
			start--
		}
		b.WriteString(l.body[done:start])
		b.WriteString(out)
		done, i = end, end-1
	}
	b.WriteString(l.body[done:to])
	return b.String()
}

// at rewrites the link that starts at i. end is 0 if no link to a note does.
func (l *linker) at(i, to int) (out string, end int) {
	if m := wikilink.Find(l.mask[i:to]); m != nil {
		return l.wiki(l.body[i+2:i+len(m)-2], i+len(m))
	}
	depth := 0
	for j := i + 1; j < to; j++ {
		switch l.mask[j] {
		case '\\':
			j++
		case '[':
			depth++
		case ']':
			if depth > 0 {
				depth--
				continue
			}
			m := destination.FindSubmatchIndex(l.mask[j+1 : to])
			if m == nil {
				return "", 0
			}
			dest := l.body[j+1+m[2] : j+1+m[3]]
			dest = strings.TrimSuffix(strings.TrimPrefix(dest, "<"), ">")
			dest = html.UnescapeString(escape.ReplaceAllString(dest, "$1"))
			if external.MatchString(dest) {
				return "", 0
			}
			target, fragment := cutFragment(dest)
			if plain, err := url.PathUnescape(target); err == nil {
				target = plain
			}
			if !strings.HasSuffix(strings.ToLower(target), ".md") {
				return "", 0
			}
			label, end := l.span(i+1, j), j+1+m[1]
			n, hidden := l.idx.resolve(path.Dir(l.from.path), target)
			switch {
			case n != nil:
				return l.link(label, n, fragment), end
			case sameAs(l.body[i+1:j], hidden):
				return "[" + placeholder + "]", end
			}
			return label, end
		}
	}
	return "", 0
}

// wiki rewrites [[inner]], which ends at end.
func (l *linker) wiki(inner string, end int) (string, int) {
	target, label, _ := strings.Cut(inner, "|")
	if label != "" {
		target = strings.TrimSuffix(target, `\`) // "\|" in a table
	}
	name, fragment := cutFragment(strings.TrimSpace(target))
	if name == "" {
		return "", 0 // a heading of this note
	}
	n, hidden := l.idx.resolve(path.Dir(l.from.path), name)
	switch {
	case n != nil:
		if label == "" {
			label = inLabel.Replace(n.title)
		}
		if label == "" {
			label = target
		}
		return l.link(label, n, fragment), end
	case label != "" && !sameAs(label, hidden):
		return label, end
	case len(hidden) > 0:
		return "[" + placeholder + "]", end
	default:
		return target, end
	}
}

func cutFragment(dest string) (target, fragment string) {
	if i := strings.IndexByte(dest, '#'); i >= 0 {
		return dest[:i], dest[i:]
	}
	return dest, ""
}

func (l *linker) link(label string, n *note, fragment string) string {
	if n != l.from {
		n.backlinks[l.from] = true
	}
	return "[" + label + "](/notes/" + n.slug + "/" + inAddress.Replace(fragment) + ")"
}
