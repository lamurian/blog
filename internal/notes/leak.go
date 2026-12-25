package notes

import (
	"cmp"
	"regexp"
	"slices"
	"strings"
	"unicode/utf8"

	"github.com/lamurian/blog/internal/text"
)

const placeholder = "unpublished note"

// hiddenName is one name of an unpublished note.
type hiddenName struct {
	lower string
	// anywhere is set when the file-name slug has a "-". Otherwise the bare
	// word is ordinary prose, and only file names and wikilinks are replaced.
	anywhere bool
	re, wiki *regexp.Regexp
}

// scrubber holds the names to replace, longest first.
type scrubber []hiddenName

// hiddenNames returns the names of the unpublished notes, leaving out those
// that a published note also has.
func hiddenNames(all []*note) scrubber {
	visible := map[string]bool{}
	for _, n := range all {
		if n.state == published {
			visible[strings.ToLower(n.name())] = true
			visible[text.Slug(n.name())] = true
		}
	}
	anywhere := map[string]bool{}
	for _, n := range all {
		if n.state == published {
			continue
		}
		slug := text.Slug(n.name())
		for _, name := range []string{n.name(), slug} {
			lower := strings.ToLower(name)
			if lower != "" && !visible[lower] {
				anywhere[lower] = anywhere[lower] || strings.Contains(slug, "-")
			}
		}
	}
	var names scrubber
	for lower, any := range anywhere {
		quoted := regexp.QuoteMeta(lower)
		h := hiddenName{lower: lower, anywhere: any, re: regexp.MustCompile(`(?i)` + quoted)}
		if !any {
			h.wiki = regexp.MustCompile(`(?i)\[\[(?:[^\[\]|#\n]*/)?(` + quoted +
				`)(?:#[^\[\]|\n]*?)?(?:\\?\|[^\]\n]*)?\]\]`)
		}
		names = append(names, h)
	}
	slices.SortFunc(names, func(a, b hiddenName) int {
		return cmp.Or(utf8.RuneCountInString(b.lower)-utf8.RuneCountInString(a.lower),
			strings.Compare(a.lower, b.lower))
	})
	return names
}

// replace hides every name in s.
func (names scrubber) replace(s string) string {
	for _, h := range names {
		s = h.tokens(s)
		if h.wiki == nil {
			continue
		}
		var b strings.Builder
		done := 0
		for _, m := range h.wiki.FindAllStringSubmatchIndex(s, -1) {
			b.WriteString(s[done:m[2]] + placeholder)
			done = m[3]
		}
		s = b.String() + s[done:]
	}
	return s
}

// tokens replaces the name where it stands on its own, with its ".md" if it has
// one. A name that is ordinary prose needs the ".md".
func (h hiddenName) tokens(s string) string {
	var b strings.Builder
	done, from := 0, 0
	for from < len(s) {
		m := h.re.FindStringIndex(s[from:])
		if m == nil {
			break
		}
		start, end := from+m[0], from+m[1]
		md := len(s) >= end+3 && strings.EqualFold(s[end:end+3], ".md") && ends(s, end+3)
		if md {
			end += 3
		}
		if (start == 0 || !inName(s[start-1])) && (md || h.anywhere && ends(s, end)) {
			b.WriteString(s[done:start] + placeholder)
			done, from = end, end
			continue
		}
		_, size := utf8.DecodeRuneInString(s[start:])
		from = start + size
	}
	b.WriteString(s[done:])
	return b.String()
}

// ends reports whether a name can end before s[i].
func ends(s string, i int) bool { return i >= len(s) || !inName(s[i]) }

func inName(c byte) bool {
	return c == '-' || c >= '0' && c <= '9' || c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z'
}
