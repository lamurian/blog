package cv

import (
	"fmt"
	"regexp"
	"strings"
)

const width = 80

// The patterns of layouts/cv/list.html (cv-inline.html), so that the page and
// the plain text read the same marks.
var (
	codeSpan = regexp.MustCompile("`[^`]+`")
	bold     = regexp.MustCompile(`\*\*([^\s*](?:.*?[^\s*])??)\*\*`)
	italic   = regexp.MustCompile(`\*([^\s*](?:[^*]*[^\s*])?)\*`)
	super    = regexp.MustCompile(`\^([^\s^]+)\^`)
)

// plain removes the marks of a field. What is inside a code span stays.
func plain(s string) string {
	code := codeSpan.FindAllString(s, -1)
	for i, span := range code {
		s = strings.Replace(s, span, fmt.Sprintf("\x1a%d\x1a", i), 1)
	}
	for _, mark := range []*regexp.Regexp{bold, italic, super} {
		s = mark.ReplaceAllString(s, "${1}")
	}
	for i, span := range code {
		s = strings.Replace(s, fmt.Sprintf("\x1a%d\x1a", i), strings.Trim(span, "`"), 1)
	}
	return s
}

// plainText is the CV as text of at most 80 columns.
func plainText(title string, sections []section) string {
	var b strings.Builder
	wrap(&b, "", "  ", title)
	for _, s := range sections {
		b.WriteByte('\n')
		wrap(&b, "", "  ", strings.ToUpper(plain(s.Title)))
		for _, e := range s.Entries {
			b.WriteByte('\n')
			for _, f := range []string{e.Title, e.Authors, e.Venue, e.Org, e.Location, e.Date} {
				wrap(&b, "  ", "  ", plain(f))
			}
			for _, bullet := range e.Bullets {
				wrap(&b, "  - ", "    ", plain(bullet))
			}
		}
	}
	return b.String()
}

// wrap writes s greedily in lines of at most 80 runes, breaking at spaces and
// cutting words that do not fit on a line. first and next are the indents of
// the first and the following lines. An empty s writes nothing.
func wrap(b *strings.Builder, first, next, s string) {
	rest := []rune(strings.Trim(s, " "))
	for indent := first; len(rest) > 0; indent = next {
		room := width - len(indent)
		cut := len(rest)
		if cut > room {
			cut = room
			for i := room; i > 0; i-- {
				if rest[i] == ' ' {
					cut = i
					break
				}
			}
		}
		b.WriteString(indent + strings.TrimRight(string(rest[:cut]), " ") + "\n")
		rest = []rune(strings.TrimLeft(string(rest[cut:]), " "))
	}
}
