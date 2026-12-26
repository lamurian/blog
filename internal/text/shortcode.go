package text

import "strings"

// EscapeShortcodes makes Hugo print every shortcode in s as written:
// {{< x >}} becomes {{</* x */>}} and {{% x %}} becomes {{%/* x */%}}.
// An opening that is never closed cannot be escaped that way and would stop the
// build, so a zero-width space is put between its braces. Apply it once: a
// second pass would show the escape marks on the page.
func EscapeShortcodes(s string) string {
	var b strings.Builder
	for {
		i := nextOpening(s)
		if i < 0 {
			b.WriteString(s)
			return b.String()
		}
		b.WriteString(s[:i])
		open, mark := s[i:i+3], s[i+2:i+3]
		if mark == "<" {
			mark = ">"
		}
		rest := s[i+3:]
		end := strings.Index(rest, mark+"}}")
		if next := nextOpening(rest); end < 0 || next >= 0 && next < end {
			b.WriteString("{\u200b" + open[1:])
			s = rest
			continue
		}
		b.WriteString(open + "/*" + rest[:end] + "*/" + mark + "}}")
		s = rest[end+3:]
	}
}

// nextOpening returns the index of the first "{{<" or "{{%" in s, or -1.
func nextOpening(s string) int {
	a, b := strings.Index(s, "{{<"), strings.Index(s, "{{%")
	if a < 0 || b >= 0 && b < a {
		return b
	}
	return a
}
