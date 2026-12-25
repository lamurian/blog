package bib

import (
	"regexp"
	"strings"
)

var (
	quote      = regexp.MustCompile(`^(?:[ \t]*>)*`)
	listMarker = regexp.MustCompile(`^(?:[-*+]|[0-9]+[.)])[ \t]+`)
)

// maskCode returns a copy of body in which every byte of a fenced code block or
// code span, newlines apart, is "x", so that positions still match.
func maskCode(body string) []byte {
	mask := []byte(body)
	blank := func(from, to int) {
		for i := from; i < to; i++ {
			if mask[i] != '\n' {
				mask[i] = 'x'
			}
		}
	}
	fence, depth := "", 0 // the open fence and its blockquote depth
	para, pos := 0, 0     // start of the current block of prose, and of the line
	// A code span cannot leave its block.
	flush := func(to int) {
		maskSpans(body, para, to, blank)
		para = to
	}
	for _, line := range strings.SplitAfter(body, "\n") {
		from, to := pos, pos+len(line)
		pos = to
		prefix := quote.FindString(line)
		level := strings.Count(prefix, ">")
		text := strings.TrimSpace(line[len(prefix):])
		if fence != "" && level >= depth {
			blank(from, to)
			if strings.HasPrefix(text, fence) && strings.Trim(text, fence[:1]) == "" {
				fence = ""
			}
			para = to
			continue
		}
		fence = ""
		item := listMarker.FindString(text)
		if open := openFence(text[len(item):]); open != "" {
			flush(from)
			fence, depth = open, level
			blank(from, to)
			para = to
			continue
		}
		switch {
		case text == "":
			flush(from)
			para = to
		case strings.HasPrefix(text, "#"): // a heading is a block of its own
			flush(from)
			flush(to)
		case item != "":
			flush(from)
		}
	}
	flush(len(body))
	return mask
}

// openFence returns the run of backticks or tildes that opens a fence, or "".
func openFence(text string) string {
	for _, c := range []string{"`", "~"} {
		rest := strings.TrimLeft(text, c)
		if n := len(text) - len(rest); n >= 3 && (c == "~" || !strings.Contains(rest, c)) {
			return text[:n]
		}
	}
	return ""
}

// maskSpans calls blank for every code span in body[from:to].
func maskSpans(body string, from, to int, blank func(int, int)) {
	s := body[:to]
	run := func(i int) int { return len(s) - i - len(strings.TrimLeft(s[i:], "`")) }
	for i := from; i < to; {
		switch s[i] {
		case '\\':
			i += 2
		case '`':
			n := run(i)
			end := i + n
			for end < to && run(end) != n {
				end += max(run(end), 1)
			}
			if end < to {
				blank(i, end+n)
				i = end + n
			} else {
				i += n
			}
		default:
			i++
		}
	}
}
