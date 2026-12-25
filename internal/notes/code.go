package notes

import (
	"regexp"
	"strings"
)

// This file finds the code in a Markdown body. The scanner is the one of
// internal/bib, which does not export it, plus the fence opening lines.

var (
	listMarker = regexp.MustCompile(`^([-*+]|[0-9]{1,9}[.)])( +|$)`)
	thematic   = regexp.MustCompile(`^(?:(?:\* *){3,}|(?:- *){3,}|(?:_ *){3,})$`)
	atx        = regexp.MustCompile(`^#{1,6}( |$)`)
	underline  = regexp.MustCompile(`^(=+|-+) *$`) // of a setext heading
)

// quoted is the container width that stands for a block quote. A list item is
// stored as the number of columns its content is indented.
const quoted = 0

// scanner follows the block structure of CommonMark as far as it decides what is
// code and where a paragraph ends.
type scanner struct {
	body    string
	mask    []byte
	blocks  [][2]int // ranges of prose that a code span or link cannot leave
	open    []int    // containers, outermost first
	fence   string   // the run that opened the current fence, or ""
	text    bool     // a paragraph is open
	start   int      // start of the current block of prose
	empty   bool     // the innermost container is a list item with no content yet
	code    bool     // in an indented code block
	fences  [][2]int // opening lines: after the fence to the end
	blocked [][2]int // the lines of fenced blocks
}

// scan marks the code in body. In mask every byte of a fenced code block or
// code span, newlines apart, is "x", so that positions still match.
func scan(body string) *scanner {
	s := &scanner{body: body, mask: []byte(body)}
	pos := 0
	for _, line := range strings.SplitAfter(body, "\n") {
		s.line(pos, pos+len(line), expandTabs(strings.TrimRight(line, "\r\n")))
		pos += len(line)
	}
	s.flush(len(body))
	return s
}

func (s *scanner) blank(from, to int) {
	for i := from; i < to; i++ {
		if s.mask[i] != '\n' {
			s.mask[i] = 'x'
		}
	}
}

// flush ends the current block of prose at to.
func (s *scanner) flush(to int) {
	if to > s.start {
		maskSpans(s.body, s.start, to, s.blank)
		s.blocks = append(s.blocks, [2]int{s.start, to})
	}
	s.start = to
}

// line handles body[from:to]; rest is its text with tabs expanded.
func (s *scanner) line(from, to int, rest string) {
	matched := 0
	for _, width := range s.open {
		n := indent(rest)
		if width == quoted {
			if n > 3 || !strings.HasPrefix(rest[n:], ">") {
				break
			}
			rest = strings.TrimPrefix(rest[n+1:], " ")
		} else if n >= width {
			rest = rest[width:]
		} else if n == len(rest) {
			rest = ""
		} else {
			break
		}
		matched++
	}
	if s.empty && strings.TrimSpace(rest) == "" {
		matched = min(matched, len(s.open)-1) // a blank line ends an empty item
	}
	s.empty = false

	if s.fence != "" {
		if matched == len(s.open) {
			// A closer is indented at most 3 columns and has nothing after it.
			n := indent(rest)
			end := strings.TrimRight(rest[n:], " ")
			if n <= 3 && strings.HasPrefix(end, s.fence) && strings.Trim(end, s.fence[:1]) == "" {
				s.fence = ""
			}
			s.blank(from, to)
			s.blocked = append(s.blocked, [2]int{from, to})
			s.start = to
			return
		}
		s.fence = "" // leaving its container ends a fence
	}

	// A paragraph goes on lazily in a line that starts nothing new.
	lazy := matched < len(s.open) && s.text && strings.TrimSpace(rest) != "" && !startsBlock(rest)
	if !lazy {
		if matched < len(s.open) {
			s.flush(from)
			s.open, s.text = s.open[:matched], false
		}
		rest = s.openContainers(from, rest)
	}

	n := indent(rest)
	// Indented code counts as prose, but it is a block of its own, so that a
	// backtick in it cannot pair with one in a paragraph.
	if code := n > 3 && n < len(rest) && !s.text; code != s.code {
		s.flush(from)
		s.code = code
	}
	if fence := openFence(rest[n:]); n <= 3 && fence != "" {
		s.flush(from)
		s.blank(from, to)
		s.fence, s.text, s.start = fence, false, to
		at := from + strings.Index(s.body[from:to], fence)
		s.fences = append(s.fences, [2]int{at + len(fence), to})
		s.blocked = append(s.blocked, [2]int{from, to})
		return
	}
	switch {
	case n == len(rest):
		s.flush(from)
		s.text, s.start = false, to
	case n <= 3 && (atx.MatchString(rest[n:]) || thematic.MatchString(rest[n:])):
		s.flush(from) // a block of its own
		s.flush(to)
		s.text = false
	case n <= 3 && s.text && !lazy && underline.MatchString(rest[n:]):
		s.flush(to)
		s.text = false
	case n <= 3:
		s.text = true
	}
	// Otherwise it continues a paragraph or is indented code.
}

// openContainers opens the block quotes and list items that rest starts, and
// returns what follows them.
func (s *scanner) openContainers(from int, rest string) string {
	for {
		n := indent(rest)
		if n > 3 {
			return rest
		}
		width, next := quoted, ""
		if after, ok := strings.CutPrefix(rest[n:], ">"); ok {
			next = strings.TrimPrefix(after, " ")
		} else {
			m := listMarker.FindStringSubmatch(rest[n:])
			if m == nil || thematic.MatchString(rest[n:]) {
				return rest
			}
			empty := len(m[0]) == len(rest[n:])
			// Only "1." and a non-empty item may interrupt a paragraph.
			if s.text && (empty || len(m[1]) > 1 && strings.TrimRight(m[1], ".)") != "1") {
				return rest
			}
			pad := len(m[2])
			if pad > 4 || empty {
				pad = 1
			}
			width = n + len(m[1]) + pad
			next = rest[min(width, len(rest)):]
		}
		s.flush(from)
		s.open, s.text = append(s.open, width), false
		s.empty = width != quoted && strings.TrimSpace(next) == ""
		rest = next
	}
}

// startsBlock reports whether a line with this text interrupts a paragraph that
// it does not continue the containers of.
func startsBlock(rest string) bool {
	n := indent(rest)
	text := rest[n:]
	return n <= 3 && (strings.HasPrefix(text, ">") || openFence(text) != "" ||
		atx.MatchString(text) || thematic.MatchString(text) || listMarker.MatchString(text))
}

func indent(s string) int { return len(s) - len(strings.TrimLeft(s, " ")) }

// expandTabs replaces tabs by spaces up to the next multiple of 4 columns.
func expandTabs(line string) string {
	for {
		i := strings.IndexByte(line, '\t')
		if i < 0 {
			return line
		}
		line = line[:i] + "    "[i%4:] + line[i+1:]
	}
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

var (
	firstWord = regexp.MustCompile(`^(\pL[\pL\p{Nd}_+-]*)[{ \t,]`)
	braceWord = regexp.MustCompile(`^[^{]*\{(\pL[\pL\p{Nd}_+-]*)(?:[} \t,]|$)`)
)

// fences replaces every info string that holds "{" by its language, because
// Hugo often cannot build the braces.
func fences(body string) string {
	var b strings.Builder
	done := 0
	for _, f := range scan(body).fences {
		rest := strings.TrimRight(body[f[0]:f[1]], "\n")
		info := strings.TrimLeft(rest, " \t")
		if !strings.Contains(info, "{") {
			continue
		}
		m := firstWord.FindStringSubmatch(info)
		if m == nil {
			m = braceWord.FindStringSubmatch(info)
		}
		lang := ""
		if m != nil {
			lang = m[1]
		}
		from := f[0] + len(rest) - len(info)
		b.WriteString(body[done:from] + lang)
		done = from + len(info)
	}
	b.WriteString(body[done:])
	return b.String()
}
