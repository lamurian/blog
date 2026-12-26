package notes

import (
	"cmp"
	"regexp"
	"slices"
	"strings"
	"unicode"
	"unicode/utf8"
)

// This file knows enough Markdown and HTML to match titles in the text a reader
// sees, and to replace one without leaving half of a mark, link or tag behind.

var (
	htmlTag = regexp.MustCompile("^<(/?)([A-Za-z][A-Za-z0-9-]*)" +
		"(?:\\s+[^\\s\"'=<>`/]+(?:\\s*=\\s*(?:\"[^\"]*\"|'[^']*'|[^\\s\"'=<>`]+))?)*\\s*(/?)>")
	htmlComment = regexp.MustCompile(`^<!--(?s:.*?)-->`)
	// What the tool writes for a citation: the number links, alone or grouped.
	citations = regexp.MustCompile(`^(?:\[\[[0-9]+\]\(#ref-[^()\s]*\)(?:, \[[0-9]+\]\(#ref-[^()\s]*\))*\]` +
		`|\[[0-9]+\]\(#ref-[^()\s]*\))`)
	reference = regexp.MustCompile(`^\[[^\[\]\n]*\]`)
	// A line that is a block of its own, or starts one.
	ownBlock = regexp.MustCompile(`^[ \t>]*(?:$|#{1,6}[ \t]|[-*+][ \t]|[0-9]+[.)][ \t]|\|)`)

	breaking = map[string]bool{"br": true, "p": true, "div": true, "li": true, "ul": true, "ol": true,
		"tr": true, "td": true, "th": true, "table": true}
	void = map[string]bool{"br": true, "hr": true, "img": true, "input": true, "wbr": true}
)

// markup returns the length of the markup at s[i:] that a reader does not see,
// or 0. r is what it shows as, if anything.
func markup(s string, i int) (n int, r rune) {
	rest := s[i:]
	switch c := rest[0]; c {
	case '\\': // an escaped mark is ignored like any other
		if len(rest) > 1 && strings.IndexByte("*_~`=[]", rest[1]) >= 0 && (rest[1] != '_' || !intraword(s, i, 2)) {
			return 2, 0
		}
	case '`', '~':
		return runLength(rest), 0
	case '*':
		if strings.HasPrefix(rest, "*/") { // the end of an escaped shortcode
			return 0, 0
		}
		n = runLength(rest)
		// "* " at the start of a line is a list marker.
		line := s[strings.LastIndexByte(s[:i], '\n')+1 : i]
		if n == 1 && strings.Trim(line, " \t>") == "" && len(rest) > 1 && (rest[1] == ' ' || rest[1] == '\t') {
			return 0, 0
		}
		return n, 0
	case '_':
		if n = runLength(rest); !intraword(s, i, n) {
			return n, 0
		}
	case '=':
		if n = runLength(rest); n > 1 {
			return n, 0
		}
	case '<':
		if m := htmlComment.FindString(rest); m != "" {
			return len(m), 0
		}
		if m := htmlTag.FindStringSubmatch(rest); m != nil {
			if breaking[strings.ToLower(m[2])] {
				return len(m[0]), ' '
			}
			return len(m[0]), 0
		}
	case '!':
		if strings.HasPrefix(rest, "![") {
			return 1, 0
		}
	case '[':
		if m := citations.FindString(rest); m != "" {
			return len(m), 0
		}
		return 1, 0
	case ']':
		return linkEnd(rest), 0
	}
	return 0, 0
}

// linkEnd returns the length of "]" and the destination or label after it.
func linkEnd(rest string) int {
	if m := destination.FindString(rest[1:]); m != "" {
		return 1 + len(m)
	}
	return 1 + len(reference.FindString(rest[1:]))
}

func runLength(s string) int { return len(s) - len(strings.TrimLeft(s, s[:1])) }

// intraword reports whether the run s[i:i+n] stands between letters or digits.
func intraword(s string, i, n int) bool {
	before, _ := utf8.DecodeLastRuneInString(s[:i])
	after, _ := utf8.DecodeRuneInString(s[i+n:])
	return isWord(before) && isWord(after)
}

// mark is one side of a pair. key is the byte that makes it one; from and to
// hold all of it.
type mark struct{ key, from, to int }

type pair struct {
	open, shut mark
	code       bool // a code span
}

// pairs finds the code spans, emphasis, links and tags of body, block by block.
// Fenced code has none.
func pairs(body string) []pair {
	var found []pair
	fenced := scan(body).blocked
	from, pos := 0, 0
	flush := func(to int) {
		if to > from {
			found = blockPairs(body[:to], from, found)
		}
	}
	for _, line := range strings.SplitAfter(body, "\n") {
		end := pos + len(line)
		inFence := slices.ContainsFunc(fenced, func(f [2]int) bool { return f[0] <= pos && pos < f[1] })
		if inFence || ownBlock.MatchString(strings.TrimRight(line, "\r\n")) {
			flush(pos)
			from = pos
			if inFence {
				from = end
			}
		}
		pos = end
	}
	flush(len(body))
	return found
}

func blockPairs(s string, from int, found []pair) []pair {
	type opener struct {
		c        byte
		name     string // of a tag
		from, to int
	}
	var stack []opener
	// last is the innermost opener that match accepts.
	last := func(match func(opener) bool) int {
		for k := len(stack) - 1; k >= 0; k-- {
			if match(stack[k]) {
				return k
			}
		}
		return -1
	}
	for i := from; i < len(s); {
		rest := s[i:]
		n := 1
		switch c := rest[0]; c {
		case '\\':
			n = 2
		case '`':
			n = runLength(rest)
			for j := i + n; j < len(s); j++ {
				if s[j] != '`' {
					continue
				}
				if m := runLength(s[j:]); m == n {
					found = append(found, pair{mark{i, i, i + n}, mark{j, j, j + n}, true})
					n = j + n - i
					break
				} else {
					j += m - 1
				}
			}
		case '<':
			if m := htmlComment.FindString(rest); m != "" {
				n = len(m)
				break
			}
			m := htmlTag.FindStringSubmatch(rest)
			if m == nil {
				break
			}
			n = len(m[0])
			name := strings.ToLower(m[2])
			switch {
			case void[name] || m[3] == "/":
			case m[1] == "":
				stack = append(stack, opener{'<', name, i, i + n})
			default:
				if k := last(func(o opener) bool { return o.c == '<' && o.name == name }); k >= 0 {
					o := stack[k]
					found = append(found, pair{open: mark{o.from, o.from, o.to}, shut: mark{i, i, i + n}})
					stack = slices.Delete(stack, k, k+1)
				}
			}
		case '[':
			start := i
			if i > from && s[i-1] == '!' {
				start--
			}
			stack = append(stack, opener{'[', "", start, i + 1})
		case ']':
			if k := last(func(o opener) bool { return o.c == '[' }); k >= 0 {
				o := stack[k]
				n = linkEnd(rest)
				found = append(found, pair{open: mark{o.to - 1, o.from, o.to}, shut: mark{i, i, i + n}})
				stack = stack[:k]
			}
		case '*', '_', '~', '=':
			n = runLength(rest)
			if c == '_' && intraword(s, i, n) || c == '=' && n < 2 {
				break
			}
			before, _ := utf8.DecodeLastRuneInString(s[from:i])
			after, _ := utf8.DecodeRuneInString(s[i+n:])
			at, left := i, n
			if i > from && !unicode.IsSpace(before) {
				for left > 0 {
					k := last(func(o opener) bool { return o.c == c })
					if k < 0 {
						break
					}
					o := &stack[k]
					w := min(left, o.to-o.from)
					found = append(found, pair{open: mark{o.to - w, o.to - w, o.to}, shut: mark{at, at, at + w}})
					at, left, o.to = at+w, left-w, o.to-w
					if o.to == o.from {
						stack = slices.Delete(stack, k, k+1)
					}
				}
			}
			if left > 0 && i+n < len(s) && !unicode.IsSpace(after) {
				stack = append(stack, opener{c, "", at, at + left})
			}
		}
		i += n
	}
	return found
}

// cut replaces each span of s by the placeholder. A pair that a span cuts
// through loses its other side too, so that nothing is left half open. A code
// span is closed or reopened instead, so that the rest of it stays code.
func cut(s string, spans []span, all []pair) string {
	for changed := true; changed; {
		changed = false
		slices.SortFunc(spans, func(a, b span) int { return cmp.Compare(a.from, b.from) })
		merged := spans[:0]
		for _, f := range spans {
			if n := len(merged); n > 0 && f.from < merged[n-1].to {
				merged[n-1].to = max(merged[n-1].to, f.to)
				continue
			}
			merged = append(merged, f)
		}
		spans = merged
		for i := range spans {
			f := &spans[i]
			for _, p := range all {
				for _, m := range []mark{p.open, p.shut} {
					if f.from <= m.key && m.key < f.to && (m.from < f.from || m.to > f.to) {
						f.from, f.to, changed = min(f.from, m.from), max(f.to, m.to), true
					}
				}
			}
		}
	}

	type edit struct {
		from, to int
		text     string
	}
	edits := make([]edit, 0, len(spans))
	for _, f := range spans {
		inside := func(m mark) bool { return f.from <= m.key && m.key < f.to }
		before, after := "", ""
		for _, p := range all {
			open, shut := inside(p.open), inside(p.shut)
			switch {
			case open == shut:
			case p.code && shut && strings.TrimSpace(s[p.open.to:f.from]) != "":
				before += s[p.shut.from:p.shut.to]
			case p.code && open && strings.TrimSpace(s[f.to:p.shut.from]) != "":
				after += s[p.open.from:p.open.to]
			case shut:
				edits = append(edits, edit{p.open.from, p.open.to, ""})
			default:
				edits = append(edits, edit{p.shut.from, p.shut.to, ""})
			}
		}
		edits = append(edits, edit{f.from, f.to, before + placeholder + after})
	}
	slices.SortFunc(edits, func(a, b edit) int { return cmp.Or(cmp.Compare(a.from, b.from), cmp.Compare(a.to, b.to)) })
	var b strings.Builder
	done := 0
	for _, e := range edits {
		if e.from < done { // the partner is inside another span
			continue
		}
		b.WriteString(s[done:e.from] + e.text)
		done = e.to
	}
	b.WriteString(s[done:])
	return b.String()
}
