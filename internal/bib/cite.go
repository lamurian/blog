package bib

import (
	"bytes"
	"regexp"
	"slices"
	"strconv"
	"strings"
)

var group = regexp.MustCompile(`\[[^\[\]\n]*\]`)

// Cite replaces the citations of a note body with numbered links. It returns
// the new body, the cited references in order of first use and the unknown
// keys, once each.
func (l *Library) Cite(body string) (out string, refs []Reference, unknown []string) {
	mask, blocks := maskCode(body)
	numbers := map[string]int{}

	// cite renders one item, or reports that it is not a known citation.
	cite := func(item string) (string, bool) {
		rest, ok := strings.CutPrefix(item, "@")
		if !ok {
			return item, false
		}
		key, tail := rest, ""
		if i := strings.IndexAny(rest, ", \t"); i >= 0 {
			key, tail = rest[:i], rest[i:]
		}
		fields, known := l.entries[key]
		if !known {
			if key != "" && !slices.Contains(unknown, key) {
				unknown = append(unknown, key)
			}
			return item, false
		}
		if tail != "" && !strings.HasPrefix(tail, ", ") {
			return item, false
		}
		if numbers[key] == 0 {
			refs = append(refs, reference(key, fields))
			numbers[key] = len(refs)
		}
		return "[" + strconv.Itoa(numbers[key]) + "](#ref-" + key + ")" + tail, true
	}

	var b strings.Builder
	done := 0
	for _, m := range group.FindAllIndex(mask, -1) {
		from, to := m[0], m[1]
		if bytes.IndexByte(mask[from:to], '@') < 0 {
			continue
		}
		// The first block that ends after the group holds it.
		i, _ := slices.BinarySearchFunc(blocks, to, func(b [2]int, to int) int { return b[1] - to })
		start, end := blocks[i][0], blocks[i][1]
		if isLink(mask[start:end], from-start, to-start) {
			continue
		}
		var items []string
		found := false
		// Split where the mask has ";", so that one inside code does not count.
		for at := from + 1; at < to; {
			end := to - 1
			if i := bytes.IndexByte(mask[at:end], ';'); i >= 0 {
				end = at + i
			}
			if item := strings.TrimSpace(body[at:end]); item != "" {
				text, ok := cite(item)
				items = append(items, text)
				found = found || ok
			}
			at = end + 1
		}
		if !found {
			continue
		}
		b.WriteString(body[done:from])
		b.WriteString("[" + strings.Join(items, ", ") + "]")
		done = to
	}
	b.WriteString(body[done:])
	return b.String(), refs, unknown
}

// isLink reports whether the brackets at s[from:to], in the block s, are
// escaped or belong to a link or wikilink.
func isLink(s []byte, from, to int) bool {
	before, after := s[:from], s[to:]
	if escaped(s, from) || bytes.HasSuffix(before, []byte("[")) || bytes.HasPrefix(after, []byte("(")) {
		return true
	}
	// Otherwise it is in link text if a "[" before it is closed after it by a
	// "]" that a destination or label follows. Brackets may nest, so every "["
	// still open before the group is tried.
	depth, open := 0, 0
	for i := from - 1; i >= 0; i-- {
		switch {
		case escaped(s, i):
		case s[i] == ']':
			depth++
		case s[i] == '[' && depth == 0:
			open++
		case s[i] == '[':
			depth--
		}
	}
	depth = 0
	for i := to; i < len(s) && open > 0; i++ {
		switch {
		case escaped(s, i):
		case s[i] == '[':
			depth++
		case s[i] == ']' && depth > 0:
			depth--
		case s[i] == ']':
			next := s[i+1:]
			if bytes.HasPrefix(next, []byte("(")) || bytes.HasPrefix(next, []byte("[")) {
				return true
			}
			open--
		}
	}
	return false
}

// escaped reports whether an odd number of backslashes precedes s[i].
func escaped(s []byte, i int) bool {
	return (i-len(bytes.TrimRight(s[:i], `\`)))%2 == 1
}
