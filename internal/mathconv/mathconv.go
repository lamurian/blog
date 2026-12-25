// Package mathconv rewrites the single-dollar math of a Markdown note to
// \(...\), which Hugo can be told to typeset without mistaking currency for
// math. The exact rule is in testdata/README.md.
package mathconv

import (
	"regexp"
	"strings"
)

var (
	// A fence may sit in a block quote, be indented in a list, or follow a
	// list marker.
	fenceRE = regexp.MustCompile("^((?:[ \t]*>)*)[ \t]*(?:(?:[-*+]|[0-9]+[.)])[ \t]+)?(`{3,}|~{3,})(.*)$")
	// A closing fence has no list marker.
	closeRE = regexp.MustCompile("^([ \t]*)(`{3,}|~{3,})[ \t]*$")
	quoteRE = regexp.MustCompile(`^(?:[ \t]*>)*`)
	listRE  = regexp.MustCompile(`^([ \t]*)([-*+]|[0-9]+[.)])([ \t]+|$)`)
	// A line that starts a new block, which no inline span reaches across.
	blockRE = regexp.MustCompile(`^[ \t]*(?:$|#{1,6}[ \t]|\||(?:[-*+]|[0-9]+[.)])[ \t])`)
	// Such lines that do not end display math: a "|", or a number other than 1.
	inDisplayRE = regexp.MustCompile(`^[ \t]*(?:\||0*(?:[02-9]|[1-9][0-9]+)[.)])`)
	// The row under a table header, and the lines that end a table.
	delimRE = regexp.MustCompile(`^[ \t]*\|?[ \t]*:?-+:?[ \t]*(?:\|[ \t]*:?-+:?[ \t]*)*\|?[ \t]*$`)
	endRE   = regexp.MustCompile(`^[ \t]*(?:$|#{1,6}(?:[ \t]|$)|(?:[-*+]|0*1[.)])(?:[ \t]|$)|` +
		`(?:\*[ \t]*){3,}$|(?:-[ \t]*){3,}$|(?:_[ \t]*){3,}$|<(?:!--|/?(?:div|p|table|details)\b))`)
	pipeRE = regexp.MustCompile(`\\.|\|`)
	// A command, the start of an array with column types, or one byte of TeX.
	tokenRE = regexp.MustCompile(`(?s)\\begin\s*\{(?:d|sub)?array\}|\\[A-Za-z]+|\\.|.`)
)

// textArg tells which argument of a command KaTeX reads as text. The column
// types of an array are read the same way: neither accepts \vert.
var textArg = map[string]int{
	`\text`: 1, `\textbf`: 1, `\textit`: 1, `\textmd`: 1, `\textnormal`: 1,
	`\textrm`: 1, `\textsf`: 1, `\texttt`: 1, `\textup`: 1, `\emph`: 1,
	`\mbox`: 1, `\hbox`: 1, `\fbox`: 1, `\underbar`: 1, `\angl`: 1,
	`\clap`: 1, `\llap`: 1, `\rlap`: 1,
	`\colorbox`: 2, `\raisebox`: 2, `\fcolorbox`: 3,
}

// Convert returns body with every $...$ math span written as \(...\), and
// reports whether the body has math of any form. Fenced code blocks and code
// spans are left alone, as are $$...$$, \(...\) and \[...\]. In a table row a
// "|" inside math is written as \vert, so that it does not end the cell; a span
// with a "|" in text or in column types, where \vert does not work, stays as
// written.
func Convert(body string) (out string, hasMath bool) {
	var res, block strings.Builder
	write := func(s string, row bool) {
		math, _ := convertBlock(&res, s, row)
		hasMath = hasMath || math
	}
	flush := func() {
		write(block.String(), false)
		block.Reset()
	}

	lines := strings.SplitAfter(body, "\n")
	fence, depth, indent := "", 0, 0 // the open fence, its quote depth and the most its closer is indented
	table := -1                      // the quote depth of the open table
	var items []int                  // the content indents of the open list items
	blank := false
	quoted := 0 // the quote depth of block
	for i := 0; i < len(lines); i++ {
		line := lines[i]
		quotes, rest := split(line)
		if fence != "" {
			// Leaving the block quote also ends the fence.
			if quotes >= depth {
				res.WriteString(line)
				m := closeRE.FindStringSubmatch(rest)
				if quotes == depth && m != nil && strings.HasPrefix(m[2], fence) && width(m[1]) <= indent {
					fence = ""
				}
				continue
			}
			fence = ""
		}

		col := width(rest[:len(rest)-len(strings.TrimLeft(rest, " \t"))])
		m := fenceRE.FindStringSubmatch(strings.TrimRight(line, "\r\n"))
		// Backticks after a backtick fence make it a code span instead.
		opens := m != nil && (m[2][0] == '~' || !strings.Contains(m[3], "`"))
		item := listRE.FindStringSubmatch(rest)
		if rest != "" && (blank || item != nil || opens) {
			for len(items) > 0 && items[len(items)-1] > col {
				items = items[:len(items)-1]
			}
		}
		blank = strings.TrimSpace(rest) == ""
		if item != nil {
			gap := len(item[3])
			if gap == 0 || gap > 4 {
				gap = 1
			}
			col += len(item[2]) + gap
			items = append(items, col)
		}
		container := 0
		if len(items) > 0 {
			container = items[len(items)-1]
		}

		if opens {
			flush()
			res.WriteString(line)
			fence, depth, indent, table = m[2], quotes, container+3, -1
			// Deeper than that it is an indented block that shows a fence.
			if col > indent {
				indent = col
			}
			continue
		}
		if table >= 0 {
			if quotes <= table && !endRE.MatchString(rest) {
				write(line, true)
				continue
			}
			table = -1
		}
		level := quotes // the quote depth of the paragraph the line is in
		if block.Len() > 0 {
			level = max(level, quoted)
		}
		if i+1 < len(lines) && isTable(rest, level, lines[i+1], container+3) {
			flush()
			write(line, true)
			write(lines[i+1], true)
			table = level
			i++
			continue
		}
		if blockRE.MatchString(rest) {
			open := false
			if inDisplayRE.MatchString(rest) {
				_, open = convertBlock(&strings.Builder{}, block.String(), false)
			}
			if !open {
				flush()
			}
		}
		// A deeper quote starts a new block; a shallower line carries it on.
		if block.Len() == 0 || quotes > quoted {
			flush()
			quoted = quotes
		}
		block.WriteString(line)
	}
	flush()
	return res.String(), hasMath
}

// split returns the block quote depth of line and what follows the markers.
func split(line string) (quotes int, rest string) {
	text := strings.TrimRight(line, "\r\n")
	q := quoteRE.FindString(text)
	if q == "" {
		return 0, text
	}
	return strings.Count(q, ">"), strings.TrimPrefix(text[len(q):], " ")
}

// width returns the columns that the leading white space s takes.
func width(s string) (n int) {
	for _, c := range s {
		if c == '\t' {
			n += 4 - n%4
		} else {
			n++
		}
	}
	return n
}

// isTable reports whether next is a delimiter row that makes a table of the
// header line before it.
func isTable(header string, quotes int, next string, maxIndent int) bool {
	q, delim := split(next)
	if q > quotes || !delimRE.MatchString(delim) || !strings.ContainsAny(delim, "|:") ||
		width(delim[:len(delim)-len(strings.TrimLeft(delim, " \t"))]) > maxIndent ||
		strings.HasPrefix(strings.TrimSpace(delim), "- ") {
		return false
	}
	header = strings.TrimPrefix(header, listRE.FindString(header))
	if strings.TrimSpace(header) == "" || strings.HasPrefix(header, "#") {
		return false
	}
	// Count the cells as they will be once the pipes in math are gone.
	var converted strings.Builder
	convertBlock(&converted, header, true)
	return cells(converted.String()) <= cells(delim) // Hugo pads a short header
}

// cells returns the number of cells in a table row.
func cells(row string) int {
	row = strings.TrimPrefix(strings.TrimSpace(row), "|")
	n, end := 1, 0
	for _, m := range pipeRE.FindAllStringIndex(row, -1) {
		if row[m[0]] == '|' {
			n, end = n+1, m[1]
		}
	}
	if end > 0 && end == len(row) {
		n-- // the closing pipe
	}
	return n
}

// convertBlock writes s, a run of prose lines or one table row, to w with its
// math converted. It reports whether s holds math, and whether it leaves
// display math open.
func convertBlock(w *strings.Builder, s string, row bool) (hasMath, open bool) {
	for i := 0; i < len(s); {
		n := 1 // bytes of s to copy unchanged
		switch s[i] {
		case '\\':
			n = min(2, len(s)-i) // an escaped character
			if n == 2 && (s[i+1] == '(' || s[i+1] == '[') {
				closer := `\)`
				if s[i+1] == '[' {
					closer = `\]`
				}
				j := strings.Index(s[i+2:], closer)
				if j < 0 {
					open = open || closer == `\]`
					break
				}
				n = j + 4
				if row && closer == `\)` {
					if tex, ok := pipes(s[i+2 : i+2+j]); ok {
						w.WriteString(`\(` + tex + `\)`)
						i, hasMath = i+n, true
					} else { // the cell ends inside it: no math
						w.WriteString(s[i : i+n])
						i += n
					}
					continue
				}
				hasMath = true
			}
		case '`':
			n = codeSpan(s[i:])
		case '$':
			if strings.HasPrefix(s[i:], "$$") {
				n = 2
				if j := strings.Index(s[i+2:], "$$"); j >= 0 {
					n, hasMath = j+4, true
				} else {
					open = true
				}
				break
			}
			if j := closing(s[i:]); j > 0 {
				tex, ok := s[i+1:i+j], true
				if row {
					tex, ok = pipes(tex)
				}
				if ok {
					w.WriteString(`\(` + tex + `\)`)
					hasMath = true
					i += j + 1
					continue
				}
				n = j + 1
			}
		}
		w.WriteString(s[i : i+n])
		i += n
	}
	return hasMath, open
}

// pipes writes each unescaped "|" of tex as \vert, which looks the same. It
// fails on one that KaTeX reads as text or as a column type, where \vert stops
// the build or is printed by name.
func pipes(tex string) (string, bool) {
	type mode struct {
		text bool
		next int
	}
	var out strings.Builder
	var outer []mode // the modes around the open groups
	text, verb := false, false
	next := 0 // which argument from here is read as text; 1 is the next one
	for _, t := range tokenRE.FindAllString(tex, -1) {
		switch {
		case strings.TrimSpace(t) == "":
		case t == "{":
			outer = append(outer, mode{text, max(next-1, 0)})
			text, next = text || next == 1, 0
		// "$" and "\(" go from text to math and back.
		case text && (t == "$" || t == `\(`):
			outer = append(outer, mode{text: true})
			text, next = false, 0
		case t == "}" || t == "$" || t == `\)`:
			if n := len(outer); n > 0 {
				text, next, outer = outer[n-1].text, outer[n-1].next, outer[:n-1]
			}
		case t == "|":
			if text || verb || next == 1 {
				return tex, false
			}
			next = max(next-1, 0)
			t = `\vert `
		case strings.HasPrefix(t, `\begin`) && len(t) > len(`\begin`):
			next = 1
		default:
			next = max(next-1, 0)
			if n, ok := textArg[t]; ok {
				next = n
			}
			verb = verb || t == `\verb` // its argument is printed as it is
		}
		out.WriteString(t)
	}
	return out.String(), true
}

// codeSpan returns the length of the code span that s starts with, or of its
// opening backticks when no run of the same length closes them.
func codeSpan(s string) int {
	open := len(s) - len(strings.TrimLeft(s, "`"))
	for i := open; i < len(s); {
		j := strings.IndexByte(s[i:], '`')
		if j < 0 {
			break
		}
		i += j
		run := len(s[i:]) - len(strings.TrimLeft(s[i:], "`"))
		i += run
		if run == open {
			return i
		}
	}
	return open
}

// closing returns the index of the "$" that closes the math opened by s[0],
// or 0 when s does not start with math.
func closing(s string) int {
	const space = " \t\r\n"
	if len(s) < 2 || strings.IndexByte(space, s[1]) >= 0 {
		return 0
	}
	for i := 1; i < len(s); i++ {
		switch s[i] {
		case '\n', '`': // math is on one line and holds no code
			return 0
		case '\\':
			if i+1 < len(s) && s[i+1] != '\n' {
				i++
			}
		case '$':
			if strings.IndexByte(space, s[i-1]) >= 0 {
				return 0
			}
			if i+1 < len(s) && (s[i+1] == '$' || isDigit(s[i+1])) {
				return 0
			}
			in := s[1:i]
			// "$5 and 10$" is money, "$5 \times 10$" is math.
			if isDigit(in[0]) && strings.ContainsAny(in, " \t") && !strings.ContainsAny(in, `\^_={`) {
				return 0
			}
			// A superscript or subscript with nothing after it is not valid
			// TeX, and would fail the site build.
			// An odd number of backslashes before it escapes it.
			last, head := in[len(in)-1], in[:len(in)-1]
			if (last == '^' || last == '_') && (len(head)-len(strings.TrimRight(head, `\`)))%2 == 0 {
				return 0
			}
			return i
		}
	}
	return 0
}

func isDigit(c byte) bool { return c >= '0' && c <= '9' }
