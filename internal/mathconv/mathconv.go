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
	quoteRE = regexp.MustCompile(`^(?:[ \t]*>)*`)
	pipeRE  = regexp.MustCompile(`\\.|\|`)
	// A line that starts a new block, which no inline span reaches across.
	blockRE = regexp.MustCompile(`^[ \t]*(?:$|#{1,6}[ \t]|\||(?:[-*+]|[0-9]+[.)])[ \t])`)
)

// Convert returns body with every $...$ math span written as \(...\), and
// reports whether the body has math of any form. Fenced code blocks and code
// spans are left alone, as are $$...$$, \(...\) and \[...\]; only in a table
// row is a "|" inside \(...\) written as \vert, so that it does not end the cell.
func Convert(body string) (out string, hasMath bool) {
	var res, block strings.Builder
	flush := func() {
		if convertBlock(&res, block.String()) {
			hasMath = true
		}
		block.Reset()
	}

	fence, depth := "", 0 // the open fence and its block quote depth
	for _, line := range strings.SplitAfter(body, "\n") {
		text := strings.TrimRight(line, "\r\n")
		m := fenceRE.FindStringSubmatch(text)
		if fence != "" {
			// Leaving the block quote also ends the fence.
			if strings.Count(quoteRE.FindString(text), ">") >= depth {
				res.WriteString(line)
				if m != nil && strings.HasPrefix(m[2], fence) && strings.TrimSpace(m[3]) == "" {
					fence = ""
				}
				continue
			}
			fence = ""
		}
		// Backticks after a backtick fence make it a code span instead.
		if m != nil && (m[2][0] == '~' || !strings.Contains(m[3], "`")) {
			flush()
			res.WriteString(line)
			fence, depth = m[2], strings.Count(m[1], ">")
			continue
		}
		if blockRE.MatchString(text[len(quoteRE.FindString(text)):]) {
			flush()
		}
		block.WriteString(line)
	}
	flush()
	return res.String(), hasMath
}

// convertBlock writes s, a run of prose lines, to w with its math converted,
// and reports whether it holds math.
func convertBlock(w *strings.Builder, s string) (hasMath bool) {
	row := strings.HasPrefix(strings.TrimLeft(s, " \t>"), "|")
	inline := func(tex string) {
		if row {
			tex = pipes(tex)
		}
		w.WriteString(`\(` + tex + `\)`)
	}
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
				if j := strings.Index(s[i+2:], closer); j >= 0 {
					n, hasMath = j+4, true
					if closer == `\)` {
						inline(s[i+2 : i+2+j])
						i += n
						continue
					}
				}
			}
		case '`':
			n = codeSpan(s[i:])
		case '$':
			if strings.HasPrefix(s[i:], "$$") {
				n = 2
				if j := strings.Index(s[i+2:], "$$"); j >= 0 {
					n, hasMath = j+4, true
				}
				break
			}
			if j := closing(s[i:]); j > 0 {
				inline(s[i+1 : i+j])
				hasMath = true
				i += j + 1
				continue
			}
		}
		w.WriteString(s[i : i+n])
		i += n
	}
	return hasMath
}

// pipes writes each unescaped "|" of tex as \vert, which looks the same.
func pipes(tex string) string {
	return pipeRE.ReplaceAllStringFunc(tex, func(m string) string {
		if m == "|" {
			return `\vert `
		}
		return m // an escaped character
	})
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
			if last := in[len(in)-1]; (last == '^' || last == '_') && !strings.HasSuffix(in[:len(in)-1], `\`) {
				return 0
			}
			return i
		}
	}
	return 0
}

func isDigit(c byte) bool { return c >= '0' && c <= '9' }
