// Package bib reads BibTeX and resolves the citations of a Markdown note.
package bib

import (
	"fmt"
	"regexp"
	"strings"
)

// Library holds the entries of a BibTeX file.
type Library struct {
	entries    map[string]map[string]string // key to fields; the first entry wins
	duplicated map[string]bool
	count      int
}

// Len returns the number of entries parsed, repeated keys included.
func (l *Library) Len() int { return l.count }

// Duplicated reports whether key appears on more than one entry.
func (l *Library) Duplicated(key string) bool { return l.duplicated[key] }

var (
	// entryStart is what tells an "@" in free text from the start of an entry.
	entryStart = regexp.MustCompile(`^@[A-Za-z]+\s*[{(]`)
	// stray is text between entries that can only be the rest of a broken one.
	stray = regexp.MustCompile(`^([,}=]|[A-Za-z_-]+\s*=)`)
)

type parser struct {
	s      string
	i      int
	start  int // position of the current entry
	macros map[string]string
}

// Parse reads a BibTeX file. A broken entry is an error that names its line.
func Parse(data []byte) (*Library, error) {
	p := &parser{s: strings.TrimPrefix(string(data), "\ufeff"), macros: map[string]string{}}
	for _, m := range strings.Fields("jan feb mar apr may jun jul aug sep oct nov dec") {
		p.macros[m] = m
	}
	l := &Library{entries: map[string]map[string]string{}, duplicated: map[string]bool{}}
	lineStart := true // nothing but space since the last newline or entry
	for p.i < len(p.s) {
		c, rest := p.s[p.i], p.s[p.i:]
		switch {
		case c == '\n':
			lineStart = true
			p.i++
		case c == ' ' || c == '\t' || c == '\r':
			p.i++
		case c == '@' && (lineStart || entryStart.MatchString(rest)):
			p.start = p.i
			key, fields, err := p.entry()
			if err != nil {
				return nil, err
			}
			if fields != nil {
				l.count++
				if _, ok := l.entries[key]; ok {
					l.duplicated[key] = true
				} else {
					l.entries[key] = fields
				}
			}
			lineStart = true
		case c == '%':
			p.skipLine()
		case lineStart && stray.MatchString(rest):
			return nil, fmt.Errorf("bib: line %d: text outside an entry: is a brace wrong above?", p.line(p.i))
		default:
			lineStart = false
			p.i++
		}
	}
	return l, nil
}

func (p *parser) line(i int) int { return 1 + strings.Count(p.s[:i], "\n") }

func (p *parser) errorf(format string, args ...any) error {
	return fmt.Errorf("bib: line %d: entry at line %d: %s",
		p.line(p.i), p.line(p.start), fmt.Sprintf(format, args...))
}

func (p *parser) skipLine() {
	if n := strings.IndexByte(p.s[p.i:], '\n'); n >= 0 {
		p.i += n
	} else {
		p.i = len(p.s)
	}
}

func (p *parser) space() { p.i = skipSpace(p.s, p.i) }

// eat skips space and then consumes c, if it is next.
func (p *parser) eat(c byte) bool {
	p.space()
	if p.i < len(p.s) && p.s[p.i] == c {
		p.i++
		return true
	}
	return false
}

// word reads up to space or one of the characters in stop.
func (p *parser) word(stop string) string {
	p.space()
	from := p.i
	for p.i < len(p.s) && !strings.ContainsRune(stop+" \t\r\n", rune(p.s[p.i])) {
		p.i++
	}
	return p.s[from:p.i]
}

// entry reads the entry at p.i. fields is nil for @string, @preamble and
// @comment.
func (p *parser) entry() (key string, fields map[string]string, err error) {
	p.i++ // "@"
	kind := strings.ToLower(p.word("{("))
	var end byte
	switch {
	case p.eat('{'):
		end = '}'
	case p.eat('('):
		end = ')'
	case kind == "comment":
		p.skipLine()
		return "", nil, nil
	default:
		return "", nil, p.errorf("expected '{' after @%s", kind)
	}
	switch kind {
	case "":
		return "", nil, p.errorf("missing entry type")
	case "comment", "preamble":
		return "", nil, p.skipBody(end)
	case "string":
		return "", nil, p.fields(end, p.macros)
	}
	key = p.word("," + string(end))
	if key == "" || strings.ContainsAny(key, "{=") {
		return "", nil, p.errorf("missing or bad citation key")
	}
	fields = map[string]string{}
	if p.eat(end) {
		return key, fields, nil
	}
	if !p.eat(',') {
		return "", nil, p.errorf("expected ',' after the key %q", key)
	}
	return key, fields, p.fields(end, fields)
}

func (p *parser) skipBody(end byte) error {
	depth := 0
	for ; p.i < len(p.s); p.i++ {
		switch c := p.s[p.i]; {
		case c == end && depth == 0:
			p.i++
			return nil
		case c == '{':
			depth++
		case c == '}':
			depth--
		}
	}
	return p.errorf("never closed")
}

// fields reads "name = value" pairs into out, through the closing delimiter.
func (p *parser) fields(end byte, out map[string]string) error {
	for {
		if p.eat(end) {
			return nil
		}
		name := strings.ToLower(p.word("={},()\"#@"))
		if name == "" || !p.eat('=') {
			return p.errorf("expected a field name and '=', or %q", end)
		}
		value, err := p.value()
		if err != nil {
			return err
		}
		out[name] = value
		if !p.eat(',') {
			if p.eat(end) {
				return nil
			}
			return p.errorf("expected ',' or %q after field %q", end, name)
		}
	}
}

// value reads one or more parts joined by "#".
func (p *parser) value() (string, error) {
	var b strings.Builder
	for {
		p.space()
		if p.i >= len(p.s) {
			return "", p.errorf("never closed")
		}
		switch p.s[p.i] {
		case '{':
			end := closing(p.s, p.i)
			if end == len(p.s) {
				return "", p.errorf("unbalanced braces")
			}
			b.WriteString(p.s[p.i+1 : end])
			p.i = end + 1
		case '"':
			from, depth := p.i+1, 0
			for p.i++; p.i < len(p.s) && (p.s[p.i] != '"' || depth > 0 || p.s[p.i-1] == '\\'); p.i++ {
				switch p.s[p.i] {
				case '{':
					depth++
				case '}':
					depth--
				}
			}
			if p.i >= len(p.s) {
				return "", p.errorf("unclosed quote")
			}
			b.WriteString(p.s[from:p.i])
			p.i++
		default:
			word := p.word(",#{}()=\"@")
			if word == "" {
				return "", p.errorf("missing value")
			}
			if v, ok := p.macros[strings.ToLower(word)]; ok {
				word = v
			}
			b.WriteString(word)
		}
		if !p.eat('#') {
			return b.String(), nil
		}
	}
}
