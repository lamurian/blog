package sitecheck

import (
	"html"
	"strings"
)

// A small HTML tokenizer: enough for the pages Hugo and remark write. The
// module has no HTML parser among its dependencies.

const (
	textToken = iota
	startTag
	endTag
	commentToken // comments, doctypes and processing instructions
)

type attr struct {
	name, value string // the value has its entities decoded
	start, end  int    // where the value is written in the source
}

type token struct {
	kind   int
	name   string // of a tag; of the raw text element that holds a text
	id     string // of the raw text element that holds a text
	text   string
	attrs  []attr
	closed bool // written as "<x/>"
}

func (t token) get(name string) string {
	for _, a := range t.attrs {
		if a.name == name {
			return a.value
		}
	}
	return ""
}

const blank = " \t\r\n\f"

func isLetter(c byte) bool { return c|0x20 >= 'a' && c|0x20 <= 'z' }

func tokenize(s string) (tokens []token) {
	text := 0 // start of the pending text
	flush := func(to int) {
		if to > text {
			tokens = append(tokens, token{kind: textToken, text: html.UnescapeString(s[text:to])})
		}
	}
	// skip returns the position after the next end mark, from i on.
	skip := func(i int, mark string) int {
		if j := strings.Index(s[i:], mark); j >= 0 {
			return i + j + len(mark)
		}
		return len(s)
	}
	svg := 0 // open <svg> elements, where "/>" closes any element
	for i := 0; i < len(s); {
		if s[i] != '<' || i+1 == len(s) {
			i++
			continue
		}
		switch c := s[i+1]; {
		case strings.HasPrefix(s[i:], "<!--"):
			flush(i)
			i = skip(i+2, "-->")
			tokens = append(tokens, token{kind: commentToken})
		case c == '!' || c == '?':
			flush(i)
			i = skip(i, ">")
			tokens = append(tokens, token{kind: commentToken})
		case c == '/' && i+2 < len(s) && isLetter(s[i+2]):
			flush(i)
			end := skip(i, ">")
			name := s[i+2 : end]
			if j := strings.IndexAny(name, blank+"/>"); j >= 0 {
				name = name[:j]
			}
			name = strings.ToLower(name)
			if name == "svg" && svg > 0 {
				svg--
			}
			tokens = append(tokens, token{kind: endTag, name: name})
			i = end
		case isLetter(c):
			flush(i)
			var t token
			t, i = readTag(s, i+1)
			tokens = append(tokens, t)
			if t.name == "svg" && !t.closed {
				svg++
			}
			if t.closed && svg > 0 {
				break // no raw text follows
			}
			switch t.name {
			case "script", "style", "textarea", "title":
				end := i
				for end < len(s) && !closes(s[end:], t.name) {
					end++
				}
				body := s[i:end]
				if t.name == "textarea" || t.name == "title" {
					body = html.UnescapeString(body)
				}
				tokens = append(tokens, token{kind: textToken, name: t.name, id: t.get("id"), text: body})
				i = end
			}
		default:
			i++
			continue
		}
		text = i
	}
	flush(len(s))
	return tokens
}

// closes reports whether s starts with the end tag of name.
func closes(s, name string) bool {
	return len(s) >= len(name)+2 && s[0] == '<' && s[1] == '/' && strings.EqualFold(s[2:len(name)+2], name)
}

// readTag reads a start tag whose name begins at i, and returns the position
// after it.
func readTag(s string, i int) (token, int) {
	until := func(set string) string {
		from := i
		for i < len(s) && !strings.ContainsRune(set, rune(s[i])) {
			i++
		}
		return s[from:i]
	}
	spaces := func(set string) {
		for i < len(s) && strings.ContainsRune(set, rune(s[i])) {
			i++
		}
	}
	t := token{kind: startTag, name: strings.ToLower(until(blank + "/>"))}
	for {
		gap := i
		spaces(blank + "/")
		if i >= len(s) || s[i] == '>' {
			t.closed = strings.HasSuffix(s[gap:i], "/")
			return t, min(i+1, len(s))
		}
		from := i
		i++ // a name may start with "="
		until(blank + "/>=")
		a := attr{name: strings.ToLower(s[from:i])}
		spaces(blank)
		if i < len(s) && s[i] == '=' {
			i++
			spaces(blank)
			if i < len(s) && (s[i] == '"' || s[i] == '\'') {
				q := s[i : i+1]
				i++
				a.start = i
				until(q)
				a.end = i
				i = min(i+1, len(s))
			} else {
				a.start = i
				until(blank + ">")
				a.end = i
			}
			a.value = html.UnescapeString(s[a.start:a.end])
		}
		t.attrs = append(t.attrs, a)
	}
}
