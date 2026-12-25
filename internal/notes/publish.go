package notes

import (
	"regexp"
	"strings"
	"unicode"

	"github.com/lamurian/blog/internal/text"
)

// classify reads one note and decides whether it may be published. Every doubt
// keeps it unpublished.
func classify(name string, data []byte) *note {
	n := readNote(name, data)
	switch n.state {
	case private:
		for key, v := range n.front {
			if strings.EqualFold(trim(key), "title") {
				n.hiddenTitle = scalar(v)
			}
		}
	case skipped:
		n.hiddenTitle = titleLine(data)
	}
	return n
}

var titleField = regexp.MustCompile(`(?i)^title\s*:(.*)$`)

// titleLine reads the title of a note whose frontmatter cannot be trusted: the
// first "title:" line of the first 40, without its quotes.
func titleLine(data []byte) string {
	s := strings.ReplaceAll(strings.ToValidUTF8(string(data), "\ufffd"), "\r\n", "\n")
	s = strings.ReplaceAll(s, "\r", "\n")
	for i, line := range strings.SplitN(s, "\n", 41) {
		m := titleField.FindStringSubmatch(trim(line))
		if i == 40 || m == nil {
			continue
		}
		v := trim(m[1])
		if len(v) > 1 && v[0] == v[len(v)-1] && (v[0] == '"' || v[0] == '\'') {
			quoted := v[1 : len(v)-1]
			if v[0] == '\'' {
				return strings.ReplaceAll(quoted, "''", "'")
			}
			return strings.NewReplacer(`\"`, `"`, `\\`, `\`).Replace(quoted)
		}
		if v != "" && (v[0] == '|' || v[0] == '>') {
			return "" // the title is on the lines below
		}
		return v
	}
	return ""
}

func readNote(name string, data []byte) *note {
	front, body, err := text.SplitFrontmatter(data)
	if err != nil {
		return &note{path: name, state: skipped}
	}
	n := &note{path: name, front: front, body: body}
	// Lines may end in CRLF or CR alone.
	first := strings.TrimPrefix(string(data), "\ufeff")
	if i := strings.IndexAny(first, "\r\n"); i >= 0 {
		first = first[:i]
	}
	if strings.TrimRight(first, " \t") != "---" {
		if saysNo(body) {
			n.state = skipped
		}
		return n
	}
	n.state = flag(front)
	return n
}

// trim removes the blank characters the frontmatter reader ignores.
func trim(s string) string {
	return strings.TrimFunc(s, func(r rune) bool { return unicode.IsSpace(r) || r == '\ufeff' || r == '\u200b' })
}

// flag reads the publish field.
func flag(front map[string]any) state {
	result, found := published, 0
	for key, v := range front {
		if !strings.EqualFold(trim(key), "publish") {
			continue
		}
		found++
		answer := ""
		switch v := v.(type) {
		case bool:
			answer = map[bool]string{true: "yes", false: "no"}[v]
		case string:
			answer = strings.ToLower(trim(v))
		}
		switch answer {
		case "true", "yes", "on":
			result = published
		case "false", "no", "off":
			result = private
		default:
			return skipped
		}
	}
	if found > 1 {
		return skipped
	}
	return result
}

var (
	heading = regexp.MustCompile(`^#{1,6}[ \t]`)
	refusal = regexp.MustCompile(`(?i)^(?:publish|"publish"|'publish')\s*:\s*(?:false|no|off|"(?:false|no|off)"|'(?:false|no|off)')(?:\s*#.*)?$`)
)

// saysNo applies the 40-line rule to a file without frontmatter.
func saysNo(body string) bool {
	for i, line := range strings.SplitN(body, "\n", 41) {
		if i == 40 || heading.MatchString(line) {
			break
		}
		if refusal.MatchString(trim(line)) {
			return true
		}
	}
	return false
}
