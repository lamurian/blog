package text

import (
	"errors"
	"regexp"
	"slices"
	"strings"
	"unicode"

	"github.com/goccy/go-yaml"
)

// goccy accepts some text that is not YAML and then folds a line into the value
// before it, or drops it. checkPublish therefore does not trust the parser
// alone with the publish flag:
//
//   - a top-level "publish" key, whatever its capitals and surrounding spaces,
//     is there once and says yes or no;
//   - every line that looks like a "publish:" field is that key, a field of a
//     nested map with the value written on it, or text inside a block scalar or
//     a quoted string. In any other case, and in any doubt, it is an error.
func checkPublish(block string, m map[string]any) error {
	unread := errors.New(`frontmatter has a "publish:" line that is not read as a field`)
	flag, found := "", 0
	for k, v := range m {
		if isPublish(k) {
			flag, found = k, found+1
			if !isAnswer(v) {
				return errors.New(`frontmatter "publish" is not true, false, yes, no, on or off`)
			}
		}
	}
	if found > 1 {
		return errors.New(`frontmatter has two "publish" keys`)
	}
	// goccy puts a key that follows an empty list item, at the same indent,
	// into that item. The flag then looks like a nested field, however its key
	// is written.
	if found == 0 && keyAfterEmptyItem(block) && walk(m, func(k string, _ any) bool { return isPublish(k) }) {
		return errors.New(`frontmatter may have lost "publish" after an empty list item`)
	}

	var (
		lines  = strings.Split(block, "\n")
		seen   []string // earlier lines of YAML structure
		top    []int    // "publish:" lines of the top-level map
		quote  byte     // the open quote of a multi-line string
		scalar = -1     // the indent of the line that opened a block scalar
		base   = -1     // the indent of the top-level map
		flow   = false  // the top-level map is in braces
		depth  = 0      // the braces and brackets still open
	)
	for i, line := range lines {
		text := strings.TrimLeft(line, " ")
		indent := len(line) - len(text)
		field := isPublishLine(line)
		switch {
		case quote != 0:
			if closes(line, quote) {
				quote = 0
			}
			switch {
			case !field:
			case indent <= base:
				top = append(top, i)
			case !inString(m, line):
				return unread
			}
			continue
		case scalar >= 0 && (strings.TrimSpace(line) == "" || indent > scalar):
			if field && (indent <= base || !inString(m, line)) {
				return unread
			}
			continue
		}
		scalar = -1
		if t := strings.TrimSpace(line); t == "" || t[0] == '#' {
			continue
		}
		// goccy loses track of "?" keys, so without a flag they are doubt too.
		if t := strings.TrimSpace(line); found == 0 && (t == "?" || isMarker(t, "?")) {
			return errors.New(`frontmatter has a "?" key and no "publish" key`)
		}
		if escapedKey.MatchString(line) {
			return errors.New("frontmatter has a key written with escapes")
		}
		if base < 0 {
			base, flow = indent, text[0] == '{'
		}
		if field {
			switch {
			case flow || indent <= base:
				top = append(top, i)
			case strings.HasPrefix(text, "\t") || !opensMap(seen, indent) || !nestedAsWritten(m, text):
				return unread
			}
		}
		seen = append(seen, line)
		if depth > 0 || flowOpener.MatchString(line) {
			depth += strings.Count(line, "{") + strings.Count(line, "[") -
				strings.Count(line, "}") - strings.Count(line, "]")
		}
		// Between braces there are no block scalars, and quotes are not
		// followed: a line there must be a field.
		if depth > 0 {
			continue
		}
		if blockHeader.MatchString(line) {
			scalar = indent
		} else if o := quoteOpener.FindStringSubmatchIndex(line); o != nil && !closes(line[o[3]:], line[o[2]]) {
			quote = line[o[2]]
		}
	}

	switch {
	case len(top) == 0:
		return nil
	case len(top) > 1 || found == 0:
		return unread
	case flow: // the line does not parse on its own
		return nil
	}
	// The flag must be what its line and the deeper lines say on their own.
	first := lines[top[0]]
	own := first + "\n"
	for _, line := range lines[top[0]+1:] {
		if line != "" && indentOf(line) <= indentOf(first) {
			break
		}
		own += line + "\n"
	}
	var alone map[string]any
	if yaml.Unmarshal([]byte(own), &alone) != nil {
		return unread
	}
	for k, v := range alone {
		if isPublish(k) && v == m[flag] {
			return nil
		}
	}
	return unread
}

func isPublish(key string) bool {
	return strings.EqualFold(strings.TrimFunc(key, isBlank), "publish")
}

func isAnswer(v any) bool {
	switch v := v.(type) {
	case bool:
		return true
	case string:
		switch strings.ToLower(strings.TrimFunc(v, isBlank)) {
		case "true", "false", "yes", "no", "on", "off":
			return true
		}
	}
	return false
}

// isPublishLine reports whether line starts with "publish" and a colon, ignoring
// case and after any spaces, quotes, "{", anchors and tags. goccy can read the
// last three as part of the key, after an empty block scalar for one.
func isPublishLine(line string) bool {
	skip := func(r rune) bool { return isBlank(r) || r == '"' || r == '\'' }
	open := func(r rune) bool { return skip(r) || r == '{' }
	s := strings.TrimLeftFunc(line, open)
	s = strings.TrimLeftFunc(s[len(leadingProperties.FindString(s)):], open)
	const name = "publish"
	return len(s) > len(name) && strings.EqualFold(s[:len(name)], name) &&
		strings.HasPrefix(strings.TrimLeftFunc(s[len(name):], skip), ":")
}

func indentOf(line string) int { return len(line) - len(strings.TrimLeft(line, " ")) }

// The start of a line up to its value: list dashes, a key, anchors and tags.
const beforeValue = `^[ \t]*(?:-[ \t]+)*(?:(?:"[^"]*"|'[^']*'|[^#"'\[{|> \t-][^#]*?|-[^# \t][^#]*?)[ \t]*:[ \t]+)?(?:[&!]\S*[ \t]+)*`

var (
	// A key such as "pub\x6cish", which hides its name from the line checks.
	escapedKey        = regexp.MustCompile(`^[ \t{-]*(?:[&!]\S*[ \t]+)*"[^"\\]*\\.(?:\\.|[^"\\])*"[ \t]*:`)
	leadingProperties = regexp.MustCompile(`^(?:[&!]\S*[ \t]+)*`)

	blockHeader = regexp.MustCompile(beforeValue + `[|>][0-9+-]*(?:[ \t]+#.*)?[ \t]*$`)
	quoteOpener = regexp.MustCompile(beforeValue + `(["'])`)
	flowOpener  = regexp.MustCompile(beforeValue + `[{\[]`)
	comment     = regexp.MustCompile(`[ \t]+#.*$`)
	properties  = regexp.MustCompile(`(?:[ \t]+[&!]\S*)+$`)
	listItem    = regexp.MustCompile(`^ *(?:-[ \t]+)+`)
	keyOnly     = regexp.MustCompile(`^[^#]*:(?:[ \t]|$)`)
	emptyItem   = regexp.MustCompile(`^ *(?:-[ \t]+)*-(?:[ \t]+[&!]\S*)*(?:[ \t]+#.*)?[ \t]*$`)
)

// keyAfterEmptyItem reports whether a line that is not a list item follows an
// empty one at the column of its dash.
func keyAfterEmptyItem(block string) bool {
	dashes := "" // the last line, up to its last dash, if it is an empty item
	for _, line := range strings.Split(block, "\n") {
		t := strings.TrimSpace(line)
		if t == "" || t[0] == '#' {
			continue
		}
		if i := indentOf(line); i < len(dashes) && dashes[i] == '-' && t[0] != '-' {
			return true
		}
		dashes = ""
		if emptyItem.MatchString(line) {
			before, _, _ := strings.Cut(line, "#")
			dashes = listItem.FindString(before + " ")
		}
	}
	return false
}

// closes reports whether s holds the closing quote.
func closes(s string, quote byte) bool {
	for i := 0; i < len(s); i++ {
		switch {
		case quote == '"' && s[i] == '\\':
			i++
		case s[i] != quote:
		case quote == '\'' && i+1 < len(s) && s[i+1] == '\'':
			i++
		default:
			return true
		}
	}
	return false
}

// opensMap reports whether a line indented by indent can be a field of a nested
// map, judging by the nearest earlier line that is indented less.
func opensMap(seen []string, indent int) bool {
	for i := len(seen) - 1; i >= 0; i-- {
		if indentOf(seen[i]) >= indent {
			continue
		}
		p := strings.TrimRightFunc(comment.ReplaceAllString(seen[i], ""), unicode.IsSpace)
		p = properties.ReplaceAllString(p, "")
		dashes := listItem.FindString(p)
		switch {
		case strings.HasSuffix(p, ":"), strings.HasSuffix(p, "{"), strings.HasSuffix(p, "["):
			return true
		case strings.HasSuffix(p, ",") && strings.ContainsAny(p, "{["):
			return true
		case strings.Trim(p, " -") == "": // an empty list item
			return true
		}
		// The second field of a list item: "- name: x" and then this line.
		return len(dashes) == indent && keyOnly.MatchString(p[len(dashes):])
	}
	return false
}

// nestedAsWritten reports whether a map below the top level has a publish key
// with the value that the line holds. A line that only opens a map, a list or a
// block scalar holds no value, so any nested publish key will do.
func nestedAsWritten(m map[string]any, line string) bool {
	_, value, _ := strings.Cut(line, ":")
	value = strings.TrimSpace(comment.ReplaceAllString(value, ""))
	open := value == "" || value[0] == '#' || strings.IndexByte("[{|>", value[0]) >= 0
	var want []any
	// In braces or brackets, a "," or the closer may follow the value.
	for _, l := range []string{line, strings.TrimRight(line, " \t,}]")} {
		var alone map[string]any
		if yaml.Unmarshal([]byte(l+"\n"), &alone) == nil {
			for k, v := range alone {
				if _, ok := v.([]any); !ok && isPublish(k) {
					if _, ok := v.(map[string]any); !ok {
						want = append(want, v)
					}
				}
			}
		}
	}
	for _, top := range m {
		if walk(top, func(k string, v any) bool {
			if !isPublish(k) {
				return false
			}
			switch v.(type) {
			case map[string]any, []any:
				return open
			}
			return open || slices.Contains(want, v)
		}) {
			return true
		}
	}
	return false
}

// inString reports whether a string value holds the line up to its colon, so
// that the parser too took the line for text.
func inString(m map[string]any, line string) bool {
	start := strings.TrimLeftFunc(line, isBlank)
	start = start[:strings.IndexByte(start, ':')+1]
	return walk(m, func(_ string, v any) bool {
		s, ok := v.(string)
		return ok && strings.Contains(s, start)
	})
}

// walk calls match on v and everything in it, with the key each value has, until
// match returns true.
func walk(v any, match func(key string, v any) bool) bool {
	var visit func(key string, v any) bool
	visit = func(key string, v any) bool {
		if match(key, v) {
			return true
		}
		switch v := v.(type) {
		case map[string]any:
			for k, e := range v {
				if visit(k, e) {
					return true
				}
			}
		case []any:
			for _, e := range v {
				if visit("", e) {
					return true
				}
			}
		}
		return false
	}
	return visit("", v)
}
