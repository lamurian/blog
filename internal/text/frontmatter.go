package text

import (
	"errors"
	"fmt"
	"regexp"
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/goccy/go-yaml"
	"github.com/goccy/go-yaml/ast"
	"github.com/goccy/go-yaml/parser"
)

// SplitFrontmatter splits a Markdown file into its YAML frontmatter and body.
// A leading BOM is dropped and CRLF or CR becomes LF, in the body too. A file
// whose first non-blank line is not "---" has an empty map and is all body.
// Dates stay strings, exactly as written.
//
// The publish flag must never be lost, so it fails rather than guess: when the
// file is not UTF-8, "---" comes after blank space or carries text, the block is
// never closed, is not valid YAML or is not a mapping, or holds a duplicate
// key, a merge key, another document marker, a control character or a "publish"
// that is not read as written. The errors never quote the file, so they are safe
// to print for a note that may be unpublished.
func SplitFrontmatter(src []byte) (front map[string]any, body string, err error) {
	if !utf8.Valid(src) {
		return nil, "", errors.New("file is not UTF-8")
	}
	s := strings.TrimPrefix(string(src), "\ufeff")
	s = strings.ReplaceAll(s, "\r\n", "\n")
	s = strings.ReplaceAll(s, "\r", "\n")
	lead := strings.TrimLeftFunc(s, func(r rune) bool {
		return unicode.IsSpace(r) || r == '\ufeff' || r == '\u200b'
	})
	opener, _, _ := strings.Cut(lead, "\n")
	if !isDelimiter(opener) && !isMarker(opener, "---") {
		return map[string]any{}, s, nil
	}
	if len(lead) != len(s) || !isDelimiter(opener) {
		return nil, "", errors.New(`frontmatter does not start with a plain "---" first line`)
	}
	_, rest, _ := strings.Cut(s, "\n")
	var block strings.Builder
	for rest != "" {
		var line string
		line, rest, _ = strings.Cut(rest, "\n")
		if isDelimiter(line) {
			front, err = parseBlock(block.String())
			if err != nil {
				return nil, "", err
			}
			return front, rest, nil
		}
		if strings.TrimRight(line, " \t") == "..." || isMarker(line, "...") || isMarker(line, "---") {
			return nil, "", errors.New("frontmatter holds a YAML document marker")
		}
		block.WriteString(line + "\n")
	}
	return nil, "", errors.New("frontmatter is never closed")
}

func isDelimiter(line string) bool { return strings.TrimRight(line, " \t") == "---" }

// isMarker reports whether line is the YAML marker followed by more text.
func isMarker(line, marker string) bool {
	rest, ok := strings.CutPrefix(line, marker)
	return ok && strings.TrimRight(rest, " \t") != "" && (rest[0] == ' ' || rest[0] == '\t')
}

var publishLine = regexp.MustCompile(`(?m)^(?:publish|"publish"|'publish')[ \t]*:`)

// parseBlock decodes the lines between the two "---".
func parseBlock(block string) (map[string]any, error) {
	invalid := errors.New("frontmatter is not valid YAML")
	for _, r := range block {
		if r != '\n' && r != '\t' && r != '\u0085' && !printable(r) {
			return nil, errors.New("frontmatter holds a control character")
		}
	}
	// goccy rejects duplicate keys, but lets a merge key override an explicit
	// one.
	file, err := parser.ParseBytes([]byte(block), 0)
	if err != nil || len(file.Docs) > 1 {
		return nil, invalid
	}
	for _, doc := range file.Docs {
		if doc.Body != nil && len(ast.Filter(ast.MergeKeyType, doc.Body)) > 0 {
			return nil, errors.New("frontmatter holds a merge key")
		}
	}
	var v any
	if err := yaml.Unmarshal([]byte(block), &v); err != nil {
		return nil, invalid
	}
	m, ok := v.(map[string]any)
	if v != nil && !ok {
		return nil, errors.New("frontmatter is not a mapping")
	}
	if m == nil {
		m = map[string]any{}
	}
	if !publishKept(block, m) {
		return nil, errors.New(`frontmatter "publish" is not read as written`)
	}
	return m, nil
}

// publishKept guards the publish flag against goccy accepting text that is not
// YAML, such as "{a\n:}" without commas, and reading the flag as part of it. The
// flag must be a single value and, when a line of the block starts with
// "publish:", it must be what that line and its indented lines say on their own.
func publishKept(block string, m map[string]any) bool {
	flag, found := m["publish"]
	switch flag.(type) {
	case map[string]any, []any:
		return false
	}
	lines := publishLine.FindAllStringIndex(block, -1)
	if len(lines) == 0 {
		return true
	}
	first, rest, _ := strings.Cut(block[lines[0][0]:], "\n")
	own := first + "\n"
	for rest != "" {
		var line string
		line, rest, _ = strings.Cut(rest, "\n")
		if line != "" && line[0] != ' ' && line[0] != '\t' {
			break
		}
		own += line + "\n"
	}
	var alone map[string]any
	if len(lines) > 1 || !found || yaml.Unmarshal([]byte(own), &alone) != nil {
		return false
	}
	return alone["publish"] == flag
}

// printable reports whether YAML allows r as it is on a line.
func printable(r rune) bool {
	return !unicode.IsControl(r) && r != '\ufeff' && r != '\ufffe' && r != '\uffff'
}

// Field is one frontmatter entry. Value is a string (written double-quoted), a
// Raw or bool (written as it is), a []string, a nested map ([]Field) or a list
// of maps ([][]Field). RenderFrontmatter panics on any other type.
type Field struct {
	Key   string
	Value any
}

// Raw is a scalar written without quotes, such as a date. It must already be
// valid YAML.
type Raw string

// RenderFrontmatter writes fields in order as a YAML block, including both
// "---" lines and the final newline, so the body can be appended directly.
// Empty strings, false, empty lists and empty maps are omitted.
func RenderFrontmatter(fields []Field) string {
	return "---\n" + renderMap(fields, "") + "---\n"
}

func renderMap(fields []Field, indent string) string {
	var b strings.Builder
	for _, f := range fields {
		var scalar, block string
		switch v := f.Value.(type) {
		case nil:
		case string:
			if v != "" {
				scalar = quote(v)
			}
		case Raw:
			scalar = string(v)
		case bool:
			if v {
				scalar = "true"
			}
		case []string:
			for _, s := range v {
				if s != "" {
					block += indent + "  - " + quote(s) + "\n"
				}
			}
		case []Field:
			block = renderMap(v, indent+"  ")
		case [][]Field:
			for _, item := range v {
				// The first line of an item carries the "- ".
				if m := renderMap(item, indent+"    "); m != "" {
					block += indent + "  - " + m[len(indent)+4:]
				}
			}
		default:
			panic(fmt.Sprintf("text: field %q has unsupported type %T", f.Key, v))
		}
		switch {
		case scalar != "":
			b.WriteString(indent + f.Key + ": " + scalar + "\n")
		case block != "":
			b.WriteString(indent + f.Key + ":\n" + block)
		}
	}
	return b.String()
}

// quote returns s as a one-line YAML double-quoted scalar. Only "\", `"` and the
// characters that YAML cannot hold on one line are escaped.
func quote(s string) string {
	var b strings.Builder
	b.WriteByte('"')
	for _, r := range s {
		switch {
		case r == '\\' || r == '"':
			b.WriteByte('\\')
			b.WriteRune(r)
		case r == '\n':
			b.WriteString(`\n`)
		case r == '\r':
			b.WriteString(`\r`)
		case r == '\t': // goccy, and so Hugo, can reject a raw tab
			b.WriteString(`\t`)
		case !printable(r) || r == '\u2028' || r == '\u2029':
			fmt.Fprintf(&b, `\u%04x`, r)
		default:
			b.WriteRune(r)
		}
	}
	b.WriteByte('"')
	return b.String()
}
