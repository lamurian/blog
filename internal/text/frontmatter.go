package text

import (
	"errors"
	"fmt"
	"strings"
	"unicode"

	"github.com/goccy/go-yaml"
)

// SplitFrontmatter splits a Markdown file into its YAML frontmatter and body.
// A leading BOM is dropped and CRLF becomes LF, in the body too. A file that
// does not start with a "---" line has an empty map and is all body. Dates stay
// strings, exactly as written.
//
// It fails when the block is never closed, is not valid YAML or is not a
// mapping. The errors never quote the file, so they are safe to print for a
// note that may be unpublished.
func SplitFrontmatter(src []byte) (front map[string]any, body string, err error) {
	s := strings.TrimPrefix(string(src), "\ufeff")
	s = strings.ReplaceAll(s, "\r\n", "\n")
	first, rest, _ := strings.Cut(s, "\n")
	if !isDelimiter(first) {
		return map[string]any{}, s, nil
	}
	var block strings.Builder
	for rest != "" {
		var line string
		line, rest, _ = strings.Cut(rest, "\n")
		if !isDelimiter(line) {
			block.WriteString(line + "\n")
			continue
		}
		var v any
		if err := yaml.Unmarshal([]byte(block.String()), &v); err != nil {
			return nil, "", errors.New("frontmatter is not valid YAML")
		}
		switch m := v.(type) {
		case nil:
			return map[string]any{}, rest, nil
		case map[string]any:
			return m, rest, nil
		}
		return nil, "", errors.New("frontmatter is not a mapping")
	}
	return nil, "", errors.New("frontmatter is never closed")
}

func isDelimiter(line string) bool { return strings.TrimRight(line, " \t") == "---" }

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
		case r != '\t' && (unicode.IsControl(r) || r == '\u2028' || r == '\u2029' ||
			r == '\ufeff' || r == '\ufffe' || r == '\uffff'):
			fmt.Fprintf(&b, `\u%04x`, r)
		default:
			b.WriteRune(r)
		}
	}
	b.WriteByte('"')
	return b.String()
}
