package text

import (
	"fmt"
	"os"
	"path/filepath"
	"reflect"
	"regexp"
	"strings"
	"testing"

	"github.com/goccy/go-yaml"
)

func TestSlug(t *testing.T) {
	for in, want := range map[string]string{
		"Citizen Science":        "citizen-science",
		"llama.cpp":              "llama-cpp",
		"R":                      "r",
		"Café Ångström, naïve":   "cafe-angstrom-naive",
		"ÉCOLE Čeština Żółw":     "ecole-cestina-zo-w", // ł is a letter, not an accent
		"Cafe\u0301":             "cafe",
		"Việt Nam":               "viet-nam",
		"  --A__b  (2)!- ":       "a-b-2",
		"Fixture_Private Ledger": "fixture-private-ledger",
		"C++":                    "c",
		"日本":                     "",
		"":                       "",
	} {
		if got := Slug(in); got != want {
			t.Errorf("Slug(%q) = %q, want %q", in, got, want)
		}
	}
}

func TestSplitFrontmatter(t *testing.T) {
	tests := []struct {
		name, in string
		front    map[string]any
		body     string
		err      bool
	}{
		{name: "basic", in: "---\ntitle: R\n---\n## Body\n", front: map[string]any{"title": "R"}, body: "## Body\n"},
		{name: "CRLF and BOM", in: "\ufeff---\r\ntitle: R\r\n---\r\na\r\nb\r\n", front: map[string]any{"title": "R"}, body: "a\nb\n"},
		{name: "dates as written", in: "---\na: 2026-12-03\nb: 2026-09-05T08:15:30.999Z\nc: 2026-06-03T06:54:46+07:00\nd: 2026-06-02 23:54\n---\n",
			front: map[string]any{"a": "2026-12-03", "b": "2026-09-05T08:15:30.999Z", "c": "2026-06-03T06:54:46+07:00", "d": "2026-06-02 23:54"}},
		{name: "publish values", in: "---\na: false\nb: no\n---", front: map[string]any{"a": false, "b": "no"}},
		{name: "no block", in: "# Title\n\n---\n", front: map[string]any{}, body: "# Title\n\n---\n"},
		{name: "empty file", in: "", front: map[string]any{}},
		{name: "empty block", in: "---\n---\nx", front: map[string]any{}, body: "x"},
		{name: "invalid YAML", in: "---\ntitle: \"secret\n---\n", err: true},
		{name: "duplicate key", in: "---\nsecret: 1\nsecret: 2\n---\n", err: true},
		{name: "not a mapping", in: "---\n- secret\n---\n", err: true},
		{name: "never closed", in: "---\ntitle: secret\n", err: true},
	}
	for _, tt := range tests {
		front, body, err := SplitFrontmatter([]byte(tt.in))
		if tt.err {
			if err == nil || strings.Contains(err.Error(), "secret") {
				t.Errorf("%s: err = %v, want one that does not quote the file", tt.name, err)
			}
			continue
		}
		if err != nil || body != tt.body || !reflect.DeepEqual(front, tt.front) {
			t.Errorf("%s: got %#v, %q, %v", tt.name, front, body, err)
		}
	}
}

// fields converts decoded fixture YAML back to the writer's input.
func fields(m yaml.MapSlice) []Field {
	var out []Field
	for _, item := range m {
		f := Field{Key: item.Key.(string), Value: item.Value}
		switch v := item.Value.(type) {
		case string:
			if f.Key == "date" {
				f.Value = Raw(v)
			}
		case yaml.MapSlice:
			f.Value = fields(v)
		case []any:
			var strs []string
			var maps [][]Field
			for _, e := range v {
				if s, ok := e.(string); ok {
					strs = append(strs, s)
				} else {
					maps = append(maps, fields(e.(yaml.MapSlice)))
				}
			}
			if maps != nil {
				f.Value = maps
			} else {
				f.Value = strs
			}
		}
		out = append(out, f)
	}
	return out
}

func TestRenderFrontmatterFixtures(t *testing.T) {
	root := "../../testdata/site/content"
	files := 0
	err := filepath.WalkDir(root, func(path string, d os.DirEntry, err error) error {
		if err != nil || d.IsDir() {
			return err
		}
		data, err := os.ReadFile(path)
		if err != nil {
			return err
		}
		block, _, _ := strings.Cut(strings.TrimPrefix(string(data), "---\n"), "\n---\n")
		var m yaml.MapSlice
		if err := yaml.UnmarshalWithOptions([]byte(block), &m, yaml.UseOrderedMap()); err != nil {
			return err
		}
		want := "---\n" + block + "\n---\n"
		if got := RenderFrontmatter(fields(m)); got != want {
			t.Errorf("%s:\n%s\nwant:\n%s", path, got, want)
		}
		files++
		return nil
	})
	if err != nil || files == 0 {
		t.Fatalf("read %d fixtures: %v", files, err)
	}
}

func TestRenderFrontmatter(t *testing.T) {
	got := RenderFrontmatter([]Field{
		{"title", `a "b" \c: # é <&>`},
		{"empty", ""}, {"date", Raw("")}, {"math", false}, {"nil", nil},
		{"tags", []string{}}, {"blank", []string{""}},
		{"params", []Field{{"editor", ""}}},
		{"refs", [][]Field{{{"url", ""}}}},
		{"authors", [][]Field{{{"name", ""}, {"roles", []string{"x"}}}}},
		{"math", true},
	})
	want := "---\n" + `title: "a \"b\" \\c: # é <&>"` + "\nauthors:\n  - roles:\n      - \"x\"\nmath: true\n---\n"
	if got != want {
		t.Errorf("got:\n%s\nwant:\n%s", got, want)
	}
}

func TestRenderFrontmatterRoundTrip(t *testing.T) {
	for _, s := range []string{"a\nb\r\nc", "tab\there", "\x00\x07\x7f\u0085\u009f", "\u2028\u2029\ufeff\uffff", " lead and trail ", "- {[*&!|>'%@`", "😀"} {
		out := RenderFrontmatter([]Field{{"k", s}})
		if strings.Count(out, "\n") != 3 {
			t.Errorf("%q is not on one line: %q", s, out)
		}
		front, _, err := SplitFrontmatter([]byte(out))
		if err != nil || front["k"] != s {
			t.Errorf("%q read back as %q, %v", s, front["k"], err)
		}
	}
}

func TestRenderFrontmatterSeveralFields(t *testing.T) {
	for _, s := range []string{"a\ttab", "\t", "a\t", "a\nb", `back\t "q"`, "x: y # z", `":`, `a\": b`, `\`} {
		out := RenderFrontmatter([]Field{
			{"title", s},
			{"date", Raw("2026-01-01")},
			{"tags", []string{s, "t"}},
			{"params", []Field{{"refs", [][]Field{{{"a", s}, {"b", s}}, {{"a", s}}}}, {"z", s}}},
			{"last", s},
		})
		if strings.Contains(out, "\t") {
			t.Errorf("%q: raw tab in %q", s, out)
		}
		want := map[string]any{
			"title": s, "date": "2026-01-01", "tags": []any{s, "t"},
			"params": map[string]any{"refs": []any{map[string]any{"a": s, "b": s}, map[string]any{"a": s}}, "z": s},
			"last":   s,
		}
		front, _, err := SplitFrontmatter([]byte(out))
		if err != nil || !reflect.DeepEqual(front, want) {
			t.Errorf("%q read back as %#v, %v", s, front, err)
		}
	}
}

func TestRedact(t *testing.T) {
	// The pattern of the integration check.
	leak := regexp.MustCompile(`[A-Za-z0-9._%+-]+§[A-Za-z0-9-]+\.[A-Za-z]{2,}`)
	const x = Removed
	// "§" stands for "@", so that this file holds no address.
	sign := func(s string) string { return strings.ReplaceAll(s, "§", "@") }
	for in, want := range map[string]string{
		"user§example.org":                                   x,
		"Write to a.b+c§sub.example.co.uk.":                  "Write to " + x + ".",
		"<user§example.org>, (x§y.io)":                       "<" + x + ">, (" + x + ")",
		"[mail](mailto:user§example.org?s=1)":                "[mail](mailto:" + x + "?s=1)",
		`config user.email "user§example.org"`:               `config user.email "` + x + `"`,
		"o'brien§example.org 'q§example.org'":                x + " '" + x + "'",
		`first\_last§example.org`:                            x,
		"josé§exämple.org":                                   x,
		"a§b.co1 a§b.com.1":                                  x + " " + x + ".1",
		"a§b.com,c§d.org":                                    x + "," + x,
		"a§x.ab§c.de":                                        x + "§c.de",
		"pkg§1.2.3.ab§c.de":                                  "pkg§" + x,
		"git§github.com:owner/repo.git":                      x + ":owner/repo.git", // SSH remote
		"ssh://git§gitlab.com/o/r":                           "ssh://" + x + "/o/r",
		"[§key] [§a; §b, p. 2] §doe2020.":                    "[§key] [§a; §b, p. 2] §doe2020.",
		"§scope/pkg §scope/package§1.2.3":                    "§scope/pkg §scope/package§1.2.3",
		"pkg§1.2.3 pkg§v2.0.1 pkg§1.0.0-rc.one":              "pkg§1.2.3 pkg§v2.0.1 pkg§1.0.0-rc.one",
		"user§192.168.x.x user§host module§fixed. a § b.com": "user§192.168.x.x user§host module§fixed. a § b.com",
		// Escaped forms that a page shows as an address.
		`user\§example.com`:                 x,
		`user§example\.com`:                 x,
		`user\§example\.co\.uk`:             x,
		`user\\§example.com`:                x,
		"user&#64;example.com":              x,
		"user&#064;example.com":             x,
		"user&#x40;example.com":             x,
		"user&#X040;example.com":            x,
		"user&commat;example.com":           x,
		"user§example&#46;com":              x,
		"user§example&#x2E;com":             x,
		"user&commat;example&period;com":    x,
		"first&#46;last&#64;ex\\-ample.com": x,
		`<a href="mailto:u&#64;x&#46;org">`: `<a href="mailto:` + x + `">`,
		"pkg&#64;1.2.3 [\\§key] A &amp; B":  "pkg&#64;1.2.3 [\\§key] A &amp; B",
	} {
		in, want = sign(in), sign(want)
		got := Redact(in)
		if got != want {
			t.Errorf("Redact(%q) = %q, want %q", in, got, want)
		}
		if m := leak.FindString(got); m != "" {
			t.Errorf("Redact(%q) leaves %q", in, m)
		}
	}
}

func TestEscapeShortcodes(t *testing.T) {
	const z = "\u200b"
	for in, want := range map[string]string{
		"{{< x >}}":                  "{{</* x */>}}",
		"{{% x %}}":                  "{{%/* x */%}}",
		"a {{< x >}} b {{< /x >}} c": "a {{</* x */>}} b {{</* /x */>}} c",
		"{{<\n  x\n>}}":              "{{</*\n  x\n*/>}}",
		"{{</* x */>}}":              "{{</*/* x */*/>}}", // shown as written
		"{{ .Title }} {x} >}}":       "{{ .Title }} {x} >}}",
		"a {{< b":                    "a {" + z + "{< b",
		"a {{% b >}}":                "a {" + z + "{% b >}}",
		"{{< {{% y %}}":              "{" + z + "{< {{%/* y */%}}",
	} {
		if got := EscapeShortcodes(in); got != want {
			t.Errorf("EscapeShortcodes(%q) = %q, want %q", in, got, want)
		}
	}
}

// publishVariants makes a file of a frontmatter block, also with CRLF and a BOM,
// neither of which may change the outcome.
func publishVariants(block string) map[string]string {
	doc := "---\n" + block + "\n---\nbody\n"
	crlf := strings.ReplaceAll(doc, "\n", "\r\n")
	return map[string]string{"LF": doc, "CRLF": crlf, "BOM": "\ufeff" + doc, "BOM and CRLF": "\ufeff" + crlf}
}

func TestPublishRefused(t *testing.T) {
	blocks := []string{
		// Indented lines folded into the value.
		"tags:\npublish: false\n  - a\n  - b",
		"tags:\n  - x\npublish: false\n  - a\n  - b",
		"publish: false\n  some text",
		"publish: false\n\tsome text",
		"title: x\npublish: false\n\n  some text",
		"publish: false\n# c\n  some text",
		"publish: \"false\"\n  some text",
		"publish: false\n  some text\ntitle: x",
		"\"publish\": false\n  - a",
		"Publish : false\n  - a",
		"{title: x, publish: false\n  some text}",
		// A dropped key in an indented block.
		"  a: 1\n  - \n  publish: false",
		"  tags:\n  - \n  publish: false\n  title: x",
		"  - \n  publish: false",
		"  a:\n  - \n  publish: false # draft",
		"  a:\n  - \n  \"publish\": false",
		"  a:\n  - \n  'Publish' : false",
		"  a:\n  - \n  publish:\tfalse",
		// The same, with keys that are spelled otherwise.
		"  a:\n  - \n  &k publish: false", "  a:\n  - \n  ? publish\n  : false",
		"  a:\n  - \n  {publish: false}", "a:\n- # c\n\"pub\\x6cish\": false",
		"a:\n-\n&k \"publish\": false",
		"d: |\n\n&k publish: false", "d: >-\n\n!!str \"publish\": false",
		"a: x,\nd: >-\n\n&k publish: false", "d: |\n\n{publish: false}",
		"d: |\n \n{ 'Publish' : false }",
		"{\n?\n\"pub\\x6cish\": false\n}", "tags:\n    &a\n  # c\n? publish\n: false",
		"d: >-\n\n\"pub\\x6cish\": false", "a:\n &a\n\"pub\\x6cish\": false",
		// Unicode line breaks.
		"# c\u2028publish: false",
		"# c\u2029publish: false",
		"# c\u0085publish: false",
		"title: x # c\u2028publish: false\ntags: []",
		"title: \"a\u2028b\"",
		// No clear answer.
		"publish: draft", "publish:", "publish: ~", "publish: null", "publish: \"\"",
		"publish: 0", "publish: 1.5", "publish: []", "publish: [false]", "publish: {a: false}",
		"publish: 2026-01-02", "publish: false false", "publish: |\n  false\n  x",
		"Publish: nope", "\"PUBLISH \": later", "{publish: maybe}", "\u00a0publish: later",
		// Two keys for one flag.
		"publish: true\nPublish: false", "publish: false\n\"publish \": false",
		"{publish: true, PUBLISH: false}", "publish: false\n\u00a0publish: true",
		"!x y\npublish: false\npublish: true",
		// A line that is not read as a field.
		"a: \"x\npublish: false\"", "a: 'x\npublish: false\ny'", "a: [x,\npublish: false]",
		// Folded into the value of a nested field.
		"tags:\n publish: false\n  - a\n  - b", "  tags:\n   \"publish\": false\n    - a",
		"tags:\n publish: false\n  some text", "x:\n  publish: false\n   ?",
		"params: {\n  publish: false\n  x}",
		// Looks like text in a string, but the parser reads it otherwise.
		"  !x y\n  \"\n     PUBLISH : no",
		"    {\nparams:\nd: |\n    publish: false}",
		"a: {\na: 1\n  d: |\n     publish: false}", "{\na: 1\n   a: '\n     publish: false}",
		"a: {\na: 1\n  k: \"a\\\n \tpublish : false,\n}",
		"a: 1\n  publish: false", "- a\n publish: false", "tags:\n- a\n  publish: false",
	}
	for _, b := range blocks {
		for name, doc := range publishVariants(b) {
			front, _, err := SplitFrontmatter([]byte(doc))
			if err == nil {
				t.Errorf("%s %q: got %#v, want an error", name, b, front)
			}
		}
	}
	if _, _, err := SplitFrontmatter([]byte("---\u2028publish: false\u2028---\n")); err == nil {
		t.Error("a Unicode line break on the first line is accepted")
	}
}

func TestPublishRead(t *testing.T) {
	no := []string{
		"publish: false", "publish: False", "publish: FALSE", "publish: \"false\"", "publish: ' No '",
		"publish: no", "publish: off", "publish: OFF", "publish:\tfalse", "publish : false",
		"publish: false # draft", "publish: \"off\" # draft", "publish: !!bool false",
		"Publish: false", "PUBLISH: no", "\"publish\": false", "'publish': false", "\" publish \": false",
		"\u00a0publish: false", "publish:\n  false", "publish: >-\n  false", "publish: |\n  no",
		"{publish: false}", "{title: x, publish: false, tags: [a]}", "{\n  title: x,\n  publish: false\n}",
		"{\npublish: false,\ntitle: x}", "  publish: false", "? publish\n: false",
		"publish: false\ntitle: x\ntags:\n  - a", "title: x\npublish: false\ntags:\n- a",
		"title: x\ntags:\n  - a\npublish: false", "  title: x\n  publish: false\n  tags:\n  - a",
		"publish: false\n\n# c\n\ntitle: x", "title: \"a\n  b\"\npublish: false",
		"d: |\n  text\npublish: false", "publish: false\nparams:\n  publish: yes please",
	}
	yes := []string{"publish: true", "publish: yes", "publish: On", "publish: true # c"}
	for want, blocks := range map[bool][]string{false: no, true: yes} {
		for _, b := range blocks {
			for name, doc := range publishVariants(b) {
				front, body, err := SplitFrontmatter([]byte(doc))
				var got []any
				for k, v := range front {
					if isPublish(k) {
						got = append(got, v)
					}
				}
				if err != nil || body != "body\n" || len(got) != 1 {
					t.Errorf("%s %q: got %#v, %v", name, b, front, err)
					continue
				}
				s := strings.ToLower(strings.TrimSpace(fmt.Sprint(got[0])))
				if says := s == "true" || s == "yes" || s == "on"; says != want {
					t.Errorf("%s %q: flag %#v", name, b, got[0])
				}
			}
		}
	}
}

// Ordinary frontmatter that has no flag of its own.
func TestPublishElsewhere(t *testing.T) {
	for _, b := range []string{
		"params:\n  publish: maybe",
		"params: # c\n  title: x\n  publish: false",
		"params: &p\n  publish: false",
		"a:\n  b:\n    publish: 3\n  c: 1",
		"authors:\n  - name: x\n    publish: draft",
		"authors:\n- name: x\n  publish: draft",
		"authors:\n  - publish: draft\n    name: x",
		"authors:\n  -\n    publish: draft",
		"params: {\n  publish: false}",
		"description: how publish works\n# publish: false",
		"description: \"set publish: false to hide\"",
		"description: \"set\n  publish: false\n  to hide\"",
		"description: 'it''s\n  publish: false'",
		"description: |\n  publish: false\n\n  publish: true\ntitle: x",
		"description: >- # c\n  publish: false",
		"d:\n  - |\n    publish: false\n  - x",
		"  d: |\n    publish: false",
		"# publish: false\ntitle: x",
		"title: x\n  # publish: false",
		"publisher: x\npublished: false\npublish_date: 2026-01-02",
		"publish-note: x",
		"tags:\n  -\ntitle: x\nparams:\n  publish: x",
		"tags:\n-\ntitle: x",
		"params:\n  publish: false,",
		"params: {publish: false, x: 1}\nb: 1",
		"params: {\n  publish: false,\n  x: 1}",
		"params:\n  publish:\n    to: web\n  x: 1",
		"params:\n  publish:\n  - web",
		"params:\n  publish: |\n    text",
		"params:\n  publish: \"a b\" # c",
		"d: \"first\n  publish: false\"",
		"d: |\n  \"publish\": false",
		"tags: [a,\n  b]\nd: |\n  publish: false",
	} {
		for name, doc := range publishVariants(b) {
			front, _, err := SplitFrontmatter([]byte(doc))
			if err != nil {
				t.Errorf("%s %q: %v", name, b, err)
				continue
			}
			for k := range front {
				if isPublish(k) {
					t.Errorf("%s %q: got %#v", name, b, front)
				}
			}
		}
	}
}
