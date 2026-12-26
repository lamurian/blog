package cv

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"unicode/utf8"

	"github.com/lamurian/blog/internal/config"
	"github.com/lamurian/blog/internal/pipeline"
)

const fixtures = "../../testdata"

type fakeFetcher string

func (f fakeFetcher) Dir(context.Context, string, string, pipeline.RefKind) (string, string, error) {
	return string(f), "abc123", nil
}

// runSource runs the source on the checkout dir and returns cv.json.
func runSource(t *testing.T, dir, historyPath string) ([]byte, []string, error) {
	t.Helper()
	configPath := filepath.Join(fixtures, "sources/sync.toml")
	cfg, err := config.Load(configPath)
	if err != nil {
		t.Fatal(err)
	}
	cfg.CV.Path = historyPath
	out := t.TempDir()
	var warnings []string
	env := &pipeline.Env{
		Config: cfg,
		Fetch:  fakeFetcher(dir),
		Out:    pipeline.NewWriter(out),
		Warn:   func(_, msg string) { warnings = append(warnings, msg) },
		Info:   func(string, string) {},
	}
	source := Source{Title: func() (string, error) { return SiteTitle(configPath) }}
	if err := source.Run(context.Background(), env); err != nil {
		return nil, warnings, err
	}
	data, err := os.ReadFile(filepath.Join(out, output))
	if err != nil {
		t.Fatal(err)
	}
	return data, warnings, nil
}

func decode(t *testing.T, data []byte) document {
	t.Helper()
	var doc document
	if err := json.Unmarshal(data, &doc); err != nil {
		t.Fatal(err)
	}
	return doc
}

func checkWidth(t *testing.T, s string) {
	t.Helper()
	for l := range strings.SplitSeq(s, "\n") {
		if n := utf8.RuneCountInString(l); n > width {
			t.Errorf("line of %d characters: %q", n, l)
		}
		if strings.HasSuffix(l, " ") {
			t.Errorf("trailing space: %q", l)
		}
	}
}

func TestFixtures(t *testing.T) {
	got, warnings, err := runSource(t, filepath.Join(fixtures, "sources/cv"), "history")
	if err != nil {
		t.Fatal(err)
	}
	want, err := os.ReadFile(filepath.Join(fixtures, "site", output))
	if err != nil {
		t.Fatal(err)
	}
	if !bytes.Equal(got, want) {
		t.Errorf("cv.json differs:\n%s", got)
	}
	if len(warnings) != 0 {
		t.Errorf("warnings = %q", warnings)
	}
	doc := decode(t, got)
	checkWidth(t, doc.Text)
	if !strings.Contains(string(got), "**Lamuri A**") {
		t.Error("bold author is not marked")
	}
}

// history writes a checkout whose seven files hold a heading only, then files.
func history(t *testing.T, files map[string]string) string {
	t.Helper()
	dir := t.TempDir()
	if err := os.Mkdir(filepath.Join(dir, "history"), 0o755); err != nil {
		t.Fatal(err)
	}
	all := map[string]string{}
	for _, id := range sections {
		all[id] = "## " + id + "\n"
	}
	for id, content := range files {
		all[id] = content
	}
	for id, content := range all {
		if content == "-" { // leave the file out
			continue
		}
		if err := os.WriteFile(filepath.Join(dir, "history", id+".md"), []byte(content), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	return dir
}

func TestErrors(t *testing.T) {
	const head = "## H\n\n### T\n"
	for name, c := range map[string]struct{ id, content, want string }{
		"no heading":      {"research", "\n\n", "no ## heading"},
		"text first":      {"research", "intro\n## H\n", "line 1: text before the ## heading"},
		"two headings":    {"research", "## H\n## I\n", "line 2: second"},
		"level 1":         {"research", "## H\n# I\n", "line 2: unexpected heading"},
		"level 4":         {"research", "## H\n#### I\n", "line 2: unexpected heading"},
		"loose text":      {"research", "## H\ntext\n", "line 2: text before the first"},
		"early bullet":    {"research", "## H\n\n- b\n", "line 3: bullet before any entry"},
		"too many lines":  {"research", head + "a\nb\nc\nd\n", "line 7: entry has more lines"},
		"too few lines":   {"research", head + "a\n", "line 3: entry has too few lines"},
		"works, two":      {"publication", head + "a\nb\n", "line 3: entry has too few lines"},
		"works, four":     {"presentation", head + "a\nb\nc\nd\n", "line 7: entry has more lines"},
		"after bullets":   {"research", head + "a\nb\n- c\nd\n", "line 7: text after the bullets"},
		"wrapped field":   {"research", head + "a\n  b\nc\n", "line 5: indented line"},
		"star bullet":     {"research", head + "a\nb\n* c\n", "line 6: a bullet is"},
		"empty bullet":    {"research", head + "a\nb\n- \n", "line 6: a bullet is"},
		"stray backtick":  {"research", head + "a `b\n2020\n", "line 4: unpaired"},
		"not UTF-8":       {"research", "## \xff\n", "not UTF-8"},
		"missing":         {"teaching", "-", "teaching.md"},
		"unknown section": {"awards", "## Awards\n", "awards.md is not a known section"},
	} {
		t.Run(name, func(t *testing.T) {
			_, _, err := runSource(t, history(t, map[string]string{c.id: c.content}), "history")
			var fileErr *pipeline.FileError
			if !errors.As(err, &fileErr) {
				t.Fatalf("err = %v, want a FileError", err)
			}
			if fileErr.Repo != "https://github.com/example/fixture-cv" || !strings.Contains(err.Error(), c.want) {
				t.Errorf("err = %v, want %q", err, c.want)
			}
			if c.id != "awards" && fileErr.File != "history/"+c.id+".md" {
				t.Errorf("file = %q", fileErr.File)
			}
			if name == "missing" && !errors.Is(err, fs.ErrNotExist) {
				t.Errorf("err = %v", err)
			}
		})
	}
}

func TestPath(t *testing.T) {
	dir := history(t, nil)
	for _, p := range []string{"/etc", "..", "../history", "history/../history", ""} {
		if _, _, err := runSource(t, dir, p); err == nil || !strings.Contains(err.Error(), "path must be relative") {
			t.Errorf("path %q: err = %v", p, err)
		}
	}
	// A symlink out of the checkout is not followed.
	file := filepath.Join(dir, "history", "research.md")
	outside := filepath.Join(t.TempDir(), "x.md")
	if err := os.WriteFile(outside, []byte("## H\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	if err := os.Remove(file); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(outside, file); err != nil {
		t.Fatal(err)
	}
	if _, _, err := runSource(t, dir, "history"); err == nil {
		t.Error("followed a symlink out of the checkout")
	}
}

func TestPrivateData(t *testing.T) {
	// Built from parts, so that this file holds nothing that looks like one.
	email := "someone" + "@" + "example.org"
	split := "other**" + "@" + "**example.org"
	dir := history(t, map[string]string{"employment": "## Work " + email + "\n### " + email + "\n" +
		"Org\nCity\n2020\n- write to " + split + "\n"})
	data, warnings, err := runSource(t, dir, "history")
	if err != nil {
		t.Fatal(err)
	}
	for _, secret := range []string{"someone", "other", "example.org"} {
		if strings.Contains(string(data), secret) {
			t.Errorf("%q reached cv.json:\n%s", secret, data)
		}
	}
	if len(warnings) != 1 || !strings.Contains(warnings[0], "employment.md") {
		t.Errorf("warnings = %q", warnings)
	}
}

func TestOrdinaryText(t *testing.T) {
	for _, s := range []string{
		"LGBTQ+ (2019–2021)", "C++ (2019–2021)", "01/02/19 - 03/04/21", "01 / 2019 - 03 / 2021",
		"AUC 0.812 (0.790-0.834)", "ISBN (0306406152)", "+62 812 3456 7890",
	} {
		if got, changed := scrub(s); got != s || changed {
			t.Errorf("scrub(%q) = %q, %v", s, got, changed)
		}
	}
}

// An indented line that is a heading is an error; other text that starts with
// "#" continues the bullet.
func TestIndentedHash(t *testing.T) {
	const head = "## H\n\n### T\na\n2020\n- ranked\n"
	for _, l := range []string{"  ### Title", "  # Title", "\t## Title", "  ###### Title", "  ###", "  #\tTitle"} {
		_, _, err := runSource(t, history(t, map[string]string{"research": head + l + "\n"}), "history")
		var fileErr *pipeline.FileError
		if !errors.As(err, &fileErr) || fileErr.File != "history/research.md" ||
			!strings.Contains(err.Error(), "line 7: indented heading") {
			t.Errorf("%q: err = %v", l, err)
		}
	}
	for _, l := range []string{"#1 of 50 students", "#hashtag", "####### seven"} {
		data, _, err := runSource(t, history(t, map[string]string{"research": head + "  " + l + "\n"}), "history")
		if err != nil {
			t.Errorf("%q: %v", l, err)
			continue
		}
		if got := decode(t, data).Sections[3].Entries[0].Bullets; len(got) != 1 || got[0] != "ranked "+l {
			t.Errorf("%q: bullets = %q", l, got)
		}
	}
}

func TestPlain(t *testing.T) {
	for in, want := range map[string]string{
		"**Lamuri A**, *b* 5^th^ `c`": "Lamuri A, b 5th c",
		"`a*b*` and `x^2^`":           "a*b* and x^2^",
		"2 * 3 ^ 4":                   "2 * 3 ^ 4",
		"a\x1ab":                      "a\x1ab",
		"***both***":                  "both",
	} {
		if got := plain(in); got != want {
			t.Errorf("plain(%q) = %q, want %q", in, got, want)
		}
	}
	if got := clean("a\tb\x1a0\x1a\u0085c"); got != "a b0c" {
		t.Errorf("clean = %q", got)
	}
}

func TestWrap(t *testing.T) {
	x := func(n int) string { return strings.Repeat("x", n) }
	accent := strings.Repeat("e\u0301", 39) // 78 runes, 117 bytes
	wide := strings.Repeat("漢", 100)
	for name, c := range map[string]struct{ first, next, in, want string }{
		"empty":     {"  ", "  ", "", ""},
		"exactly":   {"", "  ", x(39) + " " + x(40), x(39) + " " + x(40) + "\n"},
		"one over":  {"", "  ", x(40) + " " + x(40), x(40) + "\n  " + x(40) + "\n"},
		"combining": {"  ", "  ", accent, "  " + accent + "\n"},
		"wide":      {"  ", "  ", wide, "  " + wide[:78*3] + "\n  " + wide[78*3:] + "\n"},
		"long word": {"  - ", "    ", x(100), "  - " + x(76) + "\n    " + x(24) + "\n"},
		"after one": {"  ", "  ", "a " + x(90), "  a\n  " + x(78) + "\n  " + x(12) + "\n"},
		"spaces":    {"  ", "  ", x(78) + "    y", "  " + x(78) + "\n  y\n"},
	} {
		var b strings.Builder
		wrap(&b, c.first, c.next, c.in)
		if b.String() != c.want {
			t.Errorf("%s: got %q, want %q", name, b.String(), c.want)
		}
		checkWidth(t, b.String())
	}
}

func TestConfigPath(t *testing.T) {
	for _, c := range []struct {
		args []string
		want string
	}{
		{nil, "hugo.toml"},
		{[]string{"-root", "r", "-config", "a.toml"}, "a.toml"},
		{[]string{"--config=b.toml", "-cache=c"}, "b.toml"},
		{[]string{"-root", "-config", "x"}, "hugo.toml"},
		{[]string{"-config"}, "hugo.toml"},
	} {
		if got := ConfigPath(c.args); got != c.want {
			t.Errorf("ConfigPath(%q) = %q, want %q", c.args, got, c.want)
		}
	}
}

func TestSiteTitle(t *testing.T) {
	name := filepath.Join(t.TempDir(), "hugo.toml")
	if _, err := SiteTitle(name); err == nil {
		t.Error("no error for a missing file")
	}
	if err := os.WriteFile(name, []byte("baseURL = \"/\"\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	if _, err := SiteTitle(name); err == nil {
		t.Error("no error for a missing title")
	}
}

// TestRealHistory runs on a local checkout of the real CV repository, named by
// CADDIE_DIR.
func TestRealHistory(t *testing.T) {
	dir := os.Getenv("CADDIE_DIR")
	if dir == "" {
		t.Skip("CADDIE_DIR is not set")
	}
	data, warnings, err := runSource(t, dir, "history")
	if err != nil {
		t.Fatal(err)
	}
	doc := decode(t, data)
	checkWidth(t, doc.Text)
	total := 0
	for _, s := range doc.Sections {
		src, err := os.ReadFile(filepath.Join(dir, "history", s.ID+".md"))
		if err != nil {
			t.Fatal(err)
		}
		headings := strings.Count("\n"+string(src), "\n### ")
		if len(s.Entries) != headings {
			t.Errorf("%s: %d entries, %d headings", s.ID, len(s.Entries), headings)
		}
		total += headings
		t.Logf("%s: %d entries, %d ### headings", s.ID, len(s.Entries), headings)
	}
	longest := 0
	for l := range strings.SplitSeq(doc.Text, "\n") {
		longest = max(longest, utf8.RuneCountInString(l))
	}
	t.Logf("total %d, longest line %d, bold author marked %v, warnings %q",
		total, longest, strings.Contains(string(data), "**Lamuri A**"), warnings)
}

func TestCollapseRange(t *testing.T) {
	for in, want := range map[string]string{
		"2011 - 2011":           "2011",
		"2011-2011":             "2011",
		"2011 – 2011":           "2011",
		"2011–2011":             "2011",
		"2011  -2011":           "2011",
		"May 2011 - May 2011":   "May 2011",
		"May 2011 –  May  2011": "May 2011",
		"2011-05 - 2011-05":     "2011-05",
		"2011 - 2016":           "2011 - 2016",
		"Jan 2021 - Feb 2021":   "Jan 2021 - Feb 2021",
		"2011 - May 2011":       "2011 - May 2011",
		"2023 - Present":        "2023 - Present",
		"2024":                  "2024",
		"2011-05":               "2011-05",
		"":                      "",
		"-":                     "-",
	} {
		if got := collapseRange(in); got != want {
			t.Errorf("collapseRange(%q) = %q, want %q", in, got, want)
		}
	}
}

// The date is collapsed in the entry, so the CV page and the text agree. No
// other field is changed.
func TestSameYear(t *testing.T) {
	dir := history(t, map[string]string{
		"education":   "## E\n\n### 2011 - 2011\nOrg\n2011 - 2011\n- 2011 - 2011\n",
		"publication": "## P\n\n### T\nVenue\nAuthors\n2012 – 2012\n",
	})
	data, _, err := runSource(t, dir, "history")
	if err != nil {
		t.Fatal(err)
	}
	doc := decode(t, data)
	for _, s := range doc.Sections {
		for _, e := range s.Entries {
			switch {
			case s.ID == "education" && (e.Date != "2011" || e.Title != "2011 - 2011" || e.Bullets[0] != "2011 - 2011"):
				t.Errorf("education entry = %+v", e)
			case s.ID == "publication" && e.Date != "2012":
				t.Errorf("publication date = %q", e.Date)
			}
		}
	}
	if !strings.Contains(doc.Text, "\n  Org\n  2011\n") || !strings.Contains(doc.Text, "\n  Authors\n  Venue\n  2012\n") {
		t.Errorf("text:\n%s", doc.Text)
	}
}
