package studies

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strings"
	"testing"

	"github.com/lamurian/blog/internal/config"
	"github.com/lamurian/blog/internal/fetch"
	"github.com/lamurian/blog/internal/pipeline"
)

const (
	repo     = "https://github.com/example/fixture-study"
	released = "released-paper-v1.0.0"
	pubTag   = "published-paper-v2.1.0"
	rp       = "manuscripts/released-paper/"
)

// fakeFetcher maps "repo ref" to a directory.
type fakeFetcher map[string]string

func (f fakeFetcher) Dir(_ context.Context, repo, ref string, kind pipeline.RefKind) (string, string, error) {
	dir, ok := f[repo+" "+ref]
	if !ok || (ref == "HEAD") != (kind == pipeline.RefBranchOK) {
		return "", "", fmt.Errorf("unexpected fetch of %s at %s", repo, ref)
	}
	return dir, "abc", nil
}

// fixture is a writable copy of the fixture repository at its three refs.
type fixture struct {
	t     *testing.T
	fetch fakeFetcher
	cfg   *config.Config
	root  string
	warns []string
}

func newFixture(t *testing.T) *fixture {
	t.Helper()
	cfg, err := config.Load("../../testdata/sources/sync.toml")
	if err != nil {
		t.Fatal(err)
	}
	f := &fixture{t: t, cfg: cfg, root: t.TempDir(), fetch: fakeFetcher{}}
	for ref, name := range map[string]string{released: "study", pubTag: "study-published", "HEAD": "study-main"} {
		dir := t.TempDir()
		if err := os.CopyFS(dir, os.DirFS("../../testdata/sources/"+name)); err != nil {
			t.Fatal(err)
		}
		f.fetch[repo+" "+ref] = dir
	}
	return f
}

// write replaces a file of the repository at ref.
func (f *fixture) write(ref, name, content string) {
	f.t.Helper()
	p := filepath.Join(f.fetch[repo+" "+ref], name)
	if err := os.WriteFile(p, []byte(content), 0o644); err != nil {
		f.t.Fatal(err)
	}
}

func (f *fixture) remove(ref, name string) {
	f.t.Helper()
	if err := os.Remove(filepath.Join(f.fetch[repo+" "+ref], name)); err != nil {
		f.t.Fatal(err)
	}
}

func (f *fixture) run() error {
	return Source{}.Run(context.Background(), &pipeline.Env{
		Config: f.cfg,
		Fetch:  f.fetch,
		Out:    pipeline.NewWriter(f.root),
		Warn:   func(_, msg string) { f.warns = append(f.warns, msg) },
		Info:   func(string, string) {},
	})
}

func (f *fixture) read(name string) string {
	f.t.Helper()
	data, err := os.ReadFile(filepath.Join(f.root, name))
	if err != nil {
		f.t.Fatal(err)
	}
	return string(data)
}

func files(t *testing.T, root string) map[string][]byte {
	t.Helper()
	out := map[string][]byte{}
	for _, sub := range []string{"content/research", "data/generated/studies.json"} {
		err := fs.WalkDir(os.DirFS(root), sub, func(p string, d fs.DirEntry, err error) error {
			if err != nil || d.IsDir() {
				return err
			}
			out[p], err = os.ReadFile(filepath.Join(root, p))
			return err
		})
		if err != nil {
			t.Fatal(err)
		}
	}
	return out
}

func TestFixtureOutput(t *testing.T) {
	f := newFixture(t)
	if err := f.run(); err != nil {
		t.Fatal(err)
	}
	got, want := files(t, f.root), files(t, "../../testdata/site")
	for name, data := range want {
		if !bytes.Equal(got[name], data) {
			t.Errorf("%s:\ngot:\n%s\nwant:\n%s", name, got[name], data)
		}
	}
	for name, data := range got {
		if want[name] == nil {
			t.Errorf("unexpected file %s", name)
		}
		for _, banned := range []string{"@", "Target Journal", "corresponding", "email"} {
			if bytes.Contains(data, []byte(banned)) {
				t.Errorf("%s holds %q", name, banned)
			}
		}
	}
	if len(f.warns) != 0 {
		t.Errorf("warnings: %q", f.warns)
	}
}

func TestStatus(t *testing.T) {
	front := "title: T\ndate: 2026-01-01\ncitation:\n"
	for citation, want := range map[string]string{
		"  doi: 10.1/x\n  container-title: J\n": "published",
		"  doi: 10.1/x\n":                       "in review",
		"  container-title: J\n":                "in review",
	} {
		f := newFixture(t)
		f.write(released, rp+"_frontmatter.yml", front+citation)
		if err := f.run(); err != nil {
			t.Fatal(err)
		}
		if out := f.read("content/research/fixture-study/released-paper.md"); !strings.Contains(out, `status: "`+want+`"`) {
			t.Errorf("%q: want status %q in\n%s", citation, want, out)
		}
	}
}

func TestYAMLShapes(t *testing.T) {
	f := newFixture(t)
	f.write(released, rp+"_frontmatter.yml", `title: |
  Two
  lines, mail a.b@example.org
date: 2026-01-02T03:04:05Z
draft: false
license: {type: open-access, text: CC0}
keywords: "Citizen Science, FHIR; fhir, `+strings.Repeat("x", 300)+`"
`)
	f.write(released, rp+"_author.yml", `authors:
  - name: Solo Person
    email: solo@example.org
    roles: [supervision]
  - name: {given: Aly, family: Lamuri}
    affiliations: a
    roles: {software: lead}
  - name: {literal: Some Group}
    affiliation: [{name: Inline Lab}, 1]
affiliations:
  - {id: a, name: "Lab of x@example.org"}
  - {id: 1, name: One}
`)
	f.write(released, rp+"_abstract.yml", "abstract: \"Write to c@example.org about $x^2$ {{< y >}}\\r\\n\\n\"\n")
	f.write(released, rp+"_journal.yml", "format:\n  pdf: default\n  b: {journal: {name: Target Journal, highlights: See d@example.org}}\n  a: {journal: {highlights: [late]}}\n")
	if err := f.run(); err != nil {
		t.Fatal(err)
	}
	got := f.read("content/research/fixture-study/released-paper.md")
	want := `---
title: "Two lines, mail [email removed]"
date: 2026-01-02
tags:
  - "citizen-science"
  - "fhir"
params:
  kind: "research"
  status: "in review"
  license: "CC0"
  authors:
    - name: "Solo Person"
    - name: "Aly Lamuri"
      affiliations:
        - "Lab of [email removed]"
      roles:
        - "software"
    - name: "Some Group"
      affiliations:
        - "Inline Lab"
        - "One"
  highlights:
    - "See [email removed]"
`
	if !strings.HasPrefix(got, want) {
		t.Errorf("got:\n%s", got)
	}
	if body := "---\nWrite to [email removed] about $x^2$ {{</* y */>}}\n"; !strings.HasSuffix(got, body) {
		t.Errorf("body:\n%s", got)
	}
	if len(f.warns) != 2 || !strings.Contains(f.warns[0], "255 bytes") ||
		!strings.Contains(f.warns[1], `"released-paper"`) || !strings.Contains(f.warns[1], "math") {
		t.Errorf("warnings: %q", f.warns)
	}
}

func TestOptionalJournal(t *testing.T) {
	f := newFixture(t)
	f.remove(released, rp+"_journal.yml")
	if err := f.run(); err != nil {
		t.Fatal(err)
	}
}

func TestPinnedByRef(t *testing.T) {
	sha := strings.Repeat("a1", 20)
	for ref, want := range map[string]string{
		sha:  `tag_url: "` + repo + `/tree/` + sha + "\"\n---\n",
		"v9": `tag_url: "` + repo + "/releases/tag/v9\"\n  pdf_url: \"" + repo + "/releases/download/v9/released-paper.pdf\"\n---\n",
	} {
		f := newFixture(t)
		f.cfg.Studies[0].Version, f.cfg.Studies[0].Ref = "", ref
		f.fetch[repo+" "+ref] = f.fetch[repo+" "+released]
		if err := f.run(); err != nil {
			t.Fatal(err)
		}
		if out := f.read("content/research/fixture-study/released-paper.md"); !strings.Contains(out, want) {
			t.Errorf("ref %s:\n%s", ref, out)
		}
	}
}

func TestErrors(t *testing.T) {
	const author = rp + "_author.yml"
	const front = rp + "_frontmatter.yml"
	index := func(path string) string { return "manuscripts:\n  - {id: released-paper, path: " + path + "}\n" }
	cases := []struct {
		name, ref, file string
		content         string // "" removes the file
		want            []string
	}{
		{"no index", released, "opendraft.yml", "", []string{"opendraft.yml", "missing"}},
		{"no index on default branch", "HEAD", "opendraft.yml", "", []string{"opendraft.yml", "HEAD", "missing"}},
		{"unknown id", released, "opendraft.yml", "manuscripts: [{id: other, path: x}]", []string{`unknown manuscript "released-paper"`}},
		{"listed twice", released, "opendraft.yml", "manuscripts: [{id: a, path: x}, {id: a, path: y}]", []string{"listed twice"}},
		{"parent path", released, "opendraft.yml", index("manuscripts/../.."), []string{`without ".."`}},
		{"absolute path", released, "opendraft.yml", index("/etc"), []string{"relative"}},
		{"no frontmatter", released, front, "", []string{front, "missing"}},
		{"bad frontmatter", released, front, "title: [\nx@example.org", []string{front, "not valid YAML"}},
		{"duplicate key", released, front, "x@example.org: 1\nx@example.org: 2", []string{front, "not valid YAML (line 2)"}},
		{"no title", released, front, "- a", []string{front, "no title"}},
		{"bad date", released, front, "title: T\ndate: today", []string{front, "date"}},
		{"draft", released, front, "title: T\ndate: 2026-01-01\ndraft: true", []string{front, "draft"}},
		{"draft as text", released, front, "title: T\ndate: 2026-01-01\ndraft: 'yes'", []string{front, "draft"}},
		{"draft unclear", released, front, "title: T\ndate: 2026-01-01\ndraft:", []string{front, "draft"}},
		{"deep YAML", released, front, strings.Repeat("[", 50000), []string{front, "nested too deeply"}},
		{"deep block YAML", released, front, strings.Repeat("- ", 20000), []string{front, "nested too deeply"}},
		{"large file", released, front, strings.Repeat("a", maxSize+1), []string{front, "larger than"}},
		{"no authors file", released, author, "", []string{author, "missing"}},
		{"no authors", released, author, "authors: []", []string{author, "no authors"}},
		{"nameless author", released, author, "authors: [x, {}]", []string{author, "author 1 has no name"}},
		{"undefined ref", released, author, "authors: [{name: A, affiliations: [{ref: nope}]}]", []string{author, `"nope" is not defined`}},
		{"no abstract file", released, rp + "_abstract.yml", "", []string{"_abstract.yml", "missing"}},
		{"empty abstract", released, rp + "_abstract.yml", "abstract: [a]", []string{"_abstract.yml", "no abstract"}},
		{"bad journal", released, rp + "_journal.yml", "name: Target Journal\n  x: [", []string{"_journal.yml", "not valid YAML"}},
		{"untitled in preparation", "HEAD", "manuscripts/second-paper/_frontmatter.yml", "date: 2026-01-01", []string{"second-paper/_frontmatter.yml", "no title"}},
	}
	for _, c := range cases {
		t.Run(c.name, func(t *testing.T) {
			f := newFixture(t)
			if c.content == "" {
				f.remove(c.ref, c.file)
			} else {
				f.write(c.ref, c.file, c.content)
			}
			checkError(t, f.run(), append(c.want, repo))
		})
	}
}

func checkError(t *testing.T, err error, want []string) {
	t.Helper()
	var fe *pipeline.FileError
	if !errors.As(err, &fe) {
		t.Fatalf("err = %v, want a *pipeline.FileError", err)
	}
	for _, w := range want {
		if !strings.Contains(err.Error(), w) {
			t.Errorf("err = %v, want %q in it", err, w)
		}
	}
	for _, banned := range []string{"@", "Target Journal"} {
		if strings.Contains(err.Error(), banned) {
			t.Errorf("err holds %q: %v", banned, err)
		}
	}
}

func TestSymlinkOutOfCheckout(t *testing.T) {
	f := newFixture(t)
	outside := filepath.Join(t.TempDir(), "secret.yml")
	if err := os.WriteFile(outside, []byte("abstract: secret\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	f.remove(released, rp+"_abstract.yml")
	if err := os.Symlink(outside, filepath.Join(f.fetch[repo+" "+released], rp+"_abstract.yml")); err != nil {
		t.Fatal(err)
	}
	checkError(t, f.run(), []string{"_abstract.yml", "escapes"})
}

func TestConfigClashes(t *testing.T) {
	for want, change := range map[string]func(s []config.Study) []config.Study{
		"listed twice": func(s []config.Study) []config.Study { return append(s, s[0]) },
		"same name": func(s []config.Study) []config.Study {
			s[1].Repo = "https://github.com/other/fixture-study"
			return s
		},
		"as a file name": func(s []config.Study) []config.Study { s[0].Manuscript = "../x"; return s },
		"as a directory": func(s []config.Study) []config.Study { s[0].Repo = "https://github.com/example/.."; return s },
	} {
		f := newFixture(t)
		f.cfg.Studies = change(slices.Clone(f.cfg.Studies))
		checkError(t, f.run(), []string{want})
	}
}

func TestNoStudies(t *testing.T) {
	f := newFixture(t)
	f.cfg.Studies = nil
	if err := f.run(); err != nil {
		t.Fatal(err)
	}
	if got := f.read("data/generated/studies.json"); got != "[]\n" {
		t.Errorf("studies.json = %q", got)
	}
}

// TestCitizenScience reads the real repository. Set STUDIES_NETWORK=1 to run it.
func TestCitizenScience(t *testing.T) {
	const real = "https://github.com/konsulin-care/citizen-science"
	if os.Getenv("STUDIES_NETWORK") == "" {
		t.Skip("STUDIES_NETWORK is not set")
	}
	if err := exec.Command("git", "ls-remote", real, "HEAD").Run(); err != nil {
		t.Skip("no network:", err)
	}
	cfg, err := config.Load("../../hugo.toml")
	if err != nil {
		t.Fatal(err)
	}
	f := &fixture{t: t, cfg: cfg, root: t.TempDir()}
	err = Source{}.Run(context.Background(), &pipeline.Env{
		Config: cfg,
		Fetch:  fetch.New(t.TempDir()),
		Out:    pipeline.NewWriter(f.root),
		Warn:   func(_, msg string) { t.Log("warning:", msg) },
		Info:   func(string, string) {},
	})
	if err != nil {
		t.Fatal(err)
	}
	index := f.read("content/research/citizen-science/_index.md")
	_, list, _ := strings.Cut(index, "in_preparation:\n")
	if n := strings.Count(list, "    - "); n != 2 {
		t.Errorf("%d titles in preparation, want 2:\n%s", n, index)
	}
	for name, data := range files(t, f.root) {
		for _, banned := range []string{"@", "SSM - Mental Health", "corresponding", "email"} {
			if bytes.Contains(data, []byte(banned)) {
				t.Errorf("%s holds %q", name, banned)
			}
		}
	}
}
