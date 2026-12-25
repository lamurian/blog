package notes

import (
	"context"
	"io/fs"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"

	"github.com/lamurian/blog/internal/config"
	"github.com/lamurian/blog/internal/pipeline"
)

const testdata = "../../testdata"

type fakeFetcher string

func (f fakeFetcher) Dir(context.Context, string, string, pipeline.RefKind) (string, string, error) {
	return string(f), "0000000000000000000000000000000000000000", nil
}

type result struct {
	files    map[string]string
	warnings []string
	info     []string
	err      error
}

// all is everything a run said or wrote.
func (r result) all() string {
	var b strings.Builder
	for name, data := range r.files {
		b.WriteString(name + "\n" + data)
	}
	b.WriteString(strings.Join(r.warnings, "\n") + strings.Join(r.info, "\n"))
	if r.err != nil {
		b.WriteString(r.err.Error())
	}
	return b.String()
}

func (r result) body(t *testing.T, slug string) string {
	t.Helper()
	page, ok := r.files["content/notes/"+slug+".md"]
	if !ok {
		t.Fatalf("no page %q; error: %v", slug, r.err)
	}
	_, body, _ := strings.Cut(strings.TrimPrefix(page, "---\n"), "\n---\n")
	return body
}

// run runs the source on the notes in repo.
func run(t *testing.T, repo string) result {
	t.Helper()
	cfg, err := config.Load(testdata + "/sources/sync.toml")
	if err != nil {
		t.Fatal(err)
	}
	out := t.TempDir()
	var r result
	r.err = Source{}.Run(context.Background(), &pipeline.Env{
		Config: cfg,
		Fetch:  fakeFetcher(repo),
		Out:    pipeline.NewWriter(out),
		Warn:   func(_, msg string) { r.warnings = append(r.warnings, msg) },
		Info:   func(_, msg string) { r.info = append(r.info, msg) },
	})
	r.files = read(t, out)
	return r
}

func read(t *testing.T, root string) map[string]string {
	t.Helper()
	files := map[string]string{}
	err := fs.WalkDir(os.DirFS(root), ".", func(name string, d fs.DirEntry, err error) error {
		if err != nil || d.IsDir() {
			return err
		}
		data, err := os.ReadFile(filepath.Join(root, name))
		files[name] = string(data)
		return err
	})
	if err != nil {
		t.Fatal(err)
	}
	return files
}

// repo writes a notes repository with the three configured directories.
func repo(t *testing.T, files map[string]string) string {
	t.Helper()
	root := t.TempDir()
	all := map[string]string{"ref.bib": "@misc{a, title = {A}, year = {2000}}\n"}
	for _, dir := range []string{"Projects", "Areas", "Resources"} {
		all[dir+"/.keep"] = ""
	}
	for name, data := range files {
		all[name] = data
	}
	for name, data := range all {
		full := filepath.Join(root, name)
		if err := os.MkdirAll(filepath.Dir(full), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(full, []byte(data), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	return root
}

func doc(title, body string) string { return "---\ntitle: " + title + "\n---\n" + body }

func TestFixtures(t *testing.T) {
	r := run(t, testdata+"/sources/notes")
	if r.err != nil {
		t.Fatal(r.err)
	}
	want := map[string]string{}
	for name, data := range read(t, testdata+"/site") {
		if strings.HasPrefix(name, "content/notes/") || name == "data/generated/notes.json" {
			want[name] = data
		}
	}
	for name, data := range want {
		if r.files[name] != data {
			t.Errorf("%s differs:\n%s", name, r.files[name])
		}
	}
	if len(r.files) != len(want) {
		t.Errorf("wrote %d files, want %d", len(r.files), len(want))
	}
	wantWarnings := []string{
		"skipped 2 notes whose publish flag cannot be read: Resources/fixture-broken-note.md, Resources/fixture-unclear-flag.md",
		`unknown citation key "nosuchkey2020" in Areas/fixture-health-standards.md`,
		`unknown citation key "alsomissing" in Areas/fixture-health-standards.md`,
		"cited keys duplicated in ref.bib, the first entry wins: 1",
	}
	slices.Sort(wantWarnings)
	slices.Sort(r.warnings)
	if !slices.Equal(r.warnings, wantWarnings) {
		t.Errorf("warnings = %q", r.warnings)
	}
	if strings.Contains(r.all(), "CANARY-UNPUBLISHED") {
		t.Error("the canary reached the output")
	}
}

// A random marker in every field of a private note must not come out, whatever
// form the links to it take.
func TestPrivateNoteNeverLeaks(t *testing.T) {
	const marker = "zqx7marker"
	secret := "---\ntitle: " + marker + " title\ndescription: " + marker + "\ndate: 2026-01-01\n" +
		"author: " + marker + "\neditor: " + marker + "\ntags: [" + marker + "]\n" + marker + ": " + marker +
		"\npublish: false\n---\n# " + marker + "\n" + marker + " [@" + marker + "] [[pub]] [x](pub.md) a@" + marker + ".org\n"
	name := marker + "-plan"
	diary := marker + "diary"
	links := []string{
		"[[" + name + "]]", "[[Resources/" + name + "]]", "[[" + name + ".md]]", "[[" + name + "#head]]",
		"[[" + strings.ToUpper(name) + "]]", "![[" + name + "]]",
		"[[" + name + "|lbl]]", "[t](" + name + ".md)", "[t](../Resources/" + name + ".md)",
		"[t](Resources/" + name + ".md#head)", "[t](<" + name + ".md>)", "[t](" + name + `.md "x")`,
		"[[" + diary + "]]", "[[Resources/" + diary + "#head]]", "[[" + strings.ToUpper(diary) + "]]",
		"[t](" + diary + ".md)", "[[" + diary + `\|lbl]]`,
		"[t](Secret%20" + marker + ".md)", "[[Secret " + marker + "]]",
	}
	var body strings.Builder
	for _, l := range links {
		body.WriteString("- " + l + "\n")
	}
	body.WriteString("\n```\n" + strings.Join(links[:11], "\n") + "\n" + name + " " + diary + ".md [[" + diary + "]]\n```\n" +
		"`" + name + "` [@" + name + "]\n")
	r := run(t, repo(t, map[string]string{
		"Resources/" + name + ".md":             secret,
		"Resources/" + diary + ".md":            secret,
		"Resources/Secret " + marker + ".md":    secret,
		"Resources/sub/" + marker + "-crlf.md":  strings.ReplaceAll(secret, "\n", "\r"),
		"Projects/pub.md":                       doc("Pub", body.String()),
		"Projects/" + "see-" + name + "-too.md": doc("Other", "text\n"),
	}))
	if r.err != nil {
		t.Fatal(r.err)
	}
	// The published file name that merely contains the private one is its own.
	all := strings.ReplaceAll(r.all(), "see-"+name+"-too", "")
	if i := strings.Index(strings.ToLower(all), marker); i >= 0 {
		t.Errorf("marker leaked: %q", all[max(0, i-80):min(len(all), i+80)])
	}
	page := r.body(t, "pub")
	for _, want := range []string{"- [unpublished note]\n", "- lbl\n", "- t\n"} {
		if !strings.Contains(page, want) {
			t.Errorf("no %q in\n%s", want, page)
		}
	}
	if strings.Contains(page, "/notes/") {
		t.Errorf("link to a private note:\n%s", page)
	}
}

func TestErrorsDoNotNamePrivateNotes(t *testing.T) {
	root := repo(t, map[string]string{"Projects/a.md": doc("A", "")})
	if err := os.Symlink("a.md", filepath.Join(root, "Projects", "zqx7-private.md")); err != nil {
		t.Fatal(err)
	}
	r := run(t, root)
	if r.err == nil || !strings.Contains(r.err.Error(), "symlink") || strings.Contains(r.all(), "zqx7") {
		t.Fatalf("error = %v", r.err)
	}
}

func TestPublishFlag(t *testing.T) {
	front := func(line string) string { return "---\ntitle: T\n" + line + "\n---\nbody\n" }
	tests := map[string]struct {
		src  string
		want state
	}{
		"absent":             {front("x: 1"), published},
		"yes":                {front(`publish: " YES "`), published},
		"false":              {front("publish: false"), private},
		"capital key":        {front("Publish: false"), private},
		"spaced key":         {front(`" publish ": false`), private},
		"zero width key":     {front("\"\u200bpublish\u200b\": false"), private},
		"capital value":      {front(`publish: "False"`), private},
		"spaced value":       {front(`publish: " no "`), private},
		"zero width value":   {front("publish: \"off\u200b\""), private},
		"empty":              {front("publish:"), skipped},
		"unclear":            {front("publish: nope"), skipped},
		"two spellings":      {front("publish: true\nPublish: false"), skipped},
		"nested":             {front("x:\n  publish: false"), published},
		"CR only":            {"--- \rpublish: false\r---\rbody\r", private},
		"BOM and CRLF":       {"\ufeff---\r\npublish: no\r\n---\r\n", private},
		"late frontmatter":   {"\n---\npublish: false\n---\n", skipped},
		"no frontmatter":     {"publish is a verb.\n# H\npublish: false\n", published},
		"loose flag":         {"intro\n  \"Publish\"\t:  'No'  # later\n", skipped},
		"line 40":            {strings.Repeat("x\n", 39) + "publish: off\n", skipped},
		"line 41":            {strings.Repeat("x\n", 40) + "publish: off\n", published},
		"tab after the hash": {"#\tH\npublish: no\n", published},
		"not UTF-8":          {"\xff", skipped},
		"four dashes":        {"----\npublish: false\n", skipped},
		"empty frontmatter":  {"---\n---\npublish: false\n", published},
	}
	for name, tc := range tests {
		r := run(t, repo(t, map[string]string{"Areas/n.md": tc.src}))
		if r.err != nil {
			t.Fatalf("%s: %v", name, r.err)
		}
		_, written := r.files["content/notes/n.md"]
		if written != (tc.want == published) {
			t.Errorf("%s: written = %v", name, written)
		}
		warned := strings.Contains(strings.Join(r.warnings, "\n"), "skipped 1 notes")
		if warned != (tc.want == skipped) {
			t.Errorf("%s: warnings = %q", name, r.warnings)
		}
	}
}

func TestBodyRules(t *testing.T) {
	long := strings.Repeat("t", 256)
	r := run(t, repo(t, map[string]string{
		"Areas/n.md": "---\ntitle: N\ndate: soon\ntags: [B, b, " + long + "]\n---\n" +
			"[see [@a]](missing.md)\n\n> ```{r, echo=FALSE}\n> [[deep]]\n> ```\n\n~~~ r {x}\n~~~\n```{=html}\n```\n" +
			"![[deep#A heading|d]]\n\n  \n",
		"Areas/sub/x/deep.md": doc(`"Deep [1]"`, "[[n]]\n"),
		"Projects/Deep!.md":   doc("Other", "[[Areas/n]] [a](../Areas/n.md)\n"),
	}))
	if r.err != nil {
		t.Fatal(r.err)
	}
	want := "see [[1](#ref-a)]\n\n> ```r\n> [[deep]]\n> ```\n\n~~~ r\n~~~\n```\n```\n" +
		"[d](/notes/areas-deep/#A%20heading)\n"
	if got := r.body(t, "n"); got != want {
		t.Errorf("body = %q\nwant %q", got, want)
	}
	if got := r.body(t, "areas-deep"); got != "[N](/notes/n/)\n" {
		t.Errorf("deep = %q", got)
	}
	if page := r.files["content/notes/n.md"]; strings.Contains(page, "date:") || !strings.Contains(page, "tags:\n  - \"b\"\nparams:") {
		t.Errorf("page = %q", page)
	}
	if got := strings.Join(r.warnings, "\n"); !strings.Contains(got, "tag longer") || !strings.Contains(got, "unreadable date") {
		t.Errorf("warnings = %q", got)
	}
}

func TestSlugClashIsAnError(t *testing.T) {
	r := run(t, repo(t, map[string]string{"Areas/a b.md": doc("A", ""), "Areas/sub/a-b.md": doc("B", "")}))
	if r.err == nil || !strings.Contains(r.err.Error(), "same slug") {
		t.Fatalf("error = %v", r.err)
	}
}

// Titles with every character a transform may change, mentioned in the ways a
// note can write them.
func TestTitlesNeverLeak(t *testing.T) {
	cases := []struct {
		title    string
		mentions []string
	}{
		{"Zqx Plan", []string{"the zqx\nPLAN.", "> Zqx\n> Plan", "Zqx\u00a0 \tPlan", "`Zqx Plan`", "zqx-plan", "a_Zqx Plan_b"}},
		{"Zqx $p|q$ rule", []string{"Zqx $p|q$ rule", "| a |\n|---|\n| Zqx $p|q$ rule |", `Zqx $p\|q$ rule`}},
		{`Zqx's "big" day`, []string{"Zqx’s “big” day", `Zqx\'s \"big\" day`, "Zqx&#39;s &quot;big&quot; day"}},
		{"Zqx: A & B | C", []string{"| x |\n|---|\n| Zqx: A & B \\| C |", `Zqx\: A \& B \| C`, "Zqx: A &amp; B | C"}},
		{"[Zqx] *new* `code`", []string{"[Zqx] *new* `code`", "\\[Zqx\\] \\*new\\* \\`code\\`"}},
		{"Zqx {{< ref >}} and {{% x %}}", []string{"Zqx {{< ref >}} and {{% x %}}"}},
		{"Zqx {{< open", []string{"Zqx {{< open"}},
		{"Zqx mail me@example.org now", []string{"Zqx mail me@example.org now"}},
		{"Zqx-Fi", []string{"Zqx-Fi"}},
		{"Zqx Plan Of Record", []string{"Zqx Plan Of Record"}},
		{"Zqx", []string{"[[hidden0|Zqx]]", "[**zqx**](hidden0.md)", "[[hidden0\\|Zqx]]"}},
		{"[Zqx]", []string{"[[hidden0|[Zqx]]]", `[\[Zqx\]](hidden0.md)`}},
	}
	for _, tc := range cases {
		yaml := "'" + strings.ReplaceAll(tc.title, "'", "''") + "'"
		for name, front := range map[string]string{
			"private": "---\ntitle: " + yaml + "\npublish: false\n---\n",
			"skipped": "---\ntitle: " + yaml + "\nbad: a: b\n---\n",
		} {
			for _, mention := range tc.mentions {
				r := run(t, repo(t, map[string]string{
					"Areas/hidden0.md": front,
					"Areas/n.md":       "---\ntitle: N\ndescription: " + yaml + "\n---\n" + mention + "\n",
				}))
				if r.err != nil {
					t.Fatal(r.err)
				}
				body := r.body(t, "n")
				kept := mention == "a_Zqx Plan_b" && !strings.Contains(body, placeholder)
				if strings.Contains(strings.ToLower(body), "zqx") && !kept {
					t.Errorf("%s %q in %q: %q", name, tc.title, mention, body)
				}
				wordy := tc.title != "Zqx" && tc.title != "[Zqx]"
				if page := r.files["content/notes/n.md"]; wordy && !strings.Contains(page, `description: "unpublished note"`) {
					t.Errorf("%s %q: description in %q", name, tc.title, page)
				}
				if strings.Contains(strings.ToLower(strings.Join(r.warnings, "")), "zqx") {
					t.Errorf("%s: warnings %q", name, r.warnings)
				}
			}
		}
	}
}

func TestTitleRules(t *testing.T) {
	root := repo(t, map[string]string{
		"Areas/hidden.md":       "---\ntitle: Quiet Plan\npublish: false\n---\n",
		"Areas/longer.md":       "---\ntitle: The Quiet Plan Again\npublish: false\n---\n",
		"Areas/word.md":         "---\ntitle: Almanac\npublish: false\n---\n",
		"Areas/twin.md":         "---\ntitle: Same Title\npublish: false\n---\n",
		"Areas/quiet.md":        doc("Same title", ""),
		"Areas/self-hosting.md": doc("Server", ""),
		"Areas/s.md":            "---\ntitle: Self-Hosting\npublish: false\n---\n",
		"Areas/n.md": doc("About the quiet plan", "Quiet Planning, an Almanac, Same Title, the Quiet Plan again.\n"+
			"[[self-hosting]] [x](quiet.md#Quiet%20Plan) [@z]\n"),
		"ref.bib": "@misc{z, title = {On the Quiet Plan}, year = {2000}}\n",
	})
	r := run(t, root)
	if r.err != nil {
		t.Fatal(r.err)
	}
	want := "Quiet Planning, an Almanac, Same Title, unpublished note.\n" +
		"[Server](/notes/self-hosting/) [x](/notes/quiet/#unpublished note) [[1](#ref-z)]\n"
	if got := r.body(t, "n"); got != want {
		t.Errorf("body = %q\nwant %q", got, want)
	}
	page := r.files["content/notes/n.md"]
	for _, w := range []string{`title: "About the unpublished note"`, `text: "On the unpublished note (2000)."`} {
		if !strings.Contains(page, w) {
			t.Errorf("no %q in %q", w, page)
		}
	}
}

func TestTitleLine(t *testing.T) {
	for src, want := range map[string]string{
		"---\ntitle: A: b\n":                       "A: b",
		"---\r\n  Title : 'it''s'\r\n":             "it's",
		"title: \"a \\\"b\\\"\"\n":                 `a "b"`,
		"---\ntitle: >-\n  x\n":                    "",
		strings.Repeat("\n", 40) + "title: late\n": "",
		"no title here\n":                          "",
	} {
		if got := titleLine([]byte(src)); got != want {
			t.Errorf("titleLine(%q) = %q, want %q", src, got, want)
		}
	}
}

func TestRefusesPathsOutsideTheRepository(t *testing.T) {
	root := repo(t, nil)
	for _, dir := range []string{"..", "/etc", "Areas/../.."} {
		if _, err := load(root, []string{dir}); err == nil {
			t.Errorf("load(%q) passed", dir)
		}
	}
	if err := os.Symlink(t.TempDir(), filepath.Join(root, "Linked")); err != nil {
		t.Fatal(err)
	}
	if _, err := load(root, []string{"Linked"}); err == nil {
		t.Error("a symlinked directory passed")
	}
}
