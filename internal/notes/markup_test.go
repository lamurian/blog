package notes

import (
	"fmt"
	"html"
	"math/rand/v2"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"slices"
	"strings"
	"testing"
)

// hidden is a repository with a private note per title and the given files.
func hidden(t *testing.T, titles []string, files map[string]string) result {
	t.Helper()
	for i, title := range titles {
		files[fmt.Sprintf("Areas/hidden%d.md", i)] =
			"---\ntitle: '" + strings.ReplaceAll(title, "'", "''") + "'\npublish: false\n---\n"
	}
	r := run(t, repo(t, files))
	if r.err != nil {
		t.Fatal(r.err)
	}
	return r
}

// Every mark around the first, a middle and the last word of a title. The words
// around it stay, and no half of a mark is left.
func TestSplitTitle(t *testing.T) {
	forms := []struct{ name, open, shut string }{
		{"strong", "**", "**"}, {"emphasis", "*", "*"}, {"underscores", "__", "__"}, {"underscore", "_", "_"},
		{"strike", "~~", "~~"}, {"highlight", "==", "=="}, {"code", "`", "`"}, {"double code", "``", "``"},
		{"both", "***", "***"}, {"tag", "<em>", "</em>"}, {"span", `<span class="x">`, "</span>"},
		{"link", "[", "](https://example.org/a_b)"}, {"image", "![", "](i.png)"},
		{"reference link", "[", "][ref]"}, {"shortcut link", "[", "]"}, {"comment", "<!-- c -->", "<!-- d -->"},
	}
	words := []string{"Zqxa", "Zqxb", "Zqxc"}
	for _, f := range forms {
		for at := range words {
			parts := slices.Clone(words)
			parts[at] = f.open + parts[at] + f.shut
			body := "before " + strings.Join(parts, " ") + " after\n"
			r := hidden(t, []string{strings.Join(words, " ")}, map[string]string{"Areas/n.md": doc("N", body)})
			got := r.body(t, "n")
			if f.name == "comment" { // a whole comment may stay; no one sees it
				got = tags.ReplaceAllString(got, "")
			}
			want := "before unpublished note after\n"
			switch {
			case at == 0: // the mark before the title may stay, as a pair
				want = "before " + got[len("before "):]
			case at == 2:
				want = got[:len(got)-len(" after\n")] + " after\n"
			}
			rest := strings.NewReplacer(f.open+placeholder+f.shut, placeholder, f.open, "§", f.shut, "§").Replace(got)
			if got != want || rest != "before unpublished note after\n" {
				t.Errorf("%s at %d: %q", f.name, at, got)
			}
		}
	}
}

func TestVisibleTitle(t *testing.T) {
	titles := []string{"Zqx Salary Plan", "Zqx Rule", "Zqx-Fi Guide", "Zqx - A --- B... \"C\""}
	for src, want := range map[string]string{
		"**Zqx-Fi** Guide achieves\n":                    "unpublished note achieves\n",
		"# The Zqx **Salary** Plan now\n":                "# The unpublished note now\n",
		"| a | b |\n|---|---|\n| *Zqx* Rule | keep |\n":  "| a | b |\n|---|---|\n| unpublished note | keep |\n",
		"- one\n- Zqx\n  *Salary*\n  Plan two\n":         "- one\n- unpublished note two\n",
		"> x Zqx\n> **Salary**\n> Plan y\n":              "> x unpublished note y\n",
		"* Zqx **Rule**\n* next\n":                       "* unpublished note\n* next\n",
		"Zqx\\\n**Rule** a\n":                            "unpublished note a\n",
		"Zqx  \nRule a\n":                                "unpublished note a\n",
		"Zqx<br>Rule a<br>\n":                            "unpublished note a<br>\n",
		"Zqx \\*Rule\\* a\n":                             "unpublished note\\* a\n",
		"**snake\\_case** Zqx \\[Rule\\] b\n":            "**snake\\_case** unpublished note\\] b\n",
		"**see Zqx Rule and Zqx-Fi Guide now** end\n":    "**see unpublished note and unpublished note now** end\n",
		"**keep Zqx** Rule tail\n":                       "keep unpublished note tail\n",
		"Zqx **Rule tail** keep\n":                       "unpublished note tail keep\n",
		"`run Zqx` Rule tail\n":                          "`run `unpublished note tail\n",
		"Zqx `Rule --all` tail\n":                        "unpublished note` --all` tail\n",
		"<em>keep Zqx</em> Rule\n":                       "keep unpublished note\n",
		"Zqx [Salary](https://example.org) Plan\n":       "unpublished note\n",
		"Zqx [@a] Rule\n":                                "unpublished note\n",
		"Zqx Rule [@a]\n":                                "unpublished note [[1](#ref-a)]\n",
		"Zqx – A — B… “C” end\n":                         "unpublished note end\n",
		"Zqx -- A &mdash; B&hellip; &quot;C&quot; end\n": "unpublished note end\n",
		"```\nZqx **Rule** x\n```\n":                     "```\nunpublished note** x\n```\n",
		"Zqxs **Rule** and Zqx Rules\n":                  "Zqxs **Rule** and Zqx Rules\n",
	} {
		r := hidden(t, titles, map[string]string{"Areas/n.md": doc("N", src)})
		if got := r.body(t, "n"); got != want {
			t.Errorf("%q\n got %q\nwant %q", src, got, want)
		}
	}
}

func TestSplitTitleInReferenceAndDescription(t *testing.T) {
	r := hidden(t, []string{"Zqx Rule"}, map[string]string{
		"Areas/n.md": "---\ntitle: N\ndescription: On **Zqx** Rule here\n---\n[@z]\n",
		"ref.bib":    "@misc{z, title = {About <i>Zqx</i> Rule today}, year = {2000}}\n",
	})
	for _, want := range []string{`description: "On unpublished note here"`, `text: "About unpublished note today (2000)."`} {
		if page := r.files["content/notes/n.md"]; !strings.Contains(page, want) {
			t.Errorf("no %q in %q", want, page)
		}
	}
}

var (
	tags    = regexp.MustCompile(`(?s)<!--.*?-->|<[^>]*>`)
	blocks  = regexp.MustCompile(`</?(?:p|li|ul|ol|blockquote|table|tr|td|th|thead|tbody|h[1-6]|pre|div)\b[^>]*>|<br ?/?>`)
	shown   = strings.NewReplacer("’", "'", "‘", "'", "“", `"`, "”", `"`, "–", "-")
	builtAt = regexp.MustCompile(`(?s)<main>(.*)</main>`)
)

// render builds the Markdown documents with Hugo and returns the text a reader
// of each sees.
func rendered(t *testing.T, hugo string, docs map[string]string) map[string]string {
	t.Helper()
	dir := t.TempDir()
	files := map[string]string{
		"hugo.toml": "disableKinds = ['home', 'section', 'taxonomy', 'term', 'rss', 'sitemap']\n" +
			"[markup.goldmark.renderer]\nunsafe = true\n",
		"layouts/page.html": "<main>{{ .Content }}</main>",
	}
	for name, body := range docs {
		files["content/"+name+".md"] = "---\ntitle: x\n---\n" + body
	}
	for name, data := range files {
		p := filepath.Join(dir, name)
		if err := os.MkdirAll(filepath.Dir(p), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(p, []byte(data), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	if out, err := exec.Command(hugo, "--source", dir, "--quiet").CombinedOutput(); err != nil {
		t.Fatalf("hugo: %v\n%s", err, out)
	}
	seen := map[string]string{}
	for name := range docs {
		data, err := os.ReadFile(filepath.Join(dir, "public", name, "index.html"))
		if err != nil {
			t.Fatal(err)
		}
		m := builtAt.FindSubmatch(data)
		s := tags.ReplaceAllString(blocks.ReplaceAllString(string(m[1]), " "), "")
		seen[name] = strings.Join(strings.Fields(shown.Replace(html.UnescapeString(s))), " ")
	}
	return seen
}

// Titles marked up at random: the rendered page shows none of them, keeps every
// word around them and shows no mark that the source did not show.
func TestRandomMarkupRendered(t *testing.T) {
	hugo, err := exec.LookPath("hugo")
	if err != nil {
		t.Skip("hugo is not installed")
	}
	const cases = 600
	rnd := rand.New(rand.NewPCG(1, 2))
	pick := func(s []string) string { return s[rnd.IntN(len(s))] }
	// Letters only, so that no word is part of another.
	word := func(kind string, i, j int) string {
		return kind + string([]byte{'a' + byte(i/26), 'a' + byte(i%26), 'a' + byte(j)}) + "q"
	}
	marks := [][2]string{{"**", "**"}, {"*", "*"}, {"__", "__"}, {"_", "_"}, {"~~", "~~"}, {"`", "`"},
		{"<em>", "</em>"}, {`<span class="x">`, "</span>"}, {"[", "](https://example.org/x_y)"}, {"[", "][ref]"}}
	joins := []string{" ", " ", " ", " ", "\n", "  \n", "\\\n", "<br>", " <!-- c --> "}

	var titles []string
	around := make([][]string, cases)
	files := map[string]string{}
	source := map[string]string{}
	for i := range cases {
		var title, words []string
		for j := range 2 + rnd.IntN(3) {
			title = append(title, word("t", i, j))
		}
		before, after := rnd.IntN(3), rnd.IntN(3)
		for j := range before {
			words = append(words, word("b", i, j))
		}
		words = append(words, title...)
		for j := range after {
			words = append(words, word("c", i, j))
		}
		titles = append(titles, strings.Join(title, " "))
		around[i] = append(slices.Clone(words[:before]), words[before+len(title):]...)

		// Each mark wraps a run of whole words; two nest or follow each other.
		parts := slices.Clone(words)
		var used [][2]int
		for range 1 + rnd.IntN(3) {
			from := rnd.IntN(len(words))
			to := from + rnd.IntN(len(words)-from)
			m := marks[rnd.IntN(len(marks))]
			clash := slices.ContainsFunc(used, func(u [2]int) bool {
				disjoint := to < u[0] || from > u[1]
				nests := from <= u[0] && to >= u[1]
				return !disjoint && !nests
			})
			// A code span or a link holds no link, and code holds no marks.
			if clash || len(used) > 0 && (m[0] == "`" || m[0] == "[") {
				continue
			}
			used = append(used, [2]int{from, to})
			parts[from], parts[to] = m[0]+parts[from], parts[to]+m[1]
		}
		body := parts[0]
		for _, p := range parts[1:] {
			body += pick(joins) + p
		}
		switch rnd.IntN(5) {
		case 0:
			body = "> " + strings.ReplaceAll(body, "\n", "\n> ")
		case 1:
			body = "- " + strings.ReplaceAll(body, "\n", "\n  ")
		case 2:
			body = "## " + strings.NewReplacer("  \n", " ", "\\\n", " ", "\n", " ").Replace(body)
		case 3:
			body = "| h |\n|---|\n| " + strings.NewReplacer("  \n", " ", "\\\n", " ", "\n", " ").Replace(body) + " |"
		}
		body += "\n\n[ref]: https://example.org/r\n"
		name := fmt.Sprintf("n%d", i)
		files["Areas/"+name+".md"] = doc("N", body)
		source[name] = body
	}
	r := hidden(t, titles, files)
	out := map[string]string{}
	for name := range source {
		out[name] = r.body(t, name)
	}
	was, is := rendered(t, hugo, source), rendered(t, hugo, out)

	visible, failed := 0, 0
	for i := range cases {
		name := fmt.Sprintf("n%d", i)
		var faults []string
		if strings.Contains(was[name], titles[i]) {
			visible++
		}
		if strings.Contains(is[name], titles[i]) {
			faults = append(faults, "title shows")
		}
		for _, w := range around[i] {
			if strings.Count(is[name], w) != 1 {
				faults = append(faults, "lost "+w)
			}
		}
		for _, mark := range []string{"*", "_", "~", "`", "[", "]", "<", ">"} {
			if !strings.Contains(was[name], mark) && strings.Contains(is[name], mark) {
				faults = append(faults, "stray "+mark)
			}
		}
		if len(faults) > 0 {
			if failed++; failed <= 8 {
				t.Errorf("%s %v\nsource %q\noutput %q\nshows  %q", name, faults, source[name], out[name], is[name])
			}
		}
	}
	t.Logf("%d cases, title visible in %d sources, %d failed", cases, visible, failed)
	if visible < cases*3/4 {
		t.Errorf("only %d of %d sources show their title", visible, cases)
	}
	if failed > 0 {
		t.Errorf("%d cases failed", failed)
	}
}
