package bib

import (
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strings"
	"testing"

	"github.com/goccy/go-yaml"
)

const fixtures = "../../testdata/"

func read(t *testing.T, path string) string {
	t.Helper()
	data, err := os.ReadFile(path)
	if err != nil {
		t.Fatal(err)
	}
	return string(data)
}

func parse(t *testing.T, src string) *Library {
	t.Helper()
	l, err := Parse([]byte(src))
	if err != nil {
		t.Fatal(err)
	}
	return l
}

func TestFixtures(t *testing.T) {
	l := parse(t, read(t, fixtures+"sources/notes/ref.bib"))
	rendered := regexp.MustCompile(`\[\[[0-9]+\]\(#ref-.*?\)[^\[\]]*\](?:$|[^(])|\[@[^\]]*\]`)
	// The notes source removes unpublished names after citing.
	leak := strings.NewReplacer("fixture-private-plan", "unpublished note")

	files, err := filepath.Glob(fixtures + "sources/notes/*/*.md")
	if err != nil {
		t.Fatal(err)
	}
	checked := 0
	var allUnknown, dups []string
	for _, src := range files {
		want, err := os.ReadFile(fixtures + "site/content/notes/" + filepath.Base(src))
		if err != nil {
			continue // unpublished, or renamed after a collision (no citations)
		}
		head, wantBody, _ := strings.Cut(strings.TrimPrefix(string(want), "---\n"), "\n---\n")
		var front struct {
			Params struct{ References []Reference }
		}
		if err := yaml.Unmarshal([]byte(head), &front); err != nil {
			t.Fatal(err)
		}
		_, body, _ := strings.Cut(strings.TrimPrefix(read(t, src), "---\n"), "\n---\n")
		out, refs, unknown := l.Cite(body)
		for i := range refs {
			refs[i].Text = leak.Replace(refs[i].Text)
			if l.Duplicated(refs[i].Key) {
				dups = append(dups, refs[i].Key)
			}
		}
		if !slices.Equal(refs, front.Params.References) {
			t.Errorf("%s: references\n got %#v\nwant %#v", src, refs, front.Params.References)
		}
		if got, exp := rendered.FindAllString(out, -1), rendered.FindAllString(wantBody, -1); !slices.Equal(got, exp) {
			t.Errorf("%s: citations\n got %q\nwant %q", src, got, exp)
		}
		allUnknown = append(allUnknown, unknown...)
		checked += len(refs)
	}
	if checked == 0 {
		t.Fatal("no golden references found")
	}
	if want := []string{"nosuchkey2020", "alsomissing"}; !slices.Equal(allUnknown, want) {
		t.Errorf("unknown = %q, want %q", allUnknown, want)
	}
	if want := []string{"undated"}; !slices.Equal(dups, want) {
		t.Errorf("cited duplicates = %q, want %q", dups, want)
	}
}

func TestCite(t *testing.T) {
	l := parse(t, "@misc{a, title={A}}\n@misc{b, title={B}}")
	const a, b = "[1](#ref-a)", "[2](#ref-b)"
	for in, want := range map[string]string{
		"x [@a; @b].":                     "x [" + a + ", " + b + "].",
		"[@a;]":                           "[" + a + "]",
		"[@a p. 3] [@no] [a@example.org]": "[@a p. 3] [@no] [a@example.org]",
		"[@a](u) [[@a]] \\[@a] [@a\n]":    "[@a](u) [[@a]] \\[@a] [@a\n]",
		"[see [@a]](u)":                   "[see [@a]](u)",
		"`[@a]` ``x ` [@a]`` [@a]":        "`[@a]` ``x ` [@a]`` [" + a + "]",
		"`multi\n[@a]` [@a]":              "`multi\n[@a]` [" + a + "]",
		"\\` [@a] `":                      "\\` [" + a + "] `",
		"a ` stray\n\n[@a] `":             "a ` stray\n\n[" + a + "] `",
		"- a `\n- [@a] `":                 "- a `\n- [" + a + "] `",
		"# a `\n[@a] `":                   "# a `\n[" + a + "] `",
		"~~~\n```\n[@a]\n~~~\n[@a]":       "~~~\n```\n[@a]\n~~~\n[" + a + "]",
		"````\n```\n[@a]\n````":           "````\n```\n[@a]\n````",
		"- ```sh\n  [@a]\n  ```":          "- ```sh\n  [@a]\n  ```",
		"> ```\n> [@a]\n\n[@a]":           "> ```\n> [@a]\n\n[" + a + "]",
		"```\n[@a]":                       "```\n[@a]",
		"    [@a]":                        "    [" + a + "]",
		"[@a, see `x[0];`]":               "[" + a + ", see `x[0];`]",
	} {
		if got, _, _ := l.Cite(in); got != want {
			t.Errorf("Cite(%q) = %q, want %q", in, got, want)
		}
	}
	const link = "(http://example.com)"
	// Every "[@a]" here is code or in link text.
	for _, in := range []string{
		"[see [@a] here]" + link,
		"![fig [@a] x](i.png)",
		"[a [b [@a] ] here]" + link,
		"[see [@a] here][ref]",
		"[see [b] [@a] here]" + link,
		"[see\n[@a]\nhere]" + link,
		"> [see\n[@a] here]" + link,
		"```\n    ```\n[@a]\n```",
		"```\n\t```\n[@a]\n```",
		"```\n- ```\n[@a]\n```",
		"- > ```\n  > [@a]\n  > ```",
		"> - ```\n>   [@a]\n>   ```",
		"- x\n\n  ```\n  [@a]\n  ```",
		"- x\nlazy\n  ```\n  [@a]\n  ```",
		"- ```\n  x\n```\n[@a]",
		"10. ```\n    [@a]\n    ```",
		"    `\n`\n  [@a]` b",
	} {
		if got, _, _ := l.Cite(in); got != in {
			t.Errorf("Cite(%q) = %q, want it unchanged", in, got)
		}
	}
	// Every "[@a]" here is prose.
	for _, in := range []string{
		"[text]" + link + " [@a]",
		"[@a] and [text]" + link,
		"a [ b [@a] c",
		"[a [b [@a] ] here]",
		"a ] b [ [@a] ] [t]" + link,
		"a ] b [@a] c](u)",
		"a [ b [@a] c\n\nd](u)",
		"- a [ [@a]\n- b](u)",
		"# a [ [@a]\nb](u)",
		"\\[ [@a] ](u)",
		"```\n```\n[@a]",
		"```\n   ```\n[@a]",
		"- ```\n     ```\n[@a]",
		"- ```\n  x\n[@a]",
		"> - ```\n[@a]",
		"    ```\n\n[@a]",
		"* * *\n    ```\n\n[@a]",
		"    `\n[@a]` b",
		"    ```\ntext [@a]\n    ```",
		"-\n\n   ```\n```\n[@a]",
		"a `\n-\n[@a] `",
	} {
		want := strings.Replace(in, "[@a]", "["+a+"]", 1)
		if got, _, _ := l.Cite(in); got != want {
			t.Errorf("Cite(%q) = %q, want %q", in, got, want)
		}
	}

	_, _, unknown := l.Cite("[@no] [@a; @no; @other x]")
	if want := []string{"no", "other"}; !slices.Equal(unknown, want) {
		t.Errorf("unknown = %q, want %q", unknown, want)
	}
}

func TestParse(t *testing.T) {
	l := parse(t, `% comment with @ sign
Free text, mail someone@example.org.
@comment{ @misc{no, title = {x}} }
@comment a line
@preamble{ "\newcommand{x}" }
@string{ j = "Journal of " # {Tests} }
@Article(k, Title = "A {"}quoted{"} one", journal = j, year = 2020, month = jan # "~1")
@misc{bare}`)
	if l.Len() != 2 {
		t.Fatalf("Len = %d, want 2", l.Len())
	}
	_, refs, _ := l.Cite("[@k]")
	want := `A "quoted" one (2020). Journal of Tests.`
	if len(refs) != 1 || refs[0].Text != want {
		t.Errorf("refs = %#v, want text %q", refs, want)
	}
}

func TestParseErrors(t *testing.T) {
	for in, line := range map[string]string{
		"@misc{a,\n title = {x}\n":                        "line 3",
		"@misc{a,\n title = {x},\n@misc{b, title={y}}":    "line 3",
		"@misc{a,\n title = {x}},\n author = {y},\n}":     "line 2",
		"@misc{a,\n title = {x}}\n author = {y},\n}":      "line 3",
		"@misc{a,\n title = {x}\n year = 2}":              "line 3",
		"\n@misc a, title = {x}}":                         "line 2",
		"@misc{a,\n title = \"x}\n":                       "line 3",
		"@misc{,\n title = {x}}":                          "line 1",
		"@misc{a, t = {x}}\n@misc{b,\n t = {{y},\n}\n":    "line 2",
		"@misc{a, t = {x}}\n\n@string{ j = {never} \n\n ": "line 3",
	} {
		_, err := Parse([]byte(in))
		if err == nil || !strings.Contains(err.Error(), line) {
			t.Errorf("Parse(%q) error = %v, want one naming %s", in, err, line)
		}
	}
}

func TestFormat(t *testing.T) {
	for in, want := range map[string]string{
		`\'a \'{a} {\'a} \c{s} \c s \'{\i} \'\i{} {\' i} {\= a} \r a`:                              "á á á ş ş í í í ā å",
		`\cs \vz \cite{x} \emph {y} \ck`:                                                           "şžx y ķ",
		`\'q Kalu\foo{}er a\\b \{c\} d---e`:                                                        "q\u0301 Kaluer ab c d—e",
		`\dj \DJ \dh{}\DH{} \th{}\TH{} \ng`:                                                        "đĐðÐ þÞ ŋ",
		`\textquoteleft{}a\textquotedblleft{}b\textquotedblright{}`:                                "‘a“b”",
		`c\textemdash{}d\textregistered{} e\texttrademark`:                                         "c—d® e™",
		"``Big'' MARFU\\textasciigrave{}AH it's":                                                   "“Big” MARFU`AH it's",
		`2009\textsuperscript{1} x\textsuperscript{+-23} 1\textsuperscript{st} \textsuperscript 4`: "2009¹ x⁺⁻²³ 1st ⁴",
		"Mu\u0308ller &amp; &lt;x&gt; &#39; R&D &sect=2 &ampx;":                                    "Müller & <x> ' R&D &sect=2 &ampx;",
	} {
		if got := decode(in); got != want {
			t.Errorf("decode(%q) = %q, want %q", in, got, want)
		}
	}
	for in, want := range map[string]string{
		"Charney, Dennis S, and Mayes, L.":  "Charney DS, Mayes L",
		"Family, Jr, Given and Mei-Lin, ~Q": "Family G, Mei-Lin Q",
		"A, B and and C, D":                 "A B, C D",
		"A, B and and and C, D":             "A B, C D",
		"{Sons, and Co}":                    "Sons, and Co",
		"others":                            "",
	} {
		if got := formatAuthors(in); got != want {
			t.Errorf("formatAuthors(%q) = %q, want %q", in, got, want)
		}
	}
	got := reference("k", map[string]string{"title": "Mail a.b@mail.example.com about @scope/pkg and pkg@1.2.3!"})
	if want := "Mail [email removed] about @scope/pkg and pkg@1.2.3! (n.d.)."; got.Text != want {
		t.Errorf("Text = %q, want %q", got.Text, want)
	}
	const doi = "https://doi.org/10.1000/x"
	for _, c := range []struct{ doi, url, want string }{
		{"", "10.1000/x", doi},
		{"", "The Book: A Subtitle", ""},
		{"", "10.5 ways", ""},
		{"10.1000/x", "10.2000/y", doi},
		{"https://doi.org/10.1000/x", "", doi},
		{"http://dx.doi.org/10.1000/x", "", doi},
		{"doi:10.1000/x", "", doi},
		{"DOI: 10.1000/x", "", doi},
	} {
		if got := reference("k", map[string]string{"doi": c.doi, "url": c.url}); got.URL != c.want {
			t.Errorf("doi %q, url %q: URL = %q, want %q", c.doi, c.url, got.URL, c.want)
		}
	}
}

// TestReal formats every entry of a real file: BIB=path go test -run Real -v.
func TestReal(t *testing.T) {
	path := os.Getenv("BIB")
	if path == "" {
		t.Skip("set BIB to a BibTeX file")
	}
	l := parse(t, read(t, path))
	t.Logf("parsed %d entries: %d distinct keys, %d of them duplicated", l.Len(), len(l.entries), len(l.duplicated))

	keys := make([]string, 0, len(l.entries))
	for k := range l.entries {
		keys = append(keys, k)
	}
	slices.Sort(keys)
	bad := regexp.MustCompile(`[{}\\]`)
	for _, k := range keys {
		r := reference(k, l.entries[k])
		if bad.MatchString(r.Text) || email.MatchString(r.Text+" "+r.URL) {
			t.Errorf("%s: %q %q", k, r.Text, r.URL)
		}
		if os.Getenv("DUMP") != "" {
			t.Logf("REF %s | %s | %s", k, r.Text, r.URL)
		}
	}
}
