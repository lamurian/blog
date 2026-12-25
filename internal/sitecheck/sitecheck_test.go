package sitecheck

import (
	"fmt"
	"maps"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

// The addresses are put together so that no source file holds one.
const at = "@"

// clean is a site with every kind of reference the check reads, and no fault.
var clean = map[string]string{
	"index.html": `<!doctype html><link rel=canonical href=https://site.test/blog/>` +
		`<link rel=stylesheet href=/blog/css/a.css><a href=/blog/>home</a><a href=/blog>home</a>` +
		`<a href="notes/a/#x%20y">a</a><a href=notes/a#old>a</a><a href=https://site.test/blog/notes/a/>a</a>` +
		`<a href=https://other.test/nowhere>b</a><a href=//other.test/x>c</a><a href="#">d</a><a href="#top">e</a>` +
		`<img src=i.png srcset="i.png 1x, data:image/png;base64,AA,BB 2x,i.png 3x"><video poster=i.png></video>` +
		`<object data=i.png></object><form action=/blog/notes/a/></form><div style="background:url('i.png')"></div>` +
		`<meta http-equiv=refresh content="0; url=https://site.test/blog/notes/a/">` +
		`<a href=lectures/c/slide/#intro>s</a><a href=lectures/c/slide/#2>s</a>` +
		`<!-- <a href=gone> --><script>var s = "<a href=gone>"</script><p>pkg@1.2.3 @scope/pkg [@key]</p>`,
	"notes/a/index.html": `<h2 id="x y">t</h2><a name=old></a><a href=../../>up</a><a href=?q=1#old>self</a>`,
	"css/a.css":          `/* url(gone) */ a{b:url(../i.png)} c{d:url(#f)} @import url(https://other.test/f.css);`,
	"i.png":              "\x89PNG\x00@",
	"lectures/c/slide/index.html": `<textarea id="source">
name: intro
[next](#last) [two](#2) ![f](assets/f.png) &lt;img src="assets/f.png"&gt;
` + "`](gone)`" + `
` + "```" + `
[x](gone)
---
` + "```" + `
---
layout: true
class: a
---
name: last
background-image: url(assets/f.png)
[back](#intro)
</textarea>`,
	"lectures/c/slide/assets/f.png": "x",
}

func run(t *testing.T, extra map[string]string, forbid string) []fault {
	t.Helper()
	files := maps.Clone(clean)
	maps.Copy(files, extra)
	dir := t.TempDir()
	for name, content := range files {
		p := filepath.Join(dir, filepath.FromSlash(name))
		if err := os.MkdirAll(filepath.Dir(p), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(p, []byte(content), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	faults, err := check(dir, "/blog/", newMatcher(forbid))
	if err != nil {
		t.Fatal(err)
	}
	return faults
}

func TestClean(t *testing.T) {
	if faults := run(t, nil, "no such thing\n\n"); len(faults) != 0 {
		t.Fatalf("faults in a clean site:\n%s", report(faults, nil))
	}
}

func TestPlantedFaults(t *testing.T) {
	mail := "someone" + at + "example.org"
	for _, tc := range []struct{ name, file, content, rule string }{
		{"href", "p.html", `<a href=gone/>x</a>`, ruleLink},
		{"src", "p.html", `<img src="/blog/gone.png">`, ruleLink},
		{"srcset", "p.html", `<img srcset="i.png 1x, gone.png 2x">`, ruleLink},
		{"poster", "p.html", `<video poster=gone.png>`, ruleLink},
		{"data", "p.html", `<object data=gone.svg>`, ruleLink},
		{"action", "p.html", `<form action=gone>`, ruleLink},
		{"refresh", "p.html", `<meta http-equiv="refresh" content="0;URL='gone/'">`, ruleLink},
		{"own host", "p.html", `<a href=https://site.test/blog/gone/>x</a>`, ruleLink},
		{"style element", "p.html", `<style>a{b:url(gone.png)}</style>`, ruleLink},
		{"style sheet", "p.css", `a{b:url("gone.woff2")}`, ruleLink},
		{"anchor", "p.html", `<a href=notes/a/#gone>x</a>`, ruleAnchor},
		{"own anchor", "p.html", `<a href=#gone>x</a>`, ruleAnchor},
		{"slide number", "p.html", `<a href=lectures/c/slide/#3>x</a>`, ruleAnchor},
		{"deck link", "lectures/d/slide/index.html", "<textarea id=source>\n![x](gone(1).png)\n</textarea>", ruleLink},
		{"deck anchor", "lectures/d/slide/index.html", "<textarea id=source>\n[x](#gone)\n</textarea>", ruleAnchor},
		{"root path", "p.html", `<a href=/notes/a/>x</a>`, ruleEscape},
		{"above base", "p.html", `<a href=../x>x</a>`, ruleEscape},
		{"own host outside base", "p.html", `<a href=https://site.test/notes/>x</a>`, ruleEscape},
		{"email", "p.html", "<p>" + mail, ruleEmail},
		{"email as entities", "p.html", "<p>someone&#64;example&period;org", ruleEmail},
		{"email split by tags", "p.html", "<p>someone<span>" + at + "</span><!-- -->example.org", ruleEmail},
		{"email in attribute", "p.html", `<p title="` + mail + `">`, ruleEmail},
		{"email in comment", "p.html", "<!-- " + mail + " -->", ruleEmail},
		{"email as mailto text", "p.html", `<a href="mailto:` + mail + `">` + mail + `</a>`, ruleEmail},
		{"email in JSON", "p.json", `{"a":"someone\u0040example.org"}`, ruleEmail},
		{"email in XML", "p.xml", `<a>someone&#x40;example.org</a>`, ruleEmail},
		{"email in text", "p.txt", "write to " + mail + ".\n", ruleEmail},
		{"email that looks like a version", "p.txt", "pkg" + at + "1.0.0-beta.next", ruleEmail},
		{"forbidden text", "p.html", "<p>The Hidden\n<em>Ledger</em>", ruleForbid},
		{"forbidden quote", "p.html", "<p>Someone’s diary", ruleForbid},
		{"forbidden in JSON", "p.json", `["hidden-ledger"]`, ruleForbid},
		{"forbidden path", "notes/hidden-ledger/index.html", "<p>", ruleForbid},
		{"forbidden encoded", "p.html", `<a href=https://other.test/hidden%2Dledger>x</a>`, ruleForbid},
	} {
		t.Run(tc.name, func(t *testing.T) {
			faults := run(t, map[string]string{tc.file: tc.content}, "hidden ledger\n\nhidden-ledger\nsomeone's diary\n")
			if len(faults) != 1 || faults[0].rule != tc.rule || faults[0].file != tc.file {
				t.Fatalf("want one %q in %s, got %q", tc.rule, tc.file, faults)
			}
		})
	}
}

func TestMailtoDestinationIsAllowed(t *testing.T) {
	page := `<a href="mailto:someone` + at + `example.org">write</a>`
	if faults := run(t, map[string]string{"p.html": page}, ""); len(faults) != 0 {
		t.Fatalf("got %q", faults)
	}
}

func TestReport(t *testing.T) {
	const list = "\nHidden-Ledger\n"
	forbid := newMatcher(list)
	var links strings.Builder
	for i := range maxListed + 5 {
		fmt.Fprintf(&links, "<a href=gone%02d>x</a>", i)
	}
	faults := run(t, map[string]string{
		"p.html": links.String(),
		"notes/hidden-ledger/index.html": `<a href="/blog/notes/HIDDEN%2DLEDGER/x">x</a>` +
			"<p>someone" + at + "example.org",
		"lectures/d/slide/index.html": `<a href=gone>x</a>`,
	}, list)
	got := report(faults, forbid)
	if strings.Contains(strings.ToLower(got), "ledger") || strings.Contains(got, "someone") {
		t.Fatalf("the report shows what it must hide:\n%s", got)
	}
	for _, want := range []string{
		"== Site ==", "SITE_FORBID line 2", "notes/[line 2]/index.html", "s***@***.org",
		"broken internal link: 56", "and 6 more", "== Lecture decks ==\nbroken internal link: 1\n",
	} {
		if !strings.Contains(got, want) {
			t.Errorf("no %q in:\n%s", want, got)
		}
	}
	if n := strings.Count(got, "p.html: gone"); n != maxListed-1 {
		t.Errorf("%d links listed:\n%s", n, got)
	}
}
