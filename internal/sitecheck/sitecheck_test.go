package sitecheck

import (
	"fmt"
	"maps"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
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
		{"email escaped twice", "p.html", "<p>someone&amp;#64;example.org", ruleEmail},
		{"email with a dot escaped twice", "p.html", "<p>someone" + at + "example&amp;#46;org", ruleEmail},
		{"email in URL", "p.html", `<a href=https://other.test/?to=someone%40example.org>x</a>`, ruleEmail},
		{"email in text URL", "p.txt", "https://other.test/?to=someone%40example.org", ruleEmail},
		{"email in file name", "someone" + at + "example.org.bin", "\x00", ruleEmail},
		{"email in HTML with NUL", "p.html", "<p>\x00" + mail, ruleEmail},
		{"email in UTF-16 text", "p.txt", utf16le(mail), ruleEmail},
		{"link after self-closing title", "p.html", `<svg><title/></svg><a href=gone>x</a>`, ruleLink},
		{"own host in capitals", "p.html", `<a href=https://SITE.test/blog/gone>x</a>`, ruleLink},
		{"forbidden in mailto", "p.html", `<a href="mailto:?subject=hidden%20ledger">x</a>`, ruleForbid},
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

func utf16le(s string) string {
	var b strings.Builder
	for _, r := range s {
		b.WriteRune(r)
		b.WriteByte(0)
	}
	return b.String()
}

func TestNoCanonicalLink(t *testing.T) {
	dir := t.TempDir()
	if err := os.WriteFile(filepath.Join(dir, "index.html"), []byte("<p>x"), 0o644); err != nil {
		t.Fatal(err)
	}
	if _, err := check(dir, "/", nil); err == nil || !strings.Contains(err.Error(), "canonical") {
		t.Fatalf("got %v", err)
	}
}

// FuzzMask checks that every address the pattern accepts can be masked, and
// that the mask keeps no more than the first character and the last label.
func FuzzMask(f *testing.F) {
	for _, s := range []string{
		"a" + at + "example.org", "a" + at + "example&#46;org", "a.b" + at + "x&period;org",
		"a&#64;example.org", "a&commat;b&#x2e;org", `a\` + at + `b\.org`, "&#46;a" + at + "b.org",
		"o'brien" + at + "b.co", "é" + at + "ü.de",
	} {
		if !address.MatchString(s) {
			f.Fatalf("seed %q is not an address", s)
		}
		f.Add(s)
	}
	f.Fuzz(func(t *testing.T, s string) {
		for _, m := range address.FindAllString(s, -1) {
			got := mask(m)
			_, tail, _ := strings.Cut(got, "***@***")
			if strings.ContainsAny(tail, "@&;") {
				t.Errorf("mask(%q) = %q", m, got)
			}
		}
	})
}

// TestTypesetByHugo renders Markdown with Hugo and expects every string to be
// found in what comes out.
func TestTypesetByHugo(t *testing.T) {
	hugo, err := exec.LookPath("hugo")
	if err != nil {
		t.Skip("hugo is not installed")
	}
	cases := []struct{ forbidden, markdown string }{
		{"alpha -- beta", "alpha -- beta"},
		{"gamma --- delta", "gamma --- delta"},
		{"wait... what", "wait... what"},
		{"epsilon – zeta", "epsilon -- zeta"},
		{"eta - theta", "eta -- theta"},
		{"iota—kappa", "iota---kappa"},
		{"cafe\u0301 ledger", "caf\u00e9 ledger"},   // decomposed in the list
		{"na\u00efve plan", "nai\u0308ve plan"},     // decomposed in the page
		{"secret draft", "sec\u00adret draft"},      // soft hyphen
		{"hidden file", "hid&#8203;den fi\u2060le"}, // zero-width characters
		{"blue book", "blue&nbsp;book"},             // no-break space
		{"green book", "green\u2009\u3000book"},     // other spaces
		{`ann's "red" file`, `Ann's "red" file`},    // curly quotes
		{"<<omega>>", "<<omega>>"},                  // angle quotes
		{"'quoted' -- and... more", "'quoted' -- and... more"},
	}
	dir := t.TempDir()
	list, body := "", ""
	for _, c := range cases {
		list += c.forbidden + "\n"
		body += c.markdown + "\n\n"
	}
	for name, content := range map[string]string{
		"hugo.toml":         "baseURL = 'https://site.test/'\ndisableKinds = ['taxonomy', 'term', 'rss', 'sitemap']\n",
		"layouts/home.html": `<link rel="canonical" href="{{ .Permalink }}">{{ .Content }}`,
		"content/_index.md": body,
	} {
		p := filepath.Join(dir, name)
		if err := os.MkdirAll(filepath.Dir(p), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(p, []byte(content), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	public := filepath.Join(dir, "public")
	if out, err := exec.Command(hugo, "--source", dir, "--destination", public).CombinedOutput(); err != nil {
		t.Fatalf("hugo: %v\n%s", err, out)
	}
	rendered, err := os.ReadFile(filepath.Join(public, "index.html"))
	if err != nil {
		t.Fatal(err)
	}
	for _, want := range []string{"&ndash;", "&mdash;", "&hellip;", "&rsquo;", "&ldquo;", "&laquo;"} {
		if !strings.Contains(string(rendered), want) {
			t.Fatalf("Hugo did not typeset %s:\n%s", want, rendered)
		}
	}
	faults, err := check(public, "/", newMatcher(list))
	if err != nil {
		t.Fatal(err)
	}
	for i, c := range cases {
		if !slices.Contains(faults, fault{ruleForbid, "index.html", fmt.Sprintf("SITE_FORBID line %d", i+1)}) {
			t.Errorf("%q not found as rendered from %q", c.forbidden, c.markdown)
		}
	}
}

func TestReportMasksAddressesInPaths(t *testing.T) {
	mail := "someone" + at + "example.org"
	got := report(run(t, map[string]string{mail + "/p.html": `<a href=gone?to=someone%40example.org>x</a>`}, ""), nil)
	if strings.Contains(got, "someone") || !strings.Contains(got, "s***@***") {
		t.Fatalf("the report shows an address:\n%s", got)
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
