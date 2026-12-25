package text

import (
	"regexp"
	"strings"
)

// Removed replaces every email address.
const Removed = "[email removed]"

// "@" and "." as they may be written and still show on the page as themselves:
// plain, behind Markdown backslashes, or as an HTML entity.
const (
	at  = `(?:\\*@|&#0*64;|&#[xX]0*40;|&commat;)`
	dot = `(?:\\*\.|&#0*46;|&#[xX]0*2[eE];|&period;)`
)

// The pattern is wider than the one of the integration check
// ([A-Za-z0-9._%+-]+@[A-Za-z0-9-]+\.[A-Za-z]{2,}), so that nothing matching
// that one survives. The local part also takes non-ASCII letters, inner
// apostrophes and escapes (first\_last).
var (
	atom  = `(?:[\p{L}\p{M}\p{N}_%+-]|\\+[_%+-]|` + dot + `)+`
	label = `(?:[\p{L}\p{M}\p{N}-]|\\+-)+`
	email = regexp.MustCompile(`(?:` + atom + `')*` + atom + `(` + at + `)` +
		`(?:` + label + dot + `)+\p{L}[\p{L}\p{M}]+[\p{L}\p{M}\p{N}-]*`)
	// A domain that starts like a version number: pkg@1.0.0-beta.next.
	version = regexp.MustCompile(`^v?[0-9]+\.[0-9]+\.`)
)

// Redact replaces each email address in s with Removed. SSH remotes such as
// git at github.com are replaced too: they are not personal, but the
// built site may hold nothing that looks like an address. Citations ([@key]),
// scoped packages (@scope/pkg) and versions (pkg@1.2.3) are not addresses.
func Redact(s string) string {
	var b strings.Builder
	for {
		m := email.FindStringSubmatchIndex(s)
		if m == nil {
			b.WriteString(s)
			return b.String()
		}
		end, repl := m[1], Removed
		if version.MatchString(s[m[3]:end]) {
			// Keep it, and resume after the "@" in case an address follows.
			end = m[3]
			repl = s[m[0]:end]
		}
		b.WriteString(s[:m[0]])
		b.WriteString(repl)
		s = s[end:]
	}
}
