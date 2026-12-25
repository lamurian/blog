package text

import (
	"regexp"
	"strings"
)

// Removed replaces every email address.
const Removed = "[email removed]"

// The pattern is wider than the one of the integration check
// ([A-Za-z0-9._%+-]+@[A-Za-z0-9-]+\.[A-Za-z]{2,}), so that nothing matching
// that one survives. The local part also takes non-ASCII letters, inner
// apostrophes and Markdown escapes (first\_last).
var (
	email = regexp.MustCompile(`(?:(?:[\p{L}\p{M}\p{N}._%+-]|\\[._+-])+')*(?:[\p{L}\p{M}\p{N}._%+-]|\\[._+-])+` +
		`@(?:[\p{L}\p{M}\p{N}-]+\.)+\p{L}[\p{L}\p{M}]+[\p{L}\p{M}\p{N}-]*`)
	// A domain that starts like a version number: pkg@1.0.0-beta.next.
	version = regexp.MustCompile(`@v?[0-9]+\.[0-9]+\.[^@]*$`)
)

// Redact replaces each email address in s with Removed. SSH remotes such as
// git at github.com are replaced too: they are not personal, but the
// built site may hold nothing that looks like an address. Citations ([@key]),
// scoped packages (@scope/pkg) and versions (pkg@1.2.3) are not addresses.
func Redact(s string) string {
	var b strings.Builder
	for {
		m := email.FindStringIndex(s)
		if m == nil {
			b.WriteString(s)
			return b.String()
		}
		end, repl := m[1], Removed
		if version.MatchString(s[m[0]:end]) {
			// Keep it, and resume after the "@" in case an address follows.
			end = m[0] + strings.IndexByte(s[m[0]:end], '@') + 1
			repl = s[m[0]:end]
		}
		b.WriteString(s[:m[0]])
		b.WriteString(repl)
		s = s[end:]
	}
}
