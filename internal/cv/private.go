package cv

import (
	"regexp"

	"github.com/lamurian/blog/internal/text"
)

const phoneRemoved = "[phone removed]"

// phone finds numbers with a country code (+62 ..., 0062 ...), local numbers
// with a leading zero (0812-3456-7890, (021) 345-6789) and the 3-3-4 form. It
// is a heuristic that leaves years, date ranges, DOIs, ORCIDs, ISSNs and
// journal volumes and pages alone. The first group is the text before a number
// without "+".
var phone = regexp.MustCompile(`\+[1-9](?:[ .()-]{0,2}[0-9]){7,14}` +
	`|(^|[^0-9./-]|[^0-9]\.)` +
	`(?:(?:00[1-9](?:[ .()-]{0,2}[0-9]){7,14}` +
	`|(?:\(0[0-9]{1,3}\)|0[1-9][0-9]{1,2})[ .-]?[0-9]{3,4}[ .-]?[0-9]{3,5}` +
	`|(?:\([0-9]{3}\)[ .-]?|[0-9]{3}[ .-])[0-9]{3}[ .-][0-9]{4})\b)`)

func redact(s string) string {
	return phone.ReplaceAllString(text.Redact(s), "${1}"+phoneRemoved)
}

// scrub removes email addresses and phone numbers from a field and reports
// whether it did. A field in which one shows only once the marks are gone
// (a**@**b.org) loses its marks.
func scrub(s string) (string, bool) {
	out := redact(s)
	if p := plain(out); redact(p) != p {
		out = redact(p)
	}
	return out, out != s
}
