package cv

import (
	"regexp"
	"slices"
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/lamurian/blog/internal/text"
)

const phoneRemoved = "[phone removed]"

var (
	// A date such as 01/02/2020 or 01/2019 is never part of a phone number.
	date = regexp.MustCompile(`\b(?:[0-9]{1,2}[/.-]){1,2}(?:19|20)[0-9]{2}\b`)
	// The words that announce a phone number, and those that announce an
	// identifier. The first group of each is the word.
	phoneLabel = regexp.MustCompile(`(?i)(phone|telp|tel|mobile|hp|whatsapp|wa)[\p{Zs}\t.:]*`)
	idLabel    = regexp.MustCompile(`(?i)\b(?:pmid|pmcid|isbn(?:-1[03])?|e?issn|doi|orcid|arxiv)[\p{Zs}\t.:#]*$`)
)

// What counts as a phone number. Separators are up to three characters between
// two digits, each a Unicode space, tab, hyphen or dash, ".", "/", "(" or ")".
//   - International: "+" or "00", then 8 to 15 digits. No country code starts
//     with 0, and after 001 (North America) there are always 11 digits, so
//     "001 2020 2021" is not a number.
//   - Local: starts with 0 and a non-zero digit, 9 to 13 digits in all.
//   - Labelled: 7 to 15 digits after phone, tel, telp, mobile, hp, wa or
//     whatsapp as a whole word, with optional ".", ":" and spaces between.
//
// A number without "+" or a label must not be part of a longer run of letters,
// digits, ".", "/" or "-", so that DOIs, ORCIDs, ISSNs and URLs stay, and must
// not follow the label of an identifier (PMID, ISBN, ...). Dates stay.
func redactPhones(s string) string {
	dates := date.FindAllStringIndex(s, -1)
	labelled := map[int]bool{} // where a number after a label starts
	for _, m := range phoneLabel.FindAllStringSubmatchIndex(s, -1) {
		if !wordBefore(s[:m[0]]) && !wordAfter(s[m[3]:]) {
			i := m[1]
			if i < len(s) && s[i] == '(' {
				i++
			}
			labelled[i] = true
		}
	}

	var b strings.Builder
	done := 0
	for i := 0; i < len(s); i++ {
		if i < done {
			continue
		}
		start, end := i, 0
		// number sets end to that of the longest number at from.
		number := func(from, low, high int, ends func(rest string) bool) {
			end = max(end, digits(s, from, low, high, func(to int) bool {
				overlaps := slices.ContainsFunc(dates, func(d []int) bool { return start < d[1] && d[0] < to })
				return !overlaps && ends(s[to:])
			}))
		}
		alone := !runBefore(s[:i]) && !idLabel.MatchString(s[:i])
		switch {
		case s[i] == '+':
			number(skip(s, i+1), 8, 15, noDigit)
		case alone && strings.HasPrefix(s[i:], "00"):
			switch k := skip(s, i+2); {
			case k >= len(s) || s[k] == '0':
			case s[k] == '1':
				number(k, 11, 11, noDigit)
			default:
				number(k, 8, 15, noDigit)
			}
		case alone && s[i] == '0':
			if k := skip(s, i+1); k < len(s) && s[k] != '0' {
				number(i, 9, 13, func(rest string) bool { return !runAfter(rest) })
			}
		}
		if labelled[i] {
			number(i, 7, 15, noDigit)
		}
		if end == 0 {
			continue
		}
		if start > done && s[start] == '0' && s[start-1] == '(' {
			start-- // (021) 345-6789
		}
		b.WriteString(s[done:start] + phoneRemoved)
		done = end
	}
	b.WriteString(s[done:])
	return b.String()
}

// digits returns the end of the longest number of low to high digits that
// starts at s[i] and that ends accepts, or 0.
func digits(s string, i, low, high int, ends func(to int) bool) (end int) {
	for n := 1; n <= high && i < len(s) && isDigit(s[i]); n++ {
		i++
		if n >= low && ends(i) {
			end = i
		}
		if k := skip(s, i); k < len(s) && isDigit(s[k]) {
			i = k
		}
	}
	return end
}

// skip returns the position after at most three separators at s[i].
func skip(s string, i int) int {
	for n := 0; n < 3 && i < len(s); n++ {
		r, size := utf8.DecodeRuneInString(s[i:])
		if !unicode.Is(unicode.Zs, r) && !strings.ContainsRune("\t-./()\u2010\u2011\u2012\u2013\u2014\u2015\u2212", r) {
			break
		}
		i += size
	}
	return i
}

func isDigit(c byte) bool { return c >= '0' && c <= '9' }

func isWord(r rune) bool { return unicode.IsLetter(r) || unicode.IsDigit(r) }

func wordBefore(s string) bool {
	r, _ := utf8.DecodeLastRuneInString(s)
	return isWord(r)
}

func wordAfter(s string) bool {
	r, _ := utf8.DecodeRuneInString(s)
	return isWord(r)
}

func noDigit(rest string) bool { return rest == "" || !isDigit(rest[0]) }

// runBefore and runAfter report whether a number is part of a longer run. A
// ".", "/" or "-" counts only if a letter or digit is beyond it, so that the
// full stop of a sentence does not.
func runBefore(s string) bool {
	if t := strings.TrimRight(s, "./-"); t != s {
		return wordBefore(t)
	}
	return wordBefore(s)
}

func runAfter(s string) bool { return wordAfter(strings.TrimLeft(s, "./-")) }

func redact(s string) string { return redactPhones(text.Redact(s)) }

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
