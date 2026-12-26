package cv

import (
	"errors"
	"fmt"
	"regexp"
	"slices"
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/lamurian/blog/internal/text"
)

// markdownHeading is a Markdown heading: one to six "#", then a space or the end.
var markdownHeading = regexp.MustCompile(`^#{1,6}([ \t]|$)`)

// line is one non-blank piece of text and the number of the line it starts on.
type line struct {
	n    int
	text string
}

// draft is an entry whose lines are not yet assigned to fields.
type draft struct {
	title   line
	meta    []line
	bullets []line
}

// clean turns tabs into spaces and drops all other control characters; the CV
// page uses U+001A as a placeholder.
func clean(s string) string {
	return strings.Map(func(r rune) rune {
		switch {
		case r == '\t':
			return ' '
		case unicode.IsControl(r):
			return -1
		}
		return r
	}, s)
}

// collapseRange returns a date range whose two ends are the same, such as
// "2011 - 2011", as that one end. The dash is a hyphen or an en dash, spaced or
// not. Any other date is returned as it is.
func collapseRange(date string) string {
	for i, r := range date {
		if r != '-' && r != '\u2013' {
			continue
		}
		start := strings.Fields(date[:i])
		if len(start) > 0 && slices.Equal(start, strings.Fields(date[i+utf8.RuneLen(r):])) {
			return strings.TrimSpace(date[:i])
		}
	}
	return date
}

// scrub removes email addresses from a field and reports whether it did. A
// field in which one shows only once the marks are gone (a**@**b.org) loses its
// marks.
func scrub(s string) (string, bool) {
	out := text.Redact(s)
	if p := plain(out); text.Redact(p) != p {
		out = text.Redact(p)
	}
	return out, out != s
}

// parse reads one history file. It also returns the number of fields from which
// an email address was removed. Errors start with the line.
func parse(id string, src []byte) (section, int, error) {
	sec := section{ID: id, Entries: []entry{}}
	heading, drafts, err := split(src)
	if err != nil {
		return sec, 0, err
	}

	removed := 0
	var fieldErr error
	field := func(l line) string {
		if fieldErr == nil && strings.Contains(codeSpan.ReplaceAllString(l.text, ""), "`") {
			fieldErr = fmt.Errorf("line %d: unpaired or doubled backtick", l.n)
		}
		s, changed := scrub(l.text)
		if changed {
			removed++
		}
		return s
	}

	sec.Title = field(heading)
	works := id == "publication" || id == "presentation"
	for _, d := range drafts {
		e := entry{Title: field(d.title), Bullets: []string{}}
		var into []*string
		switch {
		case works:
			into = []*string{&e.Venue, &e.Authors, &e.Date}
		case len(d.meta) == 2:
			into = []*string{&e.Org, &e.Date}
		default:
			into = []*string{&e.Org, &e.Location, &e.Date}
		}
		if len(d.meta) > len(into) {
			return sec, 0, fmt.Errorf("line %d: entry has more lines than the schema allows", d.meta[len(into)].n)
		}
		if len(d.meta) < len(into) {
			return sec, 0, fmt.Errorf("line %d: entry has too few lines", d.title.n)
		}
		for i, l := range d.meta {
			if l.text != "N/A" {
				*into[i] = field(l)
			}
		}
		e.Date = collapseRange(e.Date)
		for _, b := range d.bullets {
			e.Bullets = append(e.Bullets, field(b))
		}
		sec.Entries = append(sec.Entries, e)
	}
	return sec, removed, fieldErr
}

// split sorts the lines of a file into its heading and entries.
func split(src []byte) (heading line, drafts []*draft, err error) {
	if !utf8.Valid(src) {
		return heading, nil, errors.New("file is not UTF-8")
	}
	s := strings.TrimPrefix(string(src), "\ufeff")
	s = strings.ReplaceAll(strings.ReplaceAll(s, "\r\n", "\n"), "\r", "\n")

	var cur *draft
	for i, raw := range strings.Split(s, "\n") {
		n := i + 1
		text := strings.TrimRightFunc(clean(raw), unicode.IsSpace)
		if text == "" {
			continue
		}
		fail := func(msg string) (line, []*draft, error) {
			return line{}, nil, fmt.Errorf("line %d: %s", n, msg)
		}
		first, _ := utf8.DecodeRuneInString(text)
		title, isEntry := strings.CutPrefix(text, "### ")
		name, isHeading := strings.CutPrefix(text, "## ")
		bullet, isBullet := strings.CutPrefix(text, "- ")
		switch {
		case unicode.IsSpace(first):
			if markdownHeading.MatchString(strings.TrimSpace(text)) {
				return fail("indented heading")
			}
			if cur == nil || len(cur.bullets) == 0 {
				return fail("indented line does not continue a bullet")
			}
			cur.bullets[len(cur.bullets)-1].text += " " + strings.TrimSpace(text)
		case isHeading:
			if heading.n != 0 {
				return fail("second ## heading")
			}
			heading = line{n, strings.TrimSpace(name)}
		case heading.n == 0:
			return fail("text before the ## heading")
		case isEntry:
			cur = &draft{title: line{n, strings.TrimSpace(title)}}
			drafts = append(drafts, cur)
		case strings.HasPrefix(text, "#"):
			return fail("unexpected heading")
		case isBullet:
			if cur == nil {
				return fail("bullet before any entry")
			}
			cur.bullets = append(cur.bullets, line{n, strings.TrimSpace(bullet)})
		case text == "-" || strings.HasPrefix(text, "* ") || strings.HasPrefix(text, "+ "):
			return fail(`a bullet is "- " and text`)
		case cur == nil:
			return fail("text before the first ### entry")
		case len(cur.bullets) > 0:
			return fail("text after the bullets")
		default:
			cur.meta = append(cur.meta, line{n, text})
		}
	}
	if heading.n == 0 {
		return heading, nil, errors.New("no ## heading")
	}
	return heading, drafts, nil
}
