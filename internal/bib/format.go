package bib

import (
	"regexp"
	"strings"
	"unicode"
)

// Reference is one entry of a note's reference list.
type Reference struct {
	Key, Text, URL string
}

// email matches an address, but not @scope/pkg or pkg@1.2.3.
var email = regexp.MustCompile(`[\p{L}\p{N}._%+-]+@[\p{L}\p{N}-]+(\.[\p{L}\p{N}-]+)*\.\p{L}{2,}`)

var (
	webURL    = regexp.MustCompile(`(?i)^https?://`)
	bareDOI   = regexp.MustCompile(`^10\.[0-9]+/`)
	doiPrefix = regexp.MustCompile(`(?i)^(https?://(dx\.)?doi\.org/|doi:\s*)`)
)

func redact(s string) string { return email.ReplaceAllString(s, "[email removed]") }

func reference(key string, fields map[string]string) Reference {
	title := decode(fields["title"])
	authors := formatAuthors(fields["author"])
	year := decode(fields["year"])
	if year == "" {
		year = "n.d."
	}
	var parts []string
	if authors != "" {
		parts = append(parts, sentence(authors+" ("+year+")"), sentence(title))
	} else {
		parts = append(parts, sentence(strings.TrimSpace(title+" ("+year+")")))
	}
	container := decode(fields["journal"])
	if container == "" {
		container = decode(fields["booktitle"])
	}
	parts = append(parts, sentence(container))

	plain := func(name string) string {
		return strings.TrimSpace(urlEscapes.Replace(unentity(fields[name])))
	}
	url := plain("url")
	doi := doiPrefix.ReplaceAllString(plain("doi"), "")
	if doi == "" && bareDOI.MatchString(url) {
		doi = url
	}
	switch {
	case doi != "":
		url = "https://doi.org/" + doi
	case !webURL.MatchString(url): // a title, say, would be a broken relative link
		url = ""
	}
	text := strings.Join(strings.Fields(strings.Join(parts, " ")), " ")
	return Reference{Key: key, Text: redact(text), URL: redact(url)}
}

// sentence ends a non-empty s with a period unless it already ends one.
func sentence(s string) string {
	if s == "" || strings.ContainsAny(s[len(s)-1:], ".?!") {
		return s
	}
	return s + "."
}

// splitOutside splits s at the matches of sep that are outside braces.
func splitOutside(s string, sep *regexp.Regexp) []string {
	var parts []string
	depth, scanned, start := 0, 0, 0
	for _, m := range sep.FindAllStringIndex(s, -1) {
		if m[0] < start {
			continue
		}
		depth += strings.Count(s[scanned:m[0]], "{") - strings.Count(s[scanned:m[0]], "}")
		scanned = m[0]
		if depth == 0 {
			parts = append(parts, s[start:m[0]])
			start = m[1]
		}
	}
	return append(parts, s[start:])
}

var (
	// A repeated "and", as in "a and and b", separates only once.
	andSep   = regexp.MustCompile(`(?:\s+and)+\s+`)
	commaSep = regexp.MustCompile(`,`)
)

func formatAuthors(field string) string {
	var names []string
	more := false
	list := splitOutside(strings.TrimSpace(unentity(field)), andSep)
	for i, raw := range list {
		raw = strings.TrimSpace(raw)
		if raw == "others" && i == len(list)-1 {
			more = true
			continue
		}
		if name := formatName(raw); name != "" {
			names = append(names, name)
		}
	}
	if len(names) > 3 {
		names, more = names[:3], true
	}
	if more && len(names) > 0 {
		names = append(names, "et al.")
	}
	return strings.Join(names, ", ")
}

func formatName(raw string) string {
	// A trailing comma is a typing slip, not an empty given name.
	raw = strings.TrimRight(raw, ", ")
	if strings.HasPrefix(raw, "{") && closing(raw, 0) == len(raw)-1 {
		return decode(raw)
	}
	parts := splitOutside(raw, commaSep)
	if len(parts) == 1 {
		return decode(raw)
	}
	// "Family, Jr, Given" drops the middle part.
	name := decode(parts[0])
	if in := initials(decode(parts[len(parts)-1])); in != "" {
		name += " " + in
	}
	return name
}

// initials takes the first letter of each part of the given names.
func initials(given string) string {
	var b strings.Builder
	want := true
	for _, r := range given {
		switch {
		case unicode.IsSpace(r) || r == '-' || r == '.' || r == '–':
			want = true
		case want && unicode.IsLetter(r):
			b.WriteRune(r)
			want = false
		}
	}
	return b.String()
}
