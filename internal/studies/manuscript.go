package studies

import (
	"errors"
	"fmt"
	"io/fs"
	"path"
	"path/filepath"
	"slices"
	"strings"
	"time"

	"github.com/goccy/go-yaml"

	"github.com/lamurian/blog/internal/mathconv"
	"github.com/lamurian/blog/internal/pipeline"
	"github.com/lamurian/blog/internal/text"
)

// checkout is one repository at one ref.
type checkout struct {
	repo, ref, dir string
	manuscripts    []entry // in opendraft.yml order
}

type entry struct{ id, path string }

// fail names the repository and file of err. Paths come from the repository,
// so they are redacted like every message.
func (c *checkout) fail(file string, err error) error {
	return &pipeline.FileError{
		Repo: c.repo,
		File: text.Redact(file),
		Err:  fmt.Errorf("at %s: %s", c.ref, text.Redact(err.Error())),
	}
}

// load reads and parses a YAML file of the checkout.
func (c *checkout) load(file string) (any, error) {
	data, err := readFile(c.dir, file)
	if err != nil {
		return nil, err
	}
	return parseYAML(data)
}

// index reads opendraft.yml.
func (c *checkout) index() error {
	const file = "opendraft.yml"
	doc, err := c.load(file)
	if err != nil {
		return c.fail(file, err)
	}
	seen := map[string]bool{}
	for _, m := range list(get(doc, "manuscripts")) {
		e := entry{id: scalar(get(m, "id")), path: scalar(get(m, "path"))}
		switch {
		case e.id == "":
			return c.fail(file, errors.New("a manuscript has no id"))
		case seen[e.id]:
			return c.fail(file, fmt.Errorf("manuscript %q is listed twice", e.id))
		case !filepath.IsLocal(e.path) || slices.Contains(strings.Split(e.path, "/"), ".."):
			return c.fail(file, fmt.Errorf("manuscript %q: path must be relative, inside the repository and without \"..\"", e.id))
		}
		seen[e.id] = true
		c.manuscripts = append(c.manuscripts, e)
	}
	if len(c.manuscripts) == 0 {
		return c.fail(file, errors.New("no manuscripts"))
	}
	return nil
}

// frontmatter reads _frontmatter.yml, which must have a title.
func (c *checkout) frontmatter(e entry) (doc any, title string, err error) {
	file := path.Join(e.path, "_frontmatter.yml")
	doc, err = c.load(file)
	if err != nil {
		return nil, "", c.fail(file, err)
	}
	if title = text.Redact(oneLine(get(doc, "title"))); title == "" {
		return nil, "", c.fail(file, errors.New("no title"))
	}
	return doc, title, nil
}

// manuscript holds what the site shows of one manuscript.
type manuscript struct {
	title, date, license, venue, doi, abstract string
	tags, highlights                           []string
	authors                                    [][]text.Field
}

// read reads the files of one manuscript. warn gets what the owner should fix
// without stopping the sync.
func (c *checkout) read(id string, warn func(string)) (*manuscript, error) {
	i := slices.IndexFunc(c.manuscripts, func(e entry) bool { return e.id == id })
	if i < 0 {
		return nil, c.fail("opendraft.yml", fmt.Errorf("unknown manuscript %q", id))
	}
	e := c.manuscripts[i]
	front, title, err := c.frontmatter(e)
	if err != nil {
		return nil, err
	}
	m := &manuscript{title: title}
	file := path.Join(e.path, "_frontmatter.yml")

	// Anything but a clear "no" counts as a draft.
	if m, ok := front.(yaml.MapSlice); ok {
		for _, item := range m {
			v := strings.ToLower(scalar(item.Value))
			if item.Key == "draft" && v != "false" && v != "no" && v != "off" {
				return nil, c.fail(file, fmt.Errorf("manuscript %q is a draft (draft is not false)", id))
			}
		}
	}
	if m.date, err = date(get(front, "date")); err != nil {
		return nil, c.fail(file, err)
	}
	license := get(front, "license")
	if _, ok := license.(yaml.MapSlice); ok {
		if license = get(license, "text"); license == nil {
			license = get(get(front, "license"), "type")
		}
	}
	m.license = text.Redact(oneLine(license))
	citation := get(front, "citation")
	m.venue = text.Redact(oneLine(get(citation, "container-title")))
	m.doi = text.Redact(scalar(get(citation, "doi")))
	m.tags = tags(get(front, "keywords"), func() {
		warn(fmt.Sprintf("manuscript %q: dropped a keyword longer than 255 bytes", id))
	})

	file = path.Join(e.path, "_author.yml")
	doc, err := c.load(file)
	if err == nil {
		m.authors, err = authors(doc)
	}
	if err != nil {
		return nil, c.fail(file, err)
	}

	file = path.Join(e.path, "_abstract.yml")
	doc, err = c.load(file)
	if err != nil {
		return nil, c.fail(file, err)
	}
	abstract, _ := get(doc, "abstract").(string)
	abstract = strings.ReplaceAll(strings.ReplaceAll(abstract, "\r\n", "\n"), "\r", "\n")
	abstract = strings.TrimRight(abstract, " \t\n")
	if abstract == "" {
		return nil, c.fail(file, errors.New("no abstract text"))
	}
	if _, math := mathconv.Convert(abstract); math {
		warn(fmt.Sprintf("manuscript %q: the abstract holds math delimiters, which a research page does not typeset", id))
	}
	m.abstract = text.EscapeShortcodes(text.Redact(abstract)) + "\n"

	file = path.Join(e.path, "_journal.yml")
	doc, err = c.load(file)
	if err != nil && !errors.Is(err, fs.ErrNotExist) {
		return nil, c.fail(file, err)
	}
	m.highlights = highlights(doc)
	return m, nil
}

// date accepts a day, with or without a time.
func date(v any) (string, error) {
	s := scalar(v)
	for _, layout := range []string{time.DateOnly, time.RFC3339, "2006-01-02T15:04:05", "2006-01-02 15:04:05"} {
		if t, err := time.Parse(layout, s); err == nil {
			return t.Format(time.DateOnly), nil
		}
	}
	return "", errors.New("no date in the form YYYY-MM-DD")
}

// tags slugs the keywords, given as a list or as one comma-separated string.
func tags(v any, tooLong func()) []string {
	words := list(v)
	if s, ok := v.(string); ok {
		words = nil
		for _, w := range strings.FieldsFunc(s, func(r rune) bool { return r == ',' || r == ';' }) {
			words = append(words, w)
		}
	}
	var out []string
	for _, w := range words {
		slug := text.Slug(text.Redact(scalar(w)))
		switch {
		case len(slug) > 255:
			tooLong()
		case slug != "" && !slices.Contains(out, slug):
			out = append(out, slug)
		}
	}
	return out
}

// authors reads _author.yml in file order. Only Aly's roles are kept, and no
// address or "corresponding" flag is read.
func authors(doc any) ([][]text.Field, error) {
	names := map[string]string{} // affiliation id to name
	for _, a := range list(get(doc, "affiliations")) {
		if id := scalar(get(a, "id")); id != "" {
			names[id] = oneLine(get(a, "name"))
		}
	}
	var out [][]text.Field
	for i, a := range list(get(doc, "authors")) {
		given, family := "", ""
		name := get(a, "name")
		full := oneLine(name)
		if _, ok := name.(yaml.MapSlice); ok {
			given, family = oneLine(get(name, "given")), oneLine(get(name, "family"))
			full = strings.TrimSpace(given + " " + family)
			if full == "" {
				full = oneLine(get(name, "literal"))
			}
		}
		if full == "" {
			return nil, fmt.Errorf("author %d has no name", i+1)
		}

		refs := get(a, "affiliations")
		if refs == nil {
			refs = get(a, "affiliation")
		}
		var affiliations []string
		for _, r := range list(refs) {
			var affiliation string
			if ref := scalar(get(r, "ref")); ref != "" {
				var ok bool
				if affiliation, ok = names[ref]; !ok {
					return nil, fmt.Errorf("affiliation ref %q is not defined", ref)
				}
			} else if s := oneLine(r); s != "" { // an id or a name
				var ok bool
				if affiliation, ok = names[s]; !ok {
					affiliation = s
				}
			} else {
				affiliation = oneLine(get(r, "name"))
			}
			if affiliation == "" {
				return nil, fmt.Errorf("author %d has an affiliation without a name", i+1)
			}
			affiliations = append(affiliations, text.Redact(affiliation))
		}

		var roles []string
		if given == "Aly" && family == "Lamuri" || full == "Aly Lamuri" {
			for _, r := range list(get(a, "roles")) {
				if m, ok := r.(yaml.MapSlice); ok { // {role: degree}
					for _, item := range m {
						roles = append(roles, text.Redact(oneLine(item.Key)))
					}
					continue
				}
				roles = append(roles, text.Redact(oneLine(r)))
			}
		}
		out = append(out, []text.Field{
			{Key: "name", Value: text.Redact(full)},
			{Key: "affiliations", Value: affiliations},
			{Key: "roles", Value: roles},
		})
	}
	if len(out) == 0 {
		return nil, errors.New("no authors")
	}
	return out, nil
}

// highlights returns those of the first format that has any. Nothing else of
// _journal.yml is read: the journal is a target, not a venue.
func highlights(doc any) []string {
	formats, _ := get(doc, "format").(yaml.MapSlice)
	for _, f := range formats {
		var out []string
		for _, h := range list(get(get(f.Value, "journal"), "highlights")) {
			if s := oneLine(h); s != "" {
				out = append(out, text.Redact(s))
			}
		}
		if len(out) > 0 {
			return out
		}
	}
	return nil
}
