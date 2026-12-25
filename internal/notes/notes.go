// Package notes is the sync source that turns a repository of Markdown notes
// into content/notes and data/generated/notes.json. The exact rules are in
// testdata/README.md.
//
// Nothing of an unpublished note may reach an output, a warning or an error,
// except the path of a note that had to be skipped.
package notes

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path"
	"path/filepath"
	"slices"
	"strings"
	"time"
	"unicode"

	"github.com/lamurian/blog/internal/bib"
	"github.com/lamurian/blog/internal/mathconv"
	"github.com/lamurian/blog/internal/pipeline"
	"github.com/lamurian/blog/internal/text"
)

// maxTag is the longest tag slug Hugo can make a directory for.
const maxTag = 255

// Source generates the notes section.
type Source struct{}

// Name implements pipeline.Source.
func (Source) Name() string { return "notes" }

type state int

const (
	published state = iota
	private         // the publish flag says no
	skipped         // the publish flag cannot be read
)

type note struct {
	path  string // in the repository, with "/"
	state state
	front map[string]any
	body  string

	// Set for published notes only.
	slug, title, description, author, editor string
	date                                     string
	tags                                     []string
	math                                     bool
	refs                                     []bib.Reference
	backlinks                                map[*note]bool
}

// name is the file name without ".md".
func (n *note) name() string { return strings.TrimSuffix(path.Base(n.path), ".md") }

// Run implements pipeline.Source.
func (s Source) Run(ctx context.Context, env *pipeline.Env) error {
	cfg := env.Config.Notes
	root, _, err := env.Fetch.Dir(ctx, cfg.Repo, cfg.Ref, pipeline.RefBranchOK)
	if err != nil {
		return err
	}
	all, err := load(root, cfg.Dirs)
	if err != nil {
		return &pipeline.FileError{Repo: cfg.Repo, File: "notes", Err: err}
	}
	lib, err := library(root)
	if err != nil {
		return &pipeline.FileError{Repo: cfg.Repo, File: "ref.bib", Err: err}
	}

	names := hiddenNames(all)
	warn := func(format string, args ...any) {
		env.Warn(s.Name(), names.replace(text.Redact(fmt.Sprintf(format, args...))))
	}
	var pub []*note
	var unread []string
	hidden := 0
	for _, n := range all {
		switch n.state {
		case published:
			pub = append(pub, n)
		case private:
			hidden++
		case skipped:
			unread = append(unread, n.path)
		}
	}
	// The one warning that may name unpublished notes, so that they get fixed.
	if len(unread) > 0 {
		env.Warn(s.Name(), text.Redact(fmt.Sprintf("skipped %d notes whose publish flag cannot be read: %s",
			len(unread), strings.Join(unread, ", "))))
	}
	env.Info(s.Name(), fmt.Sprintf("%d notes published, %d private, %d skipped", len(pub), hidden, len(unread)))

	for _, n := range pub {
		n.metadata(warn)
	}
	if err := assignSlugs(pub); err != nil {
		return errors.New(names.replace(text.Redact(err.Error())))
	}
	render(pub, newIndex(all), lib, warn)
	hide(pub, all, names, warn)
	return write(env.Out, pub)
}

// load reads every note below dirs, in path order.
func load(root string, dirs []string) ([]*note, error) {
	var notes []*note
	seen := map[string]bool{}
	for _, dir := range dirs {
		if err := noSymlink(root, dir); err != nil {
			return nil, fmt.Errorf("directory %q: %w", dir, err)
		}
		err := filepath.WalkDir(filepath.Join(root, dir), func(file string, d fs.DirEntry, err error) error {
			switch {
			case err != nil:
				return err
			case d.IsDir():
				if d.Name() == ".git" {
					return filepath.SkipDir
				}
				return nil
			case d.Type()&fs.ModeSymlink != 0:
				return errors.New("holds a symlink")
			case !strings.HasSuffix(d.Name(), ".md"):
				return nil
			case !d.Type().IsRegular():
				return errors.New("holds a note that is not a regular file")
			}
			rel, err := filepath.Rel(root, file)
			if err != nil {
				return err
			}
			if rel = filepath.ToSlash(rel); seen[rel] {
				return nil
			}
			data, err := os.ReadFile(file)
			if err != nil {
				return err
			}
			seen[rel] = true
			notes = append(notes, classify(rel, data))
			return nil
		})
		if err != nil {
			// A file system error names the file, which may be private.
			var pe *fs.PathError
			if errors.As(err, &pe) {
				err = pe.Err
			}
			return nil, fmt.Errorf("directory %q: %w", dir, err)
		}
	}
	slices.SortFunc(notes, func(a, b *note) int { return strings.Compare(a.path, b.path) })
	return notes, nil
}

// noSymlink fails if name leaves root or any part of it is a symlink.
func noSymlink(root, name string) error {
	if !filepath.IsLocal(name) {
		return errors.New("leaves the repository")
	}
	p := root
	for part := range strings.SplitSeq(filepath.ToSlash(filepath.Clean(name)), "/") {
		p = filepath.Join(p, part)
		info, err := os.Lstat(p)
		if errors.Is(err, fs.ErrNotExist) {
			return errors.New("does not exist")
		}
		if err != nil {
			return err
		}
		if info.Mode()&fs.ModeSymlink != 0 {
			return errors.New("is or is below a symlink")
		}
	}
	return nil
}

func library(root string) (*bib.Library, error) {
	if err := noSymlink(root, "ref.bib"); err != nil {
		return nil, err
	}
	data, err := os.ReadFile(filepath.Join(root, "ref.bib"))
	if err != nil {
		return nil, err
	}
	return bib.Parse(data)
}

// metadata reads the kept frontmatter fields of a published note.
func (n *note) metadata(warn func(string, ...any)) {
	field := func(key string) string { return text.Redact(scalar(n.front[key])) }
	n.title, n.description = field("title"), field("description")
	n.author, n.editor = field("author"), field("editor")

	if raw := scalar(n.front["date"]); raw != "" {
		t, err := time.Parse(time.RFC3339, raw)
		if err != nil {
			t, err = time.Parse(time.DateOnly, raw)
		}
		if err != nil {
			warn("unreadable date, left out, in %s", n.path)
		} else {
			n.date = t.UTC().Format("2006-01-02T15:04:05Z")
		}
	}

	tags, ok := n.front["tags"].([]any)
	if !ok {
		tags = []any{n.front["tags"]}
	}
	n.tags = []string{}
	for _, v := range tags {
		tag := text.Slug(text.Redact(scalar(v)))
		switch {
		case len(tag) > maxTag:
			warn("tag longer than %d bytes, left out, in %s", maxTag, n.path)
		case tag != "" && !slices.Contains(n.tags, tag):
			n.tags = append(n.tags, tag)
		}
	}
}

// scalar returns a YAML scalar as a string, and "" for anything else.
func scalar(v any) string {
	switch v := v.(type) {
	case nil, []any, map[string]any:
		return ""
	default:
		return fmt.Sprint(v)
	}
}

// assignSlugs slugs the file names. Notes that share a slug get the top
// directory in front.
func assignSlugs(pub []*note) error {
	count := map[string]int{}
	for _, n := range pub {
		count[text.Slug(n.name())]++
	}
	taken := map[string]*note{}
	for _, n := range pub {
		slug := text.Slug(n.name())
		if count[slug] > 1 {
			top, _, found := strings.Cut(n.path, "/")
			if found {
				slug = text.Slug(top) + "-" + slug
			}
		}
		// Hugo reads index.md as the whole directory.
		if slug == "" || slug == "index" {
			return fmt.Errorf("%s: the file name gives no usable slug; rename the note", n.path)
		}
		if other := taken[slug]; other != nil {
			return fmt.Errorf("%s and %s get the same slug; rename one", other.path, n.path)
		}
		taken[slug], n.slug = n, slug
	}
	return nil
}

// render applies the body rules up to shortcodes.
func render(pub []*note, idx *index, lib *bib.Library, warn func(string, ...any)) {
	duplicated := map[string]bool{}
	for _, n := range pub {
		n.backlinks = map[*note]bool{}
	}
	for _, n := range pub {
		body := links(fences(n.body), n, idx)
		body, refs, unknown := lib.Cite(body)
		for _, key := range unknown {
			warn("unknown citation key %q in %s", key, n.path)
		}
		for i, r := range refs {
			if lib.Duplicated(r.Key) {
				duplicated[r.Key] = true
			}
			refs[i].Text, refs[i].URL = text.Redact(r.Text), text.Redact(r.URL)
		}
		body, n.math = mathconv.Convert(body)
		n.body, n.refs = text.EscapeShortcodes(text.Redact(body)), refs
	}
	if len(duplicated) > 0 {
		warn("cited keys duplicated in ref.bib, the first entry wins: %d", len(duplicated))
	}
}

// hide removes the names of unpublished notes and warns about their titles.
func hide(pub, all []*note, names scrubber, warn func(string, ...any)) {
	var titles []string
	for _, n := range all {
		if title := scalar(n.front["title"]); n.state != published && title != "" {
			titles = append(titles, title)
		}
	}
	for _, n := range pub {
		where := []*string{&n.body, &n.title, &n.description, &n.author, &n.editor}
		for i := range n.refs {
			where = append(where, &n.refs[i].Text, &n.refs[i].URL)
		}
		found := false
		for _, s := range where {
			*s = names.replace(*s)
			found = found || slices.ContainsFunc(titles, func(t string) bool { return strings.Contains(*s, t) })
		}
		if found {
			warn("the title of an unpublished note appears in %s", n.path)
		}
	}
}

type entry struct {
	Title       string   `json:"title"`
	Slug        string   `json:"slug"`
	Description string   `json:"description"`
	Date        string   `json:"date"`
	Tags        []string `json:"tags"`
}

func write(out *pipeline.Writer, pub []*note) error {
	index := text.RenderFrontmatter([]text.Field{{Key: "title", Value: "Notes"}})
	if err := out.Write("content/notes/_index.md", []byte(index)); err != nil {
		return err
	}
	entries := []entry{}
	for _, n := range pub {
		page := n.page()
		if err := out.Write("content/notes/"+n.slug+".md", []byte(page)); err != nil {
			return err
		}
		entries = append(entries, entry{n.title, n.slug, n.description, n.date, n.tags})
	}
	// Newest first; "" sorts last.
	slices.SortFunc(entries, func(a, b entry) int {
		return cmp.Or(strings.Compare(b.Date, a.Date), strings.Compare(a.Slug, b.Slug))
	})
	return out.WriteJSON("data/generated/notes.json", struct {
		Total int     `json:"total"`
		Notes []entry `json:"notes"`
	}{len(entries), entries})
}

// page is the content file of a published note.
func (n *note) page() string {
	sources := make([]*note, 0, len(n.backlinks))
	for b := range n.backlinks {
		sources = append(sources, b)
	}
	slices.SortFunc(sources, func(a, b *note) int {
		return cmp.Or(strings.Compare(a.title, b.title), strings.Compare(a.slug, b.slug))
	})
	var backlinks, refs [][]text.Field
	for _, b := range sources {
		backlinks = append(backlinks, []text.Field{{Key: "title", Value: b.title}, {Key: "slug", Value: b.slug}})
	}
	for _, r := range n.refs {
		refs = append(refs, []text.Field{{Key: "key", Value: r.Key}, {Key: "text", Value: r.Text}, {Key: "url", Value: r.URL}})
	}
	front := text.RenderFrontmatter([]text.Field{
		{Key: "title", Value: n.title},
		{Key: "description", Value: n.description},
		{Key: "date", Value: text.Raw(n.date)},
		{Key: "tags", Value: n.tags},
		{Key: "math", Value: n.math},
		{Key: "params", Value: []text.Field{
			{Key: "kind", Value: "note"},
			{Key: "author", Value: n.author},
			{Key: "editor", Value: n.editor},
			{Key: "backlinks", Value: backlinks},
			{Key: "references", Value: refs},
		}},
	})
	body := strings.TrimRightFunc(n.body, unicode.IsSpace)
	if body == "" {
		return front
	}
	return front + body + "\n"
}
