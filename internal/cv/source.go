// Package cv turns the history/*.md files of the CV repository into
// data/generated/cv.json. The rules are in testdata/README.md (CV).
package cv

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path"
	"path/filepath"
	"slices"
	"strings"

	"github.com/pelletier/go-toml/v2"

	"github.com/lamurian/blog/internal/pipeline"
)

const output = "data/generated/cv.json"

// sections are the files of the history directory, in the order of the CV.
var sections = []string{
	"employment", "consultancies", "education", "research", "teaching", "publication", "presentation",
}

type document struct {
	Sections []section `json:"sections"`
	Text     string    `json:"text"`
}

type section struct {
	ID      string  `json:"id"`
	Title   string  `json:"title"`
	Entries []entry `json:"entries"`
}

type entry struct {
	Title    string   `json:"title"`
	Org      string   `json:"org"`
	Location string   `json:"location"`
	Date     string   `json:"date"`
	Authors  string   `json:"authors"`
	Venue    string   `json:"venue"`
	Bullets  []string `json:"bullets"`
}

// Source is the "cv" pipeline source.
type Source struct {
	// Title returns the site title, the first line of the plain-text CV.
	Title func() (string, error)
}

// Name implements pipeline.Source.
func (Source) Name() string { return "cv" }

// Run implements pipeline.Source.
func (s Source) Run(ctx context.Context, env *pipeline.Env) error {
	title, err := s.Title()
	if err != nil {
		return err
	}
	cfg := env.Config.CV
	fail := func(file string, err error) error {
		return &pipeline.FileError{Repo: cfg.Repo, File: file, Err: err}
	}
	if !filepath.IsLocal(cfg.Path) || slices.Contains(strings.Split(filepath.ToSlash(cfg.Path), "/"), "..") {
		return fail(cfg.Path, errors.New(`path must be relative, without ".."`))
	}
	dir, _, err := env.Fetch.Dir(ctx, cfg.Repo, cfg.Ref, pipeline.RefBranchOK)
	if err != nil {
		return err
	}
	// A Root refuses symlinks that lead out of the checkout.
	root, err := os.OpenRoot(dir)
	if err != nil {
		return fail(".", err)
	}
	defer root.Close()

	base := path.Clean(filepath.ToSlash(cfg.Path))
	if err := checkFiles(root.FS(), base); err != nil {
		return fail(base, err)
	}

	doc := document{Sections: []section{}}
	entries, removed := 0, 0
	for _, id := range sections {
		name := path.Join(base, id+".md")
		src, err := root.ReadFile(filepath.FromSlash(name))
		if err != nil {
			return fail(name, err)
		}
		sec, n, err := parse(id, src)
		if err != nil {
			return fail(name, err)
		}
		if n > 0 {
			env.Warn(s.Name(), fmt.Sprintf("%s: removed an email address or phone number from %d field(s)", name, n))
		}
		removed += n
		entries += len(sec.Entries)
		doc.Sections = append(doc.Sections, sec)
	}
	title, _ = scrub(clean(title))
	doc.Text = plainText(title, doc.Sections)
	env.Info(s.Name(), fmt.Sprintf("%d sections, %d entries, %d fields redacted", len(doc.Sections), entries, removed))
	return env.Out.WriteJSON(output, doc)
}

// checkFiles fails on a Markdown file that would be left out of the CV without
// a word. about.md and README.md are not part of it.
func checkFiles(fsys fs.FS, dir string) error {
	files, err := fs.ReadDir(fsys, dir)
	if err != nil {
		return err
	}
	for _, f := range files {
		id, ok := strings.CutSuffix(f.Name(), ".md")
		if ok && id != "about" && id != "README" && !slices.Contains(sections, id) {
			return fmt.Errorf("%s is not a known section", f.Name())
		}
	}
	return nil
}

// ConfigPath returns the value of the -config flag in the arguments of
// cmd/sync, or its default. All flags of that command take a value.
//
// The pipeline does not hand sources the site title or the config path, so the
// cv source reads the arguments itself.
func ConfigPath(args []string) string {
	configPath := "hugo.toml"
	for i := 0; i < len(args) && args[i] != "--" && strings.HasPrefix(args[i], "-"); i++ {
		name, value, inline := strings.Cut(strings.TrimPrefix(strings.TrimPrefix(args[i], "-"), "-"), "=")
		if !inline {
			if i+1 == len(args) {
				break
			}
			i++
			value = args[i]
		}
		if name == "config" {
			configPath = value
		}
	}
	return configPath
}

// SiteTitle reads the title of the Hugo configuration file at name.
func SiteTitle(name string) (string, error) {
	data, err := os.ReadFile(name)
	if err != nil {
		return "", fmt.Errorf("site title: %w", err)
	}
	var file struct {
		Title string `toml:"title"`
	}
	if err := toml.Unmarshal(data, &file); err != nil {
		return "", fmt.Errorf("site title: %s: %w", name, err)
	}
	if strings.TrimSpace(file.Title) == "" {
		return "", fmt.Errorf("site title: %s has no title", name)
	}
	return file.Title, nil
}
