// Package config reads the typed parts of hugo.toml that cmd/sync needs.
package config

import (
	"bytes"
	"errors"
	"fmt"
	"net/url"
	"os"
	"slices"
	"strings"

	"github.com/pelletier/go-toml/v2"
)

// Config holds params.sources and params.studies.
type Config struct {
	Notes   Notes
	CV      CV
	Studies []Study
}

// Notes is params.sources.notes.
type Notes struct {
	Repo string   `toml:"repo"`
	Ref  string   `toml:"ref"`
	Dirs []string `toml:"dirs"`
}

// CV is params.sources.cv.
type CV struct {
	Repo string `toml:"repo"`
	Ref  string `toml:"ref"`
	Path string `toml:"path"`
}

// Study is one entry of params.studies. Exactly one of Version and Ref is set.
type Study struct {
	Repo       string `toml:"repo"`
	Manuscript string `toml:"manuscript"`
	Version    string `toml:"version"`
	Ref        string `toml:"ref"` // a tag or a full commit SHA
	Status     string `toml:"status"`
	Question   string `toml:"question"`
	Reproduce  string `toml:"reproduce"`
}

// Pin returns the revision to fetch: Ref, or the tag <manuscript>-v<version>.
func (s Study) Pin() string {
	if s.Ref != "" {
		return s.Ref
	}
	return s.Manuscript + "-v" + s.Version
}

var statuses = []string{"analysis", "preprint", "in review", "published"}

// Load reads and validates the file at path. Keys outside params.sources and
// params.studies are ignored; unknown keys inside them are errors.
func Load(path string) (*Config, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return nil, fmt.Errorf("config: %w", err)
	}
	c, err := parse(data)
	if err != nil {
		return nil, fmt.Errorf("config %s: %w", path, err)
	}
	return c, nil
}

func parse(data []byte) (*Config, error) {
	var file struct {
		Params struct {
			Sources map[string]any `toml:"sources"`
			Studies []any          `toml:"studies"`
		} `toml:"params"`
	}
	if err := toml.Unmarshal(data, &file); err != nil {
		return nil, err
	}

	// Decode the two subtrees again, strictly, so that a typo is not ignored.
	sub, err := toml.Marshal(map[string]any{
		"sources": file.Params.Sources,
		"studies": file.Params.Studies,
	})
	if err != nil {
		return nil, err
	}
	var params struct {
		Sources struct {
			Notes *Notes `toml:"notes"`
			CV    *CV    `toml:"cv"`
		} `toml:"sources"`
		Studies []Study `toml:"studies"`
	}
	if err := toml.NewDecoder(bytes.NewReader(sub)).DisallowUnknownFields().Decode(&params); err != nil {
		var strict *toml.StrictMissingError
		if errors.As(err, &strict) {
			// Positions refer to the re-encoded subtree, so report keys only.
			var errs []error
			for _, e := range strict.Errors {
				errs = append(errs, fmt.Errorf("unknown key params.%s", strings.Join(e.Key(), ".")))
			}
			return nil, errors.Join(errs...)
		}
		return nil, fmt.Errorf("params: %w", err)
	}

	var errs []error
	fail := func(format string, args ...any) {
		errs = append(errs, fmt.Errorf(format, args...))
	}
	required := func(table, key, value string) {
		if value == "" {
			fail("%s: missing %q", table, key)
		}
	}
	repo := func(table, value string) {
		required(table, "repo", value)
		if value == "" {
			return
		}
		u, err := url.Parse(value)
		if err != nil || u.Scheme != "https" || u.Host == "" || u.User != nil {
			fail("%s: \"repo\" must be an https URL without credentials", table)
		}
	}

	c := &Config{Studies: params.Studies}
	if n := params.Sources.Notes; n == nil {
		fail("missing table [params.sources.notes]")
	} else {
		c.Notes = *n
		repo("params.sources.notes", n.Repo)
		required("params.sources.notes", "ref", n.Ref)
		if len(n.Dirs) == 0 {
			fail("params.sources.notes: missing \"dirs\"")
		}
	}
	if cv := params.Sources.CV; cv == nil {
		fail("missing table [params.sources.cv]")
	} else {
		c.CV = *cv
		repo("params.sources.cv", cv.Repo)
		required("params.sources.cv", "ref", cv.Ref)
		required("params.sources.cv", "path", cv.Path)
	}
	for i, s := range c.Studies {
		table := fmt.Sprintf("params.studies[%d]", i)
		if s.Manuscript != "" {
			table += " (" + s.Manuscript + ")"
		}
		repo(table, s.Repo)
		required(table, "manuscript", s.Manuscript)
		switch {
		case s.Version != "" && s.Ref != "":
			fail("%s: set \"version\" or \"ref\", not both", table)
		case s.Version == "" && s.Ref == "":
			fail("%s: missing \"version\" or \"ref\"", table)
		}
		if !slices.Contains(statuses, s.Status) {
			fail("%s: \"status\" is %q, want one of %q", table, s.Status, statuses)
		}
	}
	if err := errors.Join(errs...); err != nil {
		return nil, err
	}
	return c, nil
}
