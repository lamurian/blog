package config

import (
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"testing"

	"github.com/goccy/go-yaml"
)

const valid = `
title = "ignored"
[params]
unknown = true
[params.sections.work]
intro = "ignored"

[params.sources.notes]
repo = "https://example.com/o/notes"
ref  = "master"
dirs = ["Areas"]

[params.sources.cv]
repo = "https://example.com/o/cv"
ref  = "main"
path = "history"

[[params.studies]]
repo       = "https://example.com/o/study"
manuscript = "review"
version    = "0.1.1"
status     = "in review"
question   = "[ONE-LINE RESEARCH QUESTION]"
reproduce  = "make all"
`

func load(t *testing.T, text string) (*Config, error) {
	t.Helper()
	path := filepath.Join(t.TempDir(), "hugo.toml")
	if err := os.WriteFile(path, []byte(text), 0o644); err != nil {
		t.Fatal(err)
	}
	return Load(path)
}

func TestLoad(t *testing.T) {
	got, err := load(t, valid)
	if err != nil {
		t.Fatal(err)
	}
	want := &Config{
		Notes: Notes{Repo: "https://example.com/o/notes", Ref: "master", Dirs: []string{"Areas"}},
		CV:    CV{Repo: "https://example.com/o/cv", Ref: "main", Path: "history"},
		Studies: []Study{{
			Repo: "https://example.com/o/study", Manuscript: "review", Version: "0.1.1",
			Status: "in review", Question: "[ONE-LINE RESEARCH QUESTION]", Reproduce: "make all",
		}},
	}
	if !reflect.DeepEqual(got, want) {
		t.Errorf("got %+v, want %+v", got, want)
	}
	if pin := got.Studies[0].Pin(); pin != "review-v0.1.1" {
		t.Errorf("Pin() = %q", pin)
	}
}

func TestLoadWithoutStudies(t *testing.T) {
	text, _, _ := strings.Cut(valid, "[[params.studies]]")
	c, err := load(t, text)
	if err != nil || len(c.Studies) != 0 {
		t.Errorf("config = %+v, err = %v", c, err)
	}
}

func TestLoadRepositoryConfig(t *testing.T) {
	if _, err := Load("../../hugo.toml"); err != nil {
		t.Fatal(err)
	}
}

func TestLoadErrors(t *testing.T) {
	replace := func(old, new string) string { return strings.Replace(valid, old, new, 1) }
	tests := []struct{ name, text, want string }{
		{"syntax", "params = [", "config "},
		{"wrong type", replace(`version    = "0.1.1"`, `version = 1`), "params"},
		{"no notes", replace("[params.sources.notes]", "[params.other]"), "missing table [params.sources.notes]"},
		{"no cv", replace("[params.sources.cv]", "[params.other]"), "missing table [params.sources.cv]"},
		{"notes repo", replace(`repo = "https://example.com/o/notes"`, ""), `params.sources.notes: missing "repo"`},
		{"notes ref", replace(`ref  = "master"`, ""), `params.sources.notes: missing "ref"`},
		{"notes dirs", replace(`dirs = ["Areas"]`, ""), `params.sources.notes: missing "dirs"`},
		{"cv path", replace(`path = "history"`, ""), `params.sources.cv: missing "path"`},
		{"http repo", replace("https://example.com/o/study", "http://example.com/study"), "https URL"},
		{"ssh repo", replace("https://example.com/o/cv", "ssh://example.com/o/cv"), "https URL"},
		{"no path", replace("/o/study", ""), "owner/name"},
		{"no name", replace("/o/study", "/study"), "owner/name"},
		{"trailing slash", replace("/o/study", "/o/study/"), "must not end"},
		{"dot git", replace("/o/cv", "/o/cv.git"), "must not end"},
		{"blank repo", replace(`"https://example.com/o/cv"`, `" "`), `params.sources.cv: missing "repo"`},
		{"blank ref", replace(`"master"`, `"  "`), `params.sources.notes: missing "ref"`},
		{"blank path", replace(`"history"`, `"\t"`), `params.sources.cv: missing "path"`},
		{"blank manuscript", replace(`"review"`, `" "`), `missing "manuscript"`},
		{"blank version", replace(`"0.1.1"`, `" "`), `blank "version" or "ref"`},
		{"empty dir", replace(`["Areas"]`, `["Areas", ""]`), `blank entry in "dirs"`},
		{"parent dir", replace(`["Areas"]`, `["../Areas"]`), "inside the repository"},
		{"absolute path", replace(`"history"`, `"/history"`), "inside the repository"},
		{"manuscript", replace(`manuscript = "review"`, ""), `missing "manuscript"`},
		{"version and ref", replace(`version    = "0.1.1"`, "version = \"0.1.1\"\nref = \"v1\""), "not both"},
		{"neither", replace(`version    = "0.1.1"`, ""), `missing "version" or "ref"`},
		{"status", replace(`"in review"`, `"draft"`), `"status" is "draft"`},
		{"study typo", replace("reproduce  =", "reproduc ="), "unknown key params.studies.reproduc"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			_, err := load(t, tt.text)
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Errorf("error = %v, want it to contain %q", err, tt.want)
			}
		})
	}
	if _, err := Load(filepath.Join(t.TempDir(), "absent.toml")); err == nil {
		t.Error("want an error for a missing file")
	}
}

// Study questions are copied into YAML frontmatter, where a bracketed
// placeholder must stay a string and not become a list.
func TestQuestionSurvivesYAML(t *testing.T) {
	c, err := load(t, valid)
	if err != nil {
		t.Fatal(err)
	}
	want := map[string]any{"question": c.Studies[0].Question}
	data, err := yaml.Marshal(want)
	if err != nil {
		t.Fatal(err)
	}
	var got map[string]any
	if err := yaml.Unmarshal(data, &got); err != nil {
		t.Fatal(err)
	}
	if !reflect.DeepEqual(got, want) {
		t.Errorf("got %#v from %q", got, data)
	}
}
