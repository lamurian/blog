// Package studies turns the OpenDraft repositories in params.studies into the
// research pages and data/generated/studies.json. The exact rules are in
// testdata/README.md.
package studies

import (
	"context"
	"fmt"
	"path"
	"regexp"
	"strings"

	"github.com/lamurian/blog/internal/config"
	"github.com/lamurian/blog/internal/pipeline"
	"github.com/lamurian/blog/internal/text"
)

// Source implements pipeline.Source.
type Source struct{}

// Name implements pipeline.Source.
func (Source) Name() string { return "studies" }

// line is the studies of one repository.
type line struct {
	repo, name string
	studies    []config.Study
}

type lineData struct {
	Repo        string     `json:"repo"`
	Title       string     `json:"title"`
	Question    string     `json:"question"`
	URL         string     `json:"url"`
	Manuscripts []itemData `json:"manuscripts"`
}

type itemData struct {
	Title  string `json:"title"`
	Status string `json:"status"`
	URL    string `json:"url,omitempty"`
}

// Run implements pipeline.Source.
func (Source) Run(ctx context.Context, env *pipeline.Env) error {
	lines, err := group(env.Config.Studies)
	if err != nil {
		return err
	}
	if err := env.Out.Write("content/research/_index.md", page("", []text.Field{{Key: "title", Value: "Research"}})); err != nil {
		return err
	}
	data := []lineData{}
	for _, l := range lines {
		d, err := l.sync(ctx, env)
		if err != nil {
			return err
		}
		data = append(data, d)
	}
	return env.Out.WriteJSON("data/generated/studies.json", data)
}

// safeName is a name that can be a file and a URL segment.
var safeName = regexp.MustCompile(`^[A-Za-z0-9][A-Za-z0-9._-]*$`)

// group makes one line per repository, in the order of its first study.
func group(studies []config.Study) ([]*line, error) {
	var lines []*line
	names := map[string]*line{} // by lower-case name, as in URLs
	seen := map[string]bool{}
	for _, s := range studies {
		name := path.Base(s.Repo)
		fail := func(format string, args ...any) error {
			return &pipeline.FileError{Repo: text.Redact(s.Repo), File: "config params.studies", Err: fmt.Errorf(format, args...)}
		}
		if !safeName.MatchString(name) {
			return nil, fail("the repository name cannot be used as a directory")
		}
		if !safeName.MatchString(s.Manuscript) || strings.EqualFold(s.Manuscript, "index") {
			return nil, fail("manuscript %q cannot be used as a file name", text.Redact(s.Manuscript))
		}
		l := names[strings.ToLower(name)]
		if l == nil {
			l = &line{repo: s.Repo, name: name}
			names[strings.ToLower(name)] = l
			lines = append(lines, l)
		} else if l.repo != s.Repo {
			return nil, fail("has the same name as %s", text.Redact(l.repo))
		}
		key := s.Repo + "\n" + strings.ToLower(s.Manuscript)
		if seen[key] {
			return nil, fail("manuscript %q is listed twice", s.Manuscript)
		}
		seen[key] = true
		l.studies = append(l.studies, s)
	}
	return lines, nil
}

// openRef reads the manuscript index of repo at ref.
func openRef(ctx context.Context, env *pipeline.Env, repo, ref string, kind pipeline.RefKind) (*checkout, error) {
	dir, _, err := env.Fetch.Dir(ctx, repo, ref, kind)
	if err != nil {
		return nil, err
	}
	c := &checkout{repo: repo, ref: ref, dir: dir}
	return c, c.index()
}

// sync writes the pages of one line and returns its data.
func (l *line) sync(ctx context.Context, env *pipeline.Env) (lineData, error) {
	name := text.Redact(l.name)
	url := "/research/" + strings.ToLower(l.name) + "/"
	dir := "content/research/" + l.name + "/"
	data := lineData{Repo: name, Title: name, URL: url, Manuscripts: []itemData{}}
	configured := map[string]bool{}
	warn := func(msg string) { env.Warn("studies", text.Redact(l.repo+": "+msg)) }

	for _, s := range l.studies {
		if data.Question == "" {
			data.Question = text.Redact(s.Question)
		}
		configured[s.Manuscript] = true
		c, err := openRef(ctx, env, s.Repo, s.Pin(), pipeline.RefPinned)
		if err != nil {
			return data, err
		}
		m, err := c.read(s.Manuscript, warn)
		if err != nil {
			return data, err
		}
		status := s.Status
		if m.venue != "" && m.doi != "" {
			status = "published"
		}
		if err := env.Out.Write(dir+s.Manuscript+".md", page(m.abstract, m.fields(s, status))); err != nil {
			return data, err
		}
		data.Manuscripts = append(data.Manuscripts, itemData{
			Title: m.title, Status: status, URL: url + strings.ToLower(s.Manuscript) + "/",
		})
	}

	c, err := openRef(ctx, env, l.repo, "HEAD", pipeline.RefBranchOK)
	if err != nil {
		return data, err
	}
	var preparing []string
	for _, e := range c.manuscripts {
		if configured[e.id] {
			continue
		}
		_, title, err := c.frontmatter(e)
		if err != nil {
			return data, err
		}
		preparing = append(preparing, title)
		data.Manuscripts = append(data.Manuscripts, itemData{Title: title, Status: "in preparation"})
	}

	return data, env.Out.Write(dir+"_index.md", page("", []text.Field{
		{Key: "title", Value: name},
		{Key: "layout", Value: "line"},
		{Key: "params", Value: []text.Field{
			{Key: "kind", Value: "research-line"},
			{Key: "repo_url", Value: text.Redact(l.repo)},
			{Key: "question", Value: data.Question},
			{Key: "in_preparation", Value: preparing},
		}},
	}))
}

var fullSHA = regexp.MustCompile(`^[0-9a-fA-F]{40}$`)

// fields is the frontmatter of the page of m.
func (m *manuscript) fields(s config.Study, status string) []text.Field {
	repo := text.Redact(s.Repo)
	pin := text.Redact(s.Pin())
	tagURL := repo + "/releases/tag/" + pin
	pdfURL := repo + "/releases/download/" + pin + "/" + s.Manuscript + ".pdf"
	// A commit has no release, and so no PDF.
	if s.Ref != "" && fullSHA.MatchString(s.Ref) {
		tagURL, pdfURL = repo+"/tree/"+pin, ""
	}
	return []text.Field{
		{Key: "title", Value: m.title},
		{Key: "date", Value: text.Raw(m.date)},
		{Key: "tags", Value: m.tags},
		{Key: "params", Value: []text.Field{
			{Key: "kind", Value: "research"},
			{Key: "status", Value: status},
			{Key: "license", Value: m.license},
			{Key: "authors", Value: m.authors},
			{Key: "highlights", Value: m.highlights},
			{Key: "reproduce", Value: text.Redact(s.Reproduce)},
			{Key: "venue", Value: m.venue},
			{Key: "doi", Value: m.doi},
			{Key: "repo_url", Value: repo},
			{Key: "tag_url", Value: tagURL},
			{Key: "pdf_url", Value: pdfURL},
			{Key: "version", Value: text.Redact(s.Version)},
		}},
	}
}

// page is a Markdown file with frontmatter.
func page(body string, fields []text.Field) []byte {
	return []byte(text.RenderFrontmatter(fields) + body)
}
