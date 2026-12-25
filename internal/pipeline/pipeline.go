// Package pipeline is the contract between cmd/sync and its sources.
package pipeline

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"strings"

	"github.com/lamurian/blog/internal/config"
)

// RefKind says which revisions a Fetcher may accept.
type RefKind int

const (
	// RefBranchOK accepts a branch, a tag or a full commit SHA.
	RefBranchOK RefKind = iota
	// RefPinned accepts only a tag or a full commit SHA.
	RefPinned
)

// Fetcher provides a source repository as a local directory.
type Fetcher interface {
	// Dir returns a checkout of repo at ref and the commit SHA it resolved to.
	// An empty dir is never returned without an error.
	//
	// The ref "HEAD" with RefBranchOK means the remote's default branch.
	// Implementations must reject "HEAD" with RefPinned.
	Dir(ctx context.Context, repo, ref string, kind RefKind) (dir, sha string, err error)
}

// Env is what a source gets to work with. Warn and Info are not safe for
// concurrent use.
type Env struct {
	Config *config.Config
	Fetch  Fetcher
	Out    *Writer // refuses paths outside the three output roots
	// Warn adds a warning to the summary.
	Warn func(source, msg string)
	// Info adds a line to the summary, such as a count. Run already adds one
	// line with repository, ref and commit for every successful fetch.
	Info func(source, msg string)
}

// Source produces one part of the generated content.
type Source interface {
	Name() string
	Run(ctx context.Context, env *Env) error
}

// FileError names the repository and file that a source failed on.
type FileError struct {
	Repo, File string
	Err        error
}

func (e *FileError) Error() string { return fmt.Sprintf("%s: %s: %v", e.Repo, e.File, e.Err) }

// Unwrap returns the underlying error.
func (e *FileError) Unwrap() error { return e.Err }

var registry []Source

// Register adds a source. Call it from init; a duplicate name panics.
func Register(s Source) {
	for _, r := range registry {
		if r.Name() == s.Name() {
			panic("pipeline: duplicate source " + s.Name())
		}
	}
	registry = append(registry, s)
}

// Sources returns the registered sources in name order.
func Sources() []Source {
	sorted := slices.Clone(registry)
	slices.SortFunc(sorted, func(a, b Source) int { return strings.Compare(a.Name(), b.Name()) })
	return sorted
}

// Run runs the registered sources in name order. See RunSources.
func Run(ctx context.Context, env *Env) error { return RunSources(ctx, env, Sources()) }

// RunSources clears the output roots and runs the sources in the order given.
// It stops at the first failure and clears the roots again, so that partial
// output never looks complete.
func RunSources(ctx context.Context, env *Env, sources []Source) (err error) {
	if env.Fetch == nil && len(sources) > 0 {
		return errors.New("no fetcher: cannot run sources without one")
	}
	if err := env.Out.Clear(); err != nil {
		return err
	}
	done := false
	defer func() {
		if !done { // also on panic
			err = errors.Join(err, env.Out.Clear())
		}
	}()

	for _, s := range sources {
		name := s.Name()
		e := *env
		if e.Warn == nil {
			e.Warn = func(string, string) {}
		}
		if e.Info == nil {
			e.Info = func(string, string) {}
		}
		e.Fetch = &reporter{fetch: env.Fetch, source: name, info: e.Info}
		runErr := s.Run(ctx, &e)
		if runErr == nil {
			runErr = ctx.Err()
		}
		if runErr != nil {
			return fmt.Errorf("source %s: %w", name, runErr)
		}
	}
	done = true
	return nil
}

// reporter records each fetch in the summary and names it in errors.
type reporter struct {
	fetch  Fetcher
	source string
	info   func(source, msg string)
}

func (r *reporter) Dir(ctx context.Context, repo, ref string, kind RefKind) (string, string, error) {
	dir, sha, err := r.fetch.Dir(ctx, repo, ref, kind)
	if err != nil {
		return "", "", fmt.Errorf("fetch %s at %s: %w", repo, ref, err)
	}
	r.info(r.source, fmt.Sprintf("repo %s ref %s commit %s", repo, ref, sha))
	return dir, sha, nil
}
