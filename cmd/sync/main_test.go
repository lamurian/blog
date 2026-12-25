package main

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"strings"
	"syscall"
	"testing"
	"time"

	"github.com/lamurian/blog/internal/pipeline"
)

type fakeSource struct {
	name string
	err  error
}

func (s fakeSource) Name() string { return s.name }

func (s fakeSource) Run(ctx context.Context, env *pipeline.Env) error {
	if _, _, err := env.Fetch.Dir(ctx, env.Config.CV.Repo, env.Config.CV.Ref, pipeline.RefBranchOK); err != nil {
		return err
	}
	env.Warn(s.name, "second")
	env.Warn(s.name, "first")
	env.Info(s.name, "3 entries")
	return s.err
}

type fakeFetcher struct{}

func (fakeFetcher) Dir(context.Context, string, string, pipeline.RefKind) (string, string, error) {
	return "dir", "abc123", nil
}

func setFetcher(t *testing.T, f func(string) pipeline.Fetcher) {
	t.Helper()
	old := newFetcher
	t.Cleanup(func() { newFetcher = old })
	newFetcher = f
}

func sync(t *testing.T, sources ...pipeline.Source) (string, error) {
	t.Helper()
	args := []string{"-config", "../../hugo.toml", "-root", t.TempDir(), "-cache", t.TempDir()}
	var out strings.Builder
	err := run(context.Background(), args, &out, sources)
	return out.String(), err
}

func TestNoSources(t *testing.T) {
	setFetcher(t, nil)
	out, err := sync(t)
	if err != nil || out != "sync: 0 sources\n" {
		t.Errorf("out = %q, err = %v", out, err)
	}
}

func TestNoFetcher(t *testing.T) {
	setFetcher(t, nil)
	if _, err := sync(t, fakeSource{name: "cv"}); err == nil || !strings.Contains(err.Error(), "no fetcher") {
		t.Errorf("err = %v", err)
	}
}

func TestSummary(t *testing.T) {
	setFetcher(t, func(string) pipeline.Fetcher { return fakeFetcher{} })
	out, err := sync(t, fakeSource{name: "cv"})
	if err != nil {
		t.Fatal(err)
	}
	want := `sync: 1 sources
cv
  repo https://github.com/lamurian/caddie ref main commit abc123
  3 entries
  warning: first
  warning: second
`
	if out != want {
		t.Errorf("out = %q, want %q", out, want)
	}
}

func TestSourceFailure(t *testing.T) {
	setFetcher(t, func(string) pipeline.Fetcher { return fakeFetcher{} })
	boom := errors.New("boom")
	if _, err := sync(t, fakeSource{name: "cv", err: boom}); !errors.Is(err, boom) {
		t.Errorf("err = %v", err)
	}
}

func TestSIGTERMCancels(t *testing.T) {
	ctx, stop := signalContext()
	defer stop()
	if err := syscall.Kill(os.Getpid(), syscall.SIGTERM); err != nil {
		t.Fatal(err)
	}
	select {
	case <-ctx.Done():
	case <-time.After(5 * time.Second):
		t.Error("SIGTERM did not cancel the context")
	}
}

func TestBadConfig(t *testing.T) {
	path := filepath.Join(t.TempDir(), "hugo.toml")
	if err := os.WriteFile(path, nil, 0o644); err != nil {
		t.Fatal(err)
	}
	err := run(context.Background(), []string{"-config", path}, &strings.Builder{}, nil)
	if err == nil || !strings.Contains(err.Error(), "params.sources.notes") {
		t.Errorf("err = %v", err)
	}
}
