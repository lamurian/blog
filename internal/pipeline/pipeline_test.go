package pipeline

import (
	"context"
	"errors"
	"io/fs"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

type fakeSource struct {
	name string
	run  func(context.Context, *Env) error
}

func (s fakeSource) Name() string                            { return s.name }
func (s fakeSource) Run(ctx context.Context, env *Env) error { return s.run(ctx, env) }

type fakeFetcher struct{ err error }

func (f fakeFetcher) Dir(context.Context, string, string, RefKind) (string, string, error) {
	return "/dir", "abc123", f.err
}

// register replaces the registry for the duration of a test.
func register(t *testing.T, sources ...Source) {
	t.Helper()
	old := registry
	t.Cleanup(func() { registry = old })
	registry = nil
	for _, s := range sources {
		Register(s)
	}
}

// tree returns every file below root and its contents.
func tree(t *testing.T, root string) map[string]string {
	t.Helper()
	files := map[string]string{}
	must(t, fs.WalkDir(os.DirFS(root), ".", func(p string, d fs.DirEntry, err error) error {
		if err == nil && !d.IsDir() {
			files[p] = read(t, filepath.Join(root, p))
		}
		return err
	}))
	return files
}

func writes(name, file string) fakeSource {
	return fakeSource{name, func(_ context.Context, env *Env) error {
		return env.Out.Write(file, []byte(name+"\n"))
	}}
}

func TestRunOrderAndRepeatOutput(t *testing.T) {
	var order, info []string
	source := func(name, file string) Source {
		return fakeSource{name, func(ctx context.Context, env *Env) error {
			order = append(order, name)
			if _, _, err := env.Fetch.Dir(ctx, "https://example.com/r", "main", RefBranchOK); err != nil {
				return err
			}
			env.Warn(name, "no hook set")
			return env.Out.WriteJSON(file, map[string]int{"b": 2, "a": 1})
		}}
	}
	register(t, source("notes", "content/notes/a.json"), source("cv", "data/generated/cv.json"))

	root := t.TempDir()
	must(t, os.MkdirAll(filepath.Join(root, "content/research"), 0o755))
	must(t, os.WriteFile(filepath.Join(root, "content/research/stale.md"), []byte("old"), 0o644))
	must(t, os.WriteFile(filepath.Join(root, "content/_index.md"), []byte("mine"), 0o644))
	env := &Env{
		Fetch: fakeFetcher{},
		Out:   NewWriter(root),
		Info:  func(source, msg string) { info = append(info, source+": "+msg) },
	}

	must(t, Run(context.Background(), env))
	first := tree(t, root)
	must(t, Run(context.Background(), env))
	second := tree(t, root)

	if want := []string{"cv", "notes", "cv", "notes"}; !slices.Equal(order, want) {
		t.Errorf("order = %v", order)
	}
	if want := "cv: repo https://example.com/r ref main commit abc123"; info[0] != want {
		t.Errorf("info = %q", info[0])
	}
	if len(first) != 3 || first["content/_index.md"] != "mine" {
		t.Errorf("files = %v", first)
	}
	if len(second) != len(first) {
		t.Fatalf("second run: %v", second)
	}
	for name, data := range first {
		if second[name] != data {
			t.Errorf("%s differs between runs", name)
		}
	}
}

func TestRunFailureLeavesNoOutput(t *testing.T) {
	boom := errors.New("boom")
	for name, fail := range map[string]func(context.Context, *Env) error{
		"source error": func(context.Context, *Env) error {
			return &FileError{Repo: "https://example.com/r", File: "opendraft.yml", Err: boom}
		},
		"fetch error": func(ctx context.Context, env *Env) error {
			_, _, err := env.Fetch.Dir(ctx, "https://example.com/r", "main", RefPinned)
			return err
		},
		"panic": func(context.Context, *Env) error { panic(boom) },
	} {
		t.Run(name, func(t *testing.T) {
			ran := false
			register(t,
				writes("a", "content/notes/a.md"),
				fakeSource{"b", fail},
				fakeSource{"c", func(context.Context, *Env) error { ran = true; return nil }},
			)
			root := t.TempDir()
			env := &Env{Fetch: fakeFetcher{err: boom}, Out: NewWriter(root)}

			var err error
			func() {
				defer func() { _ = recover() }()
				err = Run(context.Background(), env)
			}()

			if files := tree(t, root); len(files) != 0 {
				t.Errorf("output left: %v", files)
			}
			if ran {
				t.Error("a source ran after the failure")
			}
			if name == "panic" {
				return
			}
			if !errors.Is(err, boom) {
				t.Fatalf("error = %v", err)
			}
			for _, want := range []string{"source b", "https://example.com/r"} {
				if !strings.Contains(err.Error(), want) {
					t.Errorf("error %q lacks %q", err, want)
				}
			}
		})
	}
}

func TestRunCancelled(t *testing.T) {
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	register(t, writes("a", "content/notes/a.md"))
	root := t.TempDir()
	if err := Run(ctx, &Env{Fetch: fakeFetcher{}, Out: NewWriter(root)}); !errors.Is(err, context.Canceled) {
		t.Errorf("error = %v", err)
	}
	if files := tree(t, root); len(files) != 0 {
		t.Errorf("output left: %v", files)
	}
}

func TestRunNeedsFetcher(t *testing.T) {
	register(t, writes("a", "content/notes/a.md"))
	if err := Run(context.Background(), &Env{Out: NewWriter(t.TempDir())}); err == nil {
		t.Error("want an error without a fetcher")
	}
	register(t)
	must(t, Run(context.Background(), &Env{Out: NewWriter(t.TempDir())}))
}

func TestRegisterDuplicate(t *testing.T) {
	register(t, writes("a", "x"))
	defer func() {
		if recover() == nil {
			t.Error("want a panic")
		}
	}()
	Register(writes("a", "y"))
}
