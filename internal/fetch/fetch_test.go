package fetch

import (
	"context"
	"errors"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"

	"github.com/lamurian/blog/internal/config"
	"github.com/lamurian/blog/internal/pipeline"
)

const branchError = "is a branch; use a tag or a full commit SHA"

// repo is a local source repository with two commits. The first has the tags
// "light" and "annotated" and the branch "old"; "main" is at the second.
type repo struct {
	dir, first, second string
}

func run(t *testing.T, dir string, args ...string) string {
	t.Helper()
	out, err := exec.Command("git", append([]string{"-C", dir}, args...)...).CombinedOutput()
	if err != nil {
		t.Fatalf("git %v: %v: %s", args, err, out)
	}
	return strings.TrimSpace(string(out))
}

func commit(t *testing.T, dir, text string) string {
	t.Helper()
	if err := os.WriteFile(filepath.Join(dir, "file.txt"), []byte(text), 0o644); err != nil {
		t.Fatal(err)
	}
	run(t, dir, "add", "file.txt")
	run(t, dir, "commit", "--quiet", "-m", text)
	return run(t, dir, "rev-parse", "HEAD")
}

func newRepo(t *testing.T) repo {
	t.Helper()
	for name, value := range map[string]string{
		"GIT_CONFIG_GLOBAL":   os.DevNull,
		"GIT_CONFIG_NOSYSTEM": "1",
		"GIT_AUTHOR_NAME":     "Test",
		"GIT_AUTHOR_EMAIL":    "test",
		"GIT_COMMITTER_NAME":  "Test",
		"GIT_COMMITTER_EMAIL": "test",
	} {
		t.Setenv(name, value)
	}
	r := repo{dir: t.TempDir()}
	run(t, r.dir, "init", "--quiet", "--initial-branch=main")
	r.first = commit(t, r.dir, "one")
	run(t, r.dir, "tag", "light")
	run(t, r.dir, "tag", "-a", "-m", "release", "annotated")
	run(t, r.dir, "branch", "old")
	r.second = commit(t, r.dir, "two")
	return r
}

// check fetches ref and verifies the commit and the checked out file.
func check(t *testing.T, f *Fetcher, url, ref string, kind pipeline.RefKind, sha, text string) string {
	t.Helper()
	dir, got, err := f.Dir(context.Background(), url, ref, kind)
	if err != nil {
		t.Fatalf("Dir(%q): %v", ref, err)
	}
	if got != sha {
		t.Errorf("Dir(%q) sha = %s, want %s", ref, got, sha)
	}
	data, err := os.ReadFile(filepath.Join(dir, "file.txt"))
	if err != nil || string(data) != text {
		t.Errorf("Dir(%q) file = %q, %v, want %q", ref, data, err, text)
	}
	return dir
}

func TestRefs(t *testing.T) {
	r := newRepo(t)
	object := run(t, r.dir, "rev-parse", "annotated") // the tag object itself
	f := New(t.TempDir())
	for _, url := range []string{r.dir, "file://" + r.dir} {
		for _, kind := range []pipeline.RefKind{pipeline.RefPinned, pipeline.RefBranchOK} {
			check(t, f, url, "light", kind, r.first, "one")
			check(t, f, url, "annotated", kind, r.first, "one")
			check(t, f, url, r.first, kind, r.first, "one")
			check(t, f, url, strings.ToUpper(r.second), kind, r.second, "two")
			check(t, f, url, object, kind, r.first, "one")
		}
		check(t, f, url, "main", pipeline.RefBranchOK, r.second, "two")
		check(t, f, url, "old", pipeline.RefBranchOK, r.first, "one")
		check(t, f, url, "HEAD", pipeline.RefBranchOK, r.second, "two")
	}
}

func TestShallowWithoutRemote(t *testing.T) {
	r := newRepo(t)
	dir := check(t, New(t.TempDir()), "file://"+r.dir, "main", pipeline.RefBranchOK, r.second, "two")
	if got := run(t, dir, "rev-list", "--count", "HEAD"); got != "1" {
		t.Errorf("commits = %s, want 1", got)
	}
	if got := run(t, dir, "remote", "-v"); got != "" {
		t.Errorf("remotes = %q, want none", got)
	}
	if got := run(t, r.dir, "status", "--porcelain"); got != "" {
		t.Errorf("source modified: %q", got)
	}
}

// study fetches one pinned ref as a study would, to see the error a user sees.
type study struct{ repo, ref string }

func (study) Name() string { return "studies" }

func (s study) Run(ctx context.Context, env *pipeline.Env) error {
	_, _, err := env.Fetch.Dir(ctx, s.repo, s.ref, pipeline.RefPinned)
	return err
}

func TestPinnedRejects(t *testing.T) {
	r := newRepo(t)
	for ref, want := range map[string]string{
		"main":      branchError,
		"old":       branchError,
		"HEAD":      "use a tag or a full commit SHA",
		"x-v0.1.1":  "no such tag or branch",
		"ligh*":     "invalid ref",
		"--all":     "invalid ref",
		r.first[:8]: "no such tag or branch",
	} {
		env := &pipeline.Env{
			Config: &config.Config{},
			Fetch:  New(t.TempDir()),
			Out:    pipeline.NewWriter(t.TempDir()),
		}
		err := pipeline.RunSources(context.Background(), env, []pipeline.Source{study{r.dir, ref}})
		if err == nil || !strings.Contains(err.Error(), want) || !strings.Contains(err.Error(), " at "+ref+": ") {
			t.Errorf("ref %q: err = %v, want %q and the ref", ref, err, want)
		}
	}
}

func TestInvalidRepo(t *testing.T) {
	for _, url := range []string{"", "--upload-pack=false"} {
		if _, _, err := New(t.TempDir()).Dir(context.Background(), url, "main", pipeline.RefBranchOK); err == nil {
			t.Errorf("repo %q accepted", url)
		}
	}
}

func TestTagBeforeBranch(t *testing.T) {
	r := newRepo(t)
	run(t, r.dir, "branch", "light") // at the second commit
	f := New(t.TempDir())
	check(t, f, r.dir, "light", pipeline.RefPinned, r.first, "one")
	check(t, f, r.dir, "light", pipeline.RefBranchOK, r.first, "one")
}

func TestReuse(t *testing.T) {
	r := newRepo(t)
	cache := t.TempDir()
	tagged := check(t, New(cache), r.dir, "light", pipeline.RefPinned, r.first, "one")
	head := check(t, New(cache), r.dir, "HEAD", pipeline.RefBranchOK, r.second, "two")
	if tagged == head {
		t.Fatal("two commits share a directory")
	}
	marker := filepath.Join(tagged, "marker")
	if err := os.WriteFile(marker, nil, 0o644); err != nil {
		t.Fatal(err)
	}
	if again := check(t, New(cache), r.dir, "light", pipeline.RefPinned, r.first, "one"); again != tagged {
		t.Errorf("dir = %s, want %s", again, tagged)
	}
	if _, err := os.Stat(marker); err != nil {
		t.Errorf("checkout was rebuilt: %v", err)
	}
	// A cached SHA needs no repository at all.
	if err := os.RemoveAll(r.dir); err != nil {
		t.Fatal(err)
	}
	check(t, New(cache), r.dir, r.first, pipeline.RefPinned, r.first, "one")
}

func TestFailureLeavesNothing(t *testing.T) {
	r := newRepo(t)
	cache := t.TempDir()
	_, _, err := New(cache).Dir(context.Background(), r.dir, strings.Repeat("1", 40), pipeline.RefPinned)
	if err == nil || !strings.Contains(err.Error(), "git fetch") {
		t.Fatalf("err = %v", err)
	}
	if left, _ := filepath.Glob(filepath.Join(cache, "*", "*")); len(left) != 0 {
		t.Errorf("left in cache: %v", left)
	}
}

func TestIgnoresSurroundingRepositoryAndHooks(t *testing.T) {
	r := newRepo(t)
	hooks, ran := t.TempDir(), filepath.Join(t.TempDir(), "ran")
	script := "#!/bin/sh\ntouch '" + ran + "'\n"
	if err := os.WriteFile(filepath.Join(hooks, "post-checkout"), []byte(script), 0o755); err != nil {
		t.Fatal(err)
	}
	global := filepath.Join(t.TempDir(), "gitconfig")
	text := "[core]\n\thooksPath = " + hooks + "\n\tautocrlf = true\n"
	if err := os.WriteFile(global, []byte(text), 0o644); err != nil {
		t.Fatal(err)
	}
	t.Setenv("GIT_CONFIG_GLOBAL", global)
	for _, name := range []string{"GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_OBJECT_DIRECTORY"} {
		t.Setenv(name, filepath.Join(t.TempDir(), "elsewhere"))
	}
	check(t, New(t.TempDir()), r.dir, "light", pipeline.RefPinned, r.first, "one")
	if _, err := os.Stat(ran); !errors.Is(err, os.ErrNotExist) {
		t.Errorf("hook ran: %v", err)
	}
}

func TestSymlinksAreTextFiles(t *testing.T) {
	r := newRepo(t)
	secret := filepath.Join(t.TempDir(), "secret")
	if err := os.WriteFile(secret, []byte("outside"), 0o644); err != nil {
		t.Fatal(err)
	}
	links := map[string]string{"absolute": secret, "parent": "../.."}
	for name, target := range links {
		if err := os.Symlink(target, filepath.Join(r.dir, name)); err != nil {
			t.Fatal(err)
		}
		run(t, r.dir, "add", name)
	}
	run(t, r.dir, "commit", "--quiet", "-m", "links")

	dir, _, err := New(t.TempDir()).Dir(context.Background(), r.dir, "main", pipeline.RefBranchOK)
	if err != nil {
		t.Fatal(err)
	}
	for name, target := range links {
		file := filepath.Join(dir, name)
		info, err := os.Lstat(file)
		if err != nil {
			t.Fatal(err)
		}
		if !info.Mode().IsRegular() {
			t.Errorf("%s: mode = %v, want a regular file", name, info.Mode())
			continue
		}
		if data, err := os.ReadFile(file); err != nil || string(data) != target {
			t.Errorf("%s = %q, %v, want %q", name, data, err, target)
		}
	}
}

func TestCancelled(t *testing.T) {
	r := newRepo(t)
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	_, _, err := New(t.TempDir()).Dir(ctx, r.dir, "main", pipeline.RefBranchOK)
	if !errors.Is(err, context.Canceled) {
		t.Errorf("err = %v", err)
	}
}
