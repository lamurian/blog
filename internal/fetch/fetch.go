// Package fetch provides source repositories as shallow checkouts in a cache
// directory. It only reads from a repository and configures no remote.
package fetch

import (
	"context"
	"crypto/sha256"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"path"
	"path/filepath"
	"regexp"
	"slices"
	"strings"
	"time"

	"github.com/lamurian/blog/internal/pipeline"
)

var fullSHA = regexp.MustCompile(`^[0-9a-fA-F]{40}$`)

// Fetcher implements pipeline.Fetcher with the git command. It keeps one
// checkout per repository and commit, which it never updates.
type Fetcher struct{ cache string }

// New returns a Fetcher that keeps its checkouts below cacheDir.
func New(cacheDir string) *Fetcher { return &Fetcher{cache: cacheDir} }

// Dir implements pipeline.Fetcher. Errors name neither repo nor ref, because
// the pipeline adds both.
func (f *Fetcher) Dir(ctx context.Context, repo, ref string, kind pipeline.RefKind) (string, string, error) {
	sha, err := resolve(ctx, repo, ref, kind)
	if err != nil {
		return "", "", err
	}
	// The name is for people; the hash keeps equally named repositories apart.
	sum := sha256.Sum256([]byte(repo))
	parent := filepath.Join(f.cache, fmt.Sprintf("%s-%x", path.Base(repo), sum[:8]))
	dir := filepath.Join(parent, sha)
	if complete(dir) {
		return dir, sha, nil
	}
	return checkout(ctx, repo, sha, parent)
}

// resolve returns the commit, or for a SHA the object, that ref names.
func resolve(ctx context.Context, repo, ref string, kind pipeline.RefKind) (string, error) {
	if repo == "" || strings.HasPrefix(repo, "-") {
		return "", errors.New("invalid repository URL")
	}
	// ls-remote takes patterns, so glob characters are rejected too.
	if ref == "" || strings.HasPrefix(ref, "-") || strings.ContainsAny(ref, " \t\r\n*?[]\\^~:") {
		return "", errors.New("invalid ref")
	}
	if ref == "HEAD" && kind != pipeline.RefBranchOK {
		return "", errors.New("HEAD is not pinned; use a tag or a full commit SHA")
	}
	if fullSHA.MatchString(ref) {
		return strings.ToLower(ref), nil
	}

	tag, branch := "refs/tags/"+ref, "refs/heads/"+ref
	patterns := []string{tag, tag + "^{}", branch}
	if ref == "HEAD" {
		patterns = []string{"HEAD"}
	}
	out, err := git(ctx, append([]string{"ls-remote", "--end-of-options", repo}, patterns...)...)
	if err != nil {
		return "", err
	}
	// Patterns also match the end of longer names, so look up exact names.
	refs := map[string]string{}
	for line := range strings.Lines(out) {
		if sha, name, ok := strings.Cut(strings.TrimSpace(line), "\t"); ok {
			refs[name] = sha
		}
	}
	switch {
	case ref == "HEAD" && refs["HEAD"] != "":
		return refs["HEAD"], nil
	case refs[tag+"^{}"] != "": // the commit of an annotated tag
		return refs[tag+"^{}"], nil
	case refs[tag] != "":
		return refs[tag], nil
	case refs[branch] == "":
		return "", errors.New("no such tag or branch in the repository")
	case kind != pipeline.RefBranchOK:
		return "", errors.New("is a branch; use a tag or a full commit SHA")
	}
	return refs[branch], nil
}

// complete reports whether dir is a finished checkout. Only finished ones are
// renamed into place.
func complete(dir string) bool {
	_, err := os.Stat(filepath.Join(dir, ".git", "HEAD"))
	return err == nil
}

// checkout builds the checkout of sha in a temporary directory below parent and
// renames it to the name of its commit.
func checkout(ctx context.Context, repo, sha, parent string) (string, string, error) {
	if err := os.MkdirAll(parent, 0o755); err != nil {
		return "", "", err
	}
	tmp, err := os.MkdirTemp(parent, "tmp-*")
	if err != nil {
		return "", "", err
	}
	defer os.RemoveAll(tmp) // nothing is left after the rename

	for _, args := range [][]string{
		{"init", "--quiet", "--template="},
		{"fetch", "--quiet", "--depth=1", "--no-tags", "--no-recurse-submodules", "--end-of-options", repo, sha},
		{"checkout", "--quiet", "--detach", "FETCH_HEAD^{commit}"},
	} {
		if _, err := git(ctx, append([]string{"-C", tmp}, args...)...); err != nil {
			return "", "", err
		}
	}
	// A given SHA may be that of an annotated tag.
	out, err := git(ctx, "-C", tmp, "rev-parse", "HEAD")
	if err != nil {
		return "", "", err
	}
	commit := strings.TrimSpace(out)
	dir := filepath.Join(parent, commit)
	if err := os.Rename(tmp, dir); err != nil && !complete(dir) {
		return "", "", err
	}
	return dir, commit, nil
}

// repoVars point git at a surrounding repository, for example inside a hook.
var repoVars = []string{
	"GIT_ALTERNATE_OBJECT_DIRECTORIES", "GIT_COMMON_DIR", "GIT_CONFIG", "GIT_DIR",
	"GIT_GRAFT_FILE", "GIT_IMPLICIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_NAMESPACE",
	"GIT_OBJECT_DIRECTORY", "GIT_PREFIX", "GIT_SHALLOW_FILE", "GIT_WORK_TREE",
}

// git runs one git command and returns its standard output. The user's
// configuration still applies, for proxy and CA settings, except where it would
// run code or change the checked out bytes.
func git(ctx context.Context, args ...string) (string, error) {
	var options []string
	for _, c := range []string{
		"core.hooksPath=" + os.DevNull,
		"core.fsmonitor=false",
		"core.autocrlf=false",
		"core.symlinks=false", // a link could point outside the checkout
		"core.eol=lf",
		"submodule.recurse=false",
		"filter.lfs.smudge=",
		"filter.lfs.process=",
		"filter.lfs.required=false",
	} {
		options = append(options, "-c", c)
	}
	cmd := exec.CommandContext(ctx, "git", append(options, args...)...)
	cmd.Env = slices.DeleteFunc(os.Environ(), func(v string) bool {
		name, _, _ := strings.Cut(v, "=")
		return slices.Contains(repoVars, name)
	})
	cmd.Env = append(cmd.Env, "GIT_TERMINAL_PROMPT=0", "GIT_LFS_SKIP_SMUDGE=1")
	cmd.WaitDelay = 5 * time.Second // a helper process may outlive a killed git
	var stdout, stderr strings.Builder
	cmd.Stdout, cmd.Stderr = &stdout, &stderr
	if err := cmd.Run(); err != nil {
		if ctx.Err() != nil {
			err = ctx.Err()
		}
		name := args[0]
		if name == "-C" {
			name = args[2]
		}
		return "", fmt.Errorf("git %s: %w: %s", name, err, strings.TrimSpace(stderr.String()))
	}
	return stdout.String(), nil
}
