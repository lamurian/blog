package pipeline

import (
	"os"
	"path/filepath"
	"testing"
)

func read(t *testing.T, path string) string {
	t.Helper()
	data, err := os.ReadFile(path)
	if err != nil {
		t.Fatal(err)
	}
	return string(data)
}

func must(t *testing.T, err error) {
	t.Helper()
	if err != nil {
		t.Fatal(err)
	}
}

func TestWriterRefusesOutsidePaths(t *testing.T) {
	root := filepath.Join(t.TempDir(), "repo")
	w := NewWriter(root)
	for _, name := range []string{
		"hugo.toml",
		"content/lectures/a.md",
		"content/notes",
		"content/notesx/a.md",
		"content/notes/../lectures/a.md",
		"content/notes/../../../escape",
		"content/notes/../research/a.md",
		"../content/notes/a.md",
		"/content/notes/a.md",
		filepath.Join(root, "content/notes/a.md"),
	} {
		if err := w.Write(name, []byte("x")); err == nil {
			t.Errorf("Write(%q) succeeded", name)
		}
	}
	if _, err := os.Stat(root); !os.IsNotExist(err) {
		t.Errorf("a refused write created files: %v", err)
	}
}

func TestWriterRefusesSymlinks(t *testing.T) {
	// link is the path that becomes a symlink to a directory outside.
	for _, link := range []string{"content", "content/notes", "content/notes/sub", "data"} {
		t.Run(link, func(t *testing.T) {
			root, outside := t.TempDir(), t.TempDir()
			must(t, os.MkdirAll(filepath.Join(outside, "notes"), 0o755))
			keep := filepath.Join(outside, "notes", "keep.md")
			must(t, os.WriteFile(keep, []byte("keep"), 0o644))
			must(t, os.MkdirAll(filepath.Join(root, filepath.Dir(link)), 0o755))
			must(t, os.Symlink(outside, filepath.Join(root, link)))

			w := NewWriter(root)
			name := "content/notes/sub/a.md"
			if link == "data" {
				name = "data/generated/a.json"
			}
			if err := w.Write(name, []byte("x")); err == nil {
				t.Error("Write through a symlink succeeded")
			}
			// A link deeper than the root is removed, not followed.
			err := w.Clear()
			if deeper := link == "content/notes/sub"; deeper != (err == nil) {
				t.Errorf("Clear() = %v", err)
			}
			if got := read(t, keep); got != "keep" {
				t.Errorf("outside file = %q", got)
			}
			entries, err := os.ReadDir(outside)
			must(t, err)
			if len(entries) != 1 {
				t.Errorf("outside directory has %d entries", len(entries))
			}
		})
	}
}

func TestWriterRefusesFileSymlink(t *testing.T) {
	root, target := t.TempDir(), filepath.Join(t.TempDir(), "target")
	must(t, os.WriteFile(target, []byte("keep"), 0o644))
	must(t, os.MkdirAll(filepath.Join(root, "content/notes"), 0o755))
	must(t, os.Symlink(target, filepath.Join(root, "content/notes/a.md")))
	if err := NewWriter(root).Write("content/notes/a.md", []byte("x")); err == nil {
		t.Error("Write to a symlink succeeded")
	}
	if got := read(t, target); got != "keep" {
		t.Errorf("target = %q", got)
	}
}

func TestWriteJSON(t *testing.T) {
	root := t.TempDir()
	must(t, NewWriter(root).WriteJSON("data/generated/a.json", map[string]any{"b": "<a&b>", "a": 1}))
	want := "{\n  \"a\": 1,\n  \"b\": \"<a&b>\"\n}\n"
	if got := read(t, filepath.Join(root, "data/generated/a.json")); got != want {
		t.Errorf("got %q, want %q", got, want)
	}
}
