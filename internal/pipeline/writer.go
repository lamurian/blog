package pipeline

import (
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path"
	"path/filepath"
	"strings"
)

// roots are the only directories a Writer may change.
var roots = []string{"content/notes", "content/research", "data/generated"}

// Writer writes generated files below a repository root.
type Writer struct{ root string }

// NewWriter returns a Writer for the repository at root.
func NewWriter(root string) *Writer { return &Writer{root: root} }

// Write stores data at name, a slash-separated path relative to the repository
// root and inside an output root. It refuses "..", absolute paths and symlinks.
func (w *Writer) Write(name string, data []byte) error {
	inside := false
	for _, r := range roots {
		inside = inside || strings.HasPrefix(name, r+"/")
	}
	if !inside || !fs.ValidPath(name) {
		return fmt.Errorf("write %q: outside the output roots %v", name, roots)
	}
	if err := w.noSymlink(name); err != nil {
		return fmt.Errorf("write %q: %w", name, err)
	}
	full := filepath.Join(w.root, filepath.FromSlash(name))
	if err := os.MkdirAll(filepath.Dir(full), 0o755); err != nil {
		return err
	}
	return os.WriteFile(full, data, 0o644)
}

// WriteJSON writes v as indented JSON with a trailing newline and no HTML
// escaping. A nil slice or map is written as null, so pass an empty one where
// readers expect an array or object.
func (w *Writer) WriteJSON(name string, v any) error {
	var buf bytes.Buffer
	enc := json.NewEncoder(&buf)
	enc.SetEscapeHTML(false)
	enc.SetIndent("", "  ")
	if err := enc.Encode(v); err != nil {
		return fmt.Errorf("write %q: %w", name, err)
	}
	return w.Write(name, buf.Bytes())
}

// Clear removes the three output roots and everything in them. It removes
// nothing if a root, or a directory above it, is a symlink.
func (w *Writer) Clear() error {
	for _, r := range roots {
		if err := w.noSymlink(r); err != nil {
			return fmt.Errorf("clear %q: %w", r, err)
		}
	}
	for _, r := range roots {
		if err := os.RemoveAll(filepath.Join(w.root, filepath.FromSlash(r))); err != nil {
			return err
		}
	}
	return nil
}

// noSymlink fails if any existing part of name below the root is a symlink.
func (w *Writer) noSymlink(name string) error {
	p := w.root
	for part := range strings.SplitSeq(path.Clean(name), "/") {
		p = filepath.Join(p, part)
		info, err := os.Lstat(p)
		if errors.Is(err, fs.ErrNotExist) {
			return nil
		}
		if err != nil {
			return err
		}
		if info.Mode()&fs.ModeSymlink != 0 {
			return fmt.Errorf("%s is a symlink", p)
		}
	}
	return nil
}
