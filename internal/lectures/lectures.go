// Package lectures ties a rendered lecture chapter to what it was rendered
// from. Rendering leaves chunks.json beside the chapter; Stamp adds the hashes
// of the chapter's sources and results to it, and Check compares them.
// Undeclared compares the data files a chapter reads with the data its course
// lists for it, which is what the chapter's page shows to the reader.
package lectures

import (
	"bytes"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"maps"
	"os"
	"path"
	"path/filepath"
	"regexp"
	"slices"
	"strings"

	"github.com/goccy/go-yaml"
)

// Dir holds the courses, relative to the root of the repository.
const Dir = "content/lectures"

// Source and Record are the files of a chapter that rendering starts from and
// writes its record to.
const (
	Source = "index.qmd"
	Record = "chunks.json"
)

// shared lists what every chapter is rendered from, besides its own source and
// the directory "files" of its course, if it has one.
var shared = []string{"_quarto.yml", "quarto", "renv.lock", Dir + "/data"}

type record struct {
	Chunks map[string]json.RawMessage `json:"chunks"`
	Hashes map[string]string          `json:"hashes"`
}

// Chapters returns the chapters that have a source, as slash-separated paths
// relative to root, in order.
func Chapters(root string) ([]string, error) {
	var found []string
	err := filepath.WalkDir(filepath.Join(root, filepath.FromSlash(Dir)), func(name string, d fs.DirEntry, err error) error {
		if err != nil || d.IsDir() || d.Name() != Source {
			return err
		}
		rel, err := filepath.Rel(root, filepath.Dir(name))
		found = append(found, filepath.ToSlash(rel))
		return err
	})
	return found, err
}

// Stamp records the current hashes of a chapter that was just rendered.
func Stamp(root, chapter string) error {
	name := filepath.Join(root, filepath.FromSlash(chapter), Record)
	rec, err := read(name)
	if errors.Is(err, fs.ErrNotExist) {
		rec = record{Chunks: map[string]json.RawMessage{}}
	} else if err != nil {
		return err
	}
	if rec.Hashes, err = hashes(root, chapter); err != nil {
		return err
	}
	var out bytes.Buffer
	enc := json.NewEncoder(&out)
	enc.SetEscapeHTML(false)
	enc.SetIndent("", "  ")
	if err := enc.Encode(rec); err != nil {
		return err
	}
	return os.WriteFile(name, out.Bytes(), 0o644)
}

// Check returns the files of a chapter that changed since it was rendered.
func Check(root, chapter string) ([]string, error) {
	rec, err := read(filepath.Join(root, filepath.FromSlash(chapter), Record))
	if errors.Is(err, fs.ErrNotExist) {
		return []string{chapter + "/" + Record + " (missing)"}, nil
	}
	if err != nil {
		return nil, err
	}
	now, err := hashes(root, chapter)
	if err != nil {
		return nil, err
	}
	var changed []string
	for name, hash := range now {
		if rec.Hashes[name] != hash {
			changed = append(changed, name)
		}
	}
	for name := range rec.Hashes {
		if _, ok := now[name]; !ok {
			changed = append(changed, name+" (missing)")
		}
	}
	slices.Sort(changed)
	return changed, nil
}

func read(name string) (record, error) {
	var rec record
	data, err := os.ReadFile(name)
	if err != nil {
		return rec, err
	}
	if err := json.Unmarshal(data, &rec); err != nil {
		return rec, fmt.Errorf("%s: %w", name, err)
	}
	return rec, nil
}

// hashes maps each source and result of a chapter to its hash. A file that
// does not exist is left out.
func hashes(root, chapter string) (map[string]string, error) {
	sums := map[string]string{}
	own := []string{path.Join(path.Dir(chapter), "files"), path.Join(chapter, Source), path.Join(chapter, "index.md"), path.Join(chapter, "figures")}
	for _, name := range slices.Concat(shared, own) {
		found, err := hashTree(root, name)
		if err != nil {
			return nil, err
		}
		maps.Copy(sums, found)
	}
	return sums, nil
}

func hashTree(root, name string) (map[string]string, error) {
	sums := map[string]string{}
	err := filepath.WalkDir(filepath.Join(root, filepath.FromSlash(name)), func(file string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		// Editors and file managers leave dot files behind.
		if d.IsDir() || strings.HasPrefix(d.Name(), ".") {
			return nil
		}
		data, err := os.ReadFile(file)
		if err != nil {
			return err
		}
		rel, err := filepath.Rel(root, file)
		if err != nil {
			return err
		}
		// Git may check text files out with Windows line ends.
		sum := sha256.Sum256(bytes.ReplaceAll(data, []byte("\r\n"), []byte("\n")))
		sums[filepath.ToSlash(rel)] = hex.EncodeToString(sum[:])
		return nil
	})
	if errors.Is(err, fs.ErrNotExist) {
		return sums, nil
	}
	return sums, err
}

// dataFile finds the data files that a chapter's source reads: those shared by
// the courses and those of its own course.
var dataFile = regexp.MustCompile(`"\.\./(?:\.\./data|files)/([A-Za-z0-9_-]+)\.(?:csv|json)"`)

// Undeclared returns the data files that a chapter reads and that its course
// does not list for it under params.parts, each by its name without the ending,
// which is its key in data/lectures/datasets.yaml.
func Undeclared(root, chapter string) ([]string, error) {
	dir := filepath.Join(root, filepath.FromSlash(chapter))
	source, err := os.ReadFile(filepath.Join(dir, Source))
	if err != nil {
		return nil, err
	}
	index := filepath.Join(filepath.Dir(dir), "_index.md")
	text, err := os.ReadFile(index)
	if err != nil {
		return nil, err
	}
	_, rest, found := bytes.Cut(text, []byte("---\n"))
	front, _, closed := bytes.Cut(rest, []byte("\n---"))
	if !found || !closed {
		return nil, fmt.Errorf("%s: no front matter", index)
	}
	var course struct {
		Params struct {
			Parts []struct {
				Chapters []struct {
					Dir  string
					Data []string
				}
			}
		}
	}
	if err := yaml.Unmarshal(front, &course); err != nil {
		return nil, fmt.Errorf("%s: %w", index, err)
	}
	var declared []string
	for _, part := range course.Params.Parts {
		for _, c := range part.Chapters {
			if c.Dir == path.Base(chapter) {
				declared = c.Data
			}
		}
	}
	var missing []string
	for _, m := range dataFile.FindAllSubmatch(source, -1) {
		if key := string(m[1]); !slices.Contains(declared, key) && !slices.Contains(missing, key) {
			missing = append(missing, key)
		}
	}
	return missing, nil
}
