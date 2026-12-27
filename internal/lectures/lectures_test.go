package lectures

import (
	"os"
	"path/filepath"
	"slices"
	"testing"
)

// TestRendered fails when a chapter of this repository was not rendered again
// after its text, code, data or settings changed.
func TestRendered(t *testing.T) {
	const root = "../.."
	chapters, err := Chapters(root)
	if err != nil {
		t.Fatal(err)
	}
	for _, chapter := range chapters {
		changed, err := Check(root, chapter)
		if err != nil {
			t.Error(err)
			continue
		}
		for _, name := range changed {
			t.Errorf("%s: %s changed since it was rendered; run: mise run render", chapter, name)
		}
	}
}

func TestCheck(t *testing.T) {
	const chapter = Dir + "/course/a"
	tests := []struct {
		name   string
		change func(write func(name, text string), remove func(name string))
		want   []string
	}{
		{"nothing", func(func(string, string), func(string)) {}, nil},
		{"line ends", func(w func(string, string), _ func(string)) { w(Dir+"/data/d.csv", "a\r\n1\r\n") }, nil},
		{"dot file", func(w func(string, string), _ func(string)) { w(Dir+"/data/.DS_Store", "x") }, nil},
		{"source", func(w func(string, string), _ func(string)) { w(chapter+"/index.qmd", "x") }, []string{chapter + "/index.qmd"}},
		{"data", func(w func(string, string), _ func(string)) { w(Dir+"/data/d.csv", "a\n2\n") }, []string{Dir + "/data/d.csv"}},
		{"files of the course", func(w func(string, string), _ func(string)) { w(Dir+"/course/files/e.csv", "2") }, []string{Dir + "/course/files/e.csv"}},
		{"files of another course", func(w func(string, string), _ func(string)) { w(Dir+"/other/files/e.csv", "2") }, nil},
		{"settings", func(w func(string, string), _ func(string)) { w("_quarto.yml", "x") }, []string{"_quarto.yml"}},
		{"result", func(w func(string, string), _ func(string)) { w(chapter+"/index.md", "x") }, []string{chapter + "/index.md"}},
		{"new figure", func(w func(string, string), _ func(string)) { w(chapter+"/figures/b.svg", "x") }, []string{chapter + "/figures/b.svg"}},
		{"lost figure", func(_ func(string, string), r func(string)) { r(chapter + "/figures/a.svg") }, []string{chapter + "/figures/a.svg (missing)"}},
		{"lost record", func(_ func(string, string), r func(string)) { r(chapter + "/chunks.json") }, []string{chapter + "/chunks.json (missing)"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			root := t.TempDir()
			write := func(name, text string) {
				t.Helper()
				file := filepath.Join(root, name)
				if err := os.MkdirAll(filepath.Dir(file), 0o755); err != nil {
					t.Fatal(err)
				}
				if err := os.WriteFile(file, []byte(text), 0o644); err != nil {
					t.Fatal(err)
				}
			}
			remove := func(name string) {
				t.Helper()
				if err := os.Remove(filepath.Join(root, name)); err != nil {
					t.Fatal(err)
				}
			}
			write("_quarto.yml", "project:")
			write(Dir+"/data/d.csv", "a\n1\n")
			write(chapter+"/index.qmd", "text")
			write(chapter+"/index.md", "text")
			write(chapter+"/figures/a.svg", "<svg/>")
			write(chapter+"/chunks.json", `{"chunks":{"a":{"code":"x <- 1"}}}`)
			write(Dir+"/course/b/index.md", "no source")

			chapters, err := Chapters(root)
			if err != nil || !slices.Equal(chapters, []string{chapter}) {
				t.Fatalf("Chapters = %q, %v", chapters, err)
			}
			if err := Stamp(root, chapter); err != nil {
				t.Fatal(err)
			}
			tt.change(write, remove)
			got, err := Check(root, chapter)
			if err != nil {
				t.Fatal(err)
			}
			if !slices.Equal(got, tt.want) {
				t.Errorf("Check = %q, want %q", got, tt.want)
			}
		})
	}
}
