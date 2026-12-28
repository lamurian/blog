// Command render runs the R code of the lecture chapters with Quarto and
// records what each result was made from. Without arguments it renders every
// chapter; otherwise the chapters whose directories are named.
package main

import (
	"errors"
	"fmt"
	"io/fs"
	"os"
	"os/exec"
	"path"
	"path/filepath"
	"slices"

	"github.com/lamurian/blog/internal/lectures"
)

func main() {
	if err := run(os.Args[1:]); err != nil {
		fmt.Fprintln(os.Stderr, "render:", err)
		os.Exit(1)
	}
}

func run(args []string) error {
	chapters, err := lectures.Chapters(".")
	if err != nil {
		return err
	}
	if len(args) > 0 {
		var chosen []string
		for _, arg := range args {
			name := path.Clean(filepath.ToSlash(arg))
			if !slices.Contains(chapters, name) {
				return fmt.Errorf("%s is not a chapter: it has no %s", arg, lectures.Source)
			}
			chosen = append(chosen, name)
		}
		chapters = chosen
	}
	for _, chapter := range chapters {
		if err := render(chapter); err != nil {
			return fmt.Errorf("%s: %w", chapter, err)
		}
	}
	return nil
}

func render(chapter string) error {
	dir := filepath.FromSlash(chapter)
	// The directory and the record hold only results; a renamed chunk must not
	// leave its old ones behind.
	if err := os.RemoveAll(filepath.Join(dir, "figures")); err != nil {
		return err
	}
	if err := os.Remove(filepath.Join(dir, lectures.Record)); err != nil && !errors.Is(err, fs.ErrNotExist) {
		return err
	}
	cmd := exec.Command("quarto", "render", filepath.Join(dir, lectures.Source))
	cmd.Stdout, cmd.Stderr = os.Stdout, os.Stderr
	// R writes a minus sign as <U+2212> in a locale that cannot show it.
	cmd.Env = append(os.Environ(), "LC_ALL=C.UTF-8", "LANG=C.UTF-8")
	if err := cmd.Run(); err != nil {
		return fmt.Errorf("quarto: %w", err)
	}
	// Several renders at once can make Quarto miss _quarto.yml. It then writes
	// a page of its own, without the figures and the record, and reports success.
	page := filepath.Join(dir, "index.html")
	if _, err := os.Stat(page); err == nil {
		if err := os.Remove(page); err != nil {
			return err
		}
		return errors.New("quarto ignored _quarto.yml, which happens when several renders run at once: render the chapter again")
	}
	return lectures.Stamp(".", chapter)
}
