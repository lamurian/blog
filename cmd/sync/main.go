// Command sync fetches the sources named in hugo.toml and writes the generated
// content and data. Run it before hugo.
package main

import (
	"context"
	"errors"
	"flag"
	"fmt"
	"io"
	"maps"
	"os"
	"os/signal"
	"path/filepath"
	"slices"
	"syscall"

	"github.com/lamurian/blog/internal/config"
	"github.com/lamurian/blog/internal/pipeline"
)

// newFetcher is set in init by fetch.go.
var newFetcher func(cacheDir string) pipeline.Fetcher

func main() {
	ctx, stop := signalContext()
	defer stop()
	err := run(ctx, os.Args[1:], os.Stdout, pipeline.Sources())
	switch {
	case errors.Is(err, flag.ErrHelp):
	case err != nil:
		fmt.Fprintln(os.Stderr, "sync:", err)
		stop()
		os.Exit(1)
	}
}

// signalContext is cancelled by Ctrl-C and by the SIGTERM that ends a CI job,
// so that partial output is cleared.
func signalContext() (context.Context, context.CancelFunc) {
	return signal.NotifyContext(context.Background(), os.Interrupt, syscall.SIGTERM)
}

func run(ctx context.Context, args []string, stdout io.Writer, sources []pipeline.Source) error {
	flags := flag.NewFlagSet("sync", flag.ContinueOnError)
	configPath := flags.String("config", "hugo.toml", "Hugo configuration file")
	root := flags.String("root", ".", "repository root to write into")
	cache := flags.String("cache", "", "cache directory (default: the user cache directory)")
	if err := flags.Parse(args); err != nil {
		return err
	}
	if flags.NArg() > 0 {
		return fmt.Errorf("unexpected argument %q", flags.Arg(0))
	}
	cfg, err := config.Load(*configPath)
	if err != nil {
		return err
	}

	info, warnings := map[string][]string{}, map[string][]string{}
	env := &pipeline.Env{
		Config: cfg,
		Out:    pipeline.NewWriter(*root),
		Info:   func(source, msg string) { info[source] = append(info[source], msg) },
		Warn:   func(source, msg string) { warnings[source] = append(warnings[source], msg) },
	}
	if len(sources) > 0 {
		if newFetcher == nil {
			return fmt.Errorf("%d sources registered but no fetcher", len(sources))
		}
		if *cache == "" {
			dir, err := os.UserCacheDir()
			if err != nil {
				return fmt.Errorf("no user cache directory, set -cache: %w", err)
			}
			*cache = filepath.Join(dir, "blog-sync")
		}
		env.Fetch = newFetcher(*cache)
	}

	err = pipeline.RunSources(ctx, env, sources)
	summarize(stdout, sources, info, warnings)
	return err
}

// summarize prints sources by name, information in the order given and
// warnings sorted.
func summarize(w io.Writer, sources []pipeline.Source, info, warnings map[string][]string) {
	fmt.Fprintf(w, "sync: %d sources\n", len(sources))
	names := slices.Collect(maps.Keys(info))
	names = slices.AppendSeq(names, maps.Keys(warnings))
	for _, s := range sources {
		names = append(names, s.Name())
	}
	slices.Sort(names)
	for _, name := range slices.Compact(names) {
		fmt.Fprintln(w, name)
		for _, msg := range info[name] {
			fmt.Fprintf(w, "  %s\n", msg)
		}
		for _, msg := range slices.Sorted(slices.Values(warnings[name])) {
			fmt.Fprintf(w, "  warning: %s\n", msg)
		}
	}
}
