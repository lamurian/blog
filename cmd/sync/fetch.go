package main

import (
	"github.com/lamurian/blog/internal/fetch"
	"github.com/lamurian/blog/internal/pipeline"
)

func init() {
	newFetcher = func(cacheDir string) pipeline.Fetcher { return fetch.New(cacheDir) }
}
