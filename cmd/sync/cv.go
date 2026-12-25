package main

import (
	"os"

	"github.com/lamurian/blog/internal/cv"
	"github.com/lamurian/blog/internal/pipeline"
)

func init() {
	pipeline.Register(cv.Source{Title: func() (string, error) {
		return cv.SiteTitle(cv.ConfigPath(os.Args[1:]))
	}})
}
