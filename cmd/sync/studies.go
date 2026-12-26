package main

import (
	"github.com/lamurian/blog/internal/pipeline"
	"github.com/lamurian/blog/internal/studies"
)

func init() { pipeline.Register(studies.Source{}) }
