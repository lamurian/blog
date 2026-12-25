package main

import (
	"github.com/lamurian/blog/internal/notes"
	"github.com/lamurian/blog/internal/pipeline"
)

func init() { pipeline.Register(notes.Source{}) }
