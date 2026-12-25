package mathconv

import (
	"os"
	"strings"
	"testing"
)

// The math in the shared fixtures comes out as their expected notes have it.
func TestConvertFixtures(t *testing.T) {
	for _, tt := range []struct {
		path string
		math bool
	}{
		{"Resources/fixture-linear-model.md", true},
		{"Projects/fixture-survey-costs.md", false},
	} {
		src, err := os.ReadFile("../../testdata/sources/notes/" + tt.path)
		if err != nil {
			t.Fatal(err)
		}
		name := tt.path[strings.Index(tt.path, "/")+1:]
		want, err := os.ReadFile("../../testdata/site/content/notes/" + name)
		if err != nil {
			t.Fatal(err)
		}
		out, math := Convert(string(src))
		if math != tt.math {
			t.Errorf("%s: math = %v, want %v", tt.path, math, tt.math)
		}
		for _, line := range strings.Split(out, "\n") {
			if strings.ContainsAny(line, `$\`) && !strings.Contains(line, "](") && !strings.Contains(string(want), line+"\n") {
				t.Errorf("%s: line not in the expected note: %q", tt.path, line)
			}
		}
	}
}
