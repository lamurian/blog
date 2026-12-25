package sitecheck

import (
	"os"
	"testing"
)

// TestSite checks the built site in SITE_DIR, served under SITE_BASE ("/" when
// unset). SITE_FORBID names a file with one forbidden string per line.
func TestSite(t *testing.T) {
	dir := os.Getenv("SITE_DIR")
	if dir == "" {
		t.Skip("SITE_DIR is not set")
	}
	var forbid *matcher
	if name := os.Getenv("SITE_FORBID"); name != "" {
		list, err := os.ReadFile(name)
		if err != nil {
			t.Fatal(err)
		}
		forbid = newMatcher(string(list))
	}
	faults, err := check(dir, os.Getenv("SITE_BASE"), forbid)
	if err != nil {
		t.Fatal(forbid.redact(err.Error()))
	}
	if r := report(faults, forbid); r != "" {
		t.Error(r)
	}
}
