package studies

import (
	"errors"
	"fmt"
	"io"
	"io/fs"
	"os"
	"strings"
	"time"

	"github.com/goccy/go-yaml"
)

// Limits far above any real manuscript file. Without them the YAML parser can
// use all memory on deeply nested input.
const (
	maxSize    = 64 << 10
	maxBrack   = 1000
	maxNesting = 200
)

// parseYAML decodes data. Mappings keep their order, as yaml.MapSlice. The
// errors never quote data, which may hold an address or the target journal.
func parseYAML(data []byte) (v any, err error) {
	s := string(data)
	if strings.Count(s, "[")+strings.Count(s, "{") > maxBrack {
		return nil, errors.New("YAML is nested too deeply")
	}
	for line := range strings.Lines(s) {
		if len(line)-len(strings.TrimLeft(line, " \t-?")) > maxNesting {
			return nil, errors.New("YAML is nested too deeply")
		}
	}
	defer func() {
		if recover() != nil {
			v, err = nil, errors.New("not valid YAML")
		}
	}()
	if err := yaml.UnmarshalWithOptions(data, &v, yaml.UseOrderedMap()); err != nil {
		var ye yaml.Error
		if errors.As(err, &ye) && ye.GetToken() != nil && ye.GetToken().Position != nil {
			return nil, fmt.Errorf("not valid YAML (line %d)", ye.GetToken().Position.Line)
		}
		return nil, errors.New("not valid YAML")
	}
	return v, nil
}

// readFile reads name below dir. It refuses paths and symlinks that leave dir.
func readFile(dir, name string) ([]byte, error) {
	root, err := os.OpenRoot(dir)
	if err != nil {
		return nil, err
	}
	defer root.Close()
	f, err := root.Open(name)
	if errors.Is(err, fs.ErrNotExist) {
		return nil, fmt.Errorf("file is missing: %w", fs.ErrNotExist)
	}
	if err != nil {
		return nil, err
	}
	defer f.Close()
	data, err := io.ReadAll(io.LimitReader(f, maxSize+1))
	if err != nil {
		return nil, err
	}
	if len(data) > maxSize {
		return nil, fmt.Errorf("file is larger than %d bytes", maxSize)
	}
	return data, nil
}

// get returns the value of key if v is a mapping, and nil otherwise.
func get(v any, key string) any {
	m, _ := v.(yaml.MapSlice)
	for _, item := range m {
		if item.Key == key {
			return item.Value
		}
	}
	return nil
}

// scalar returns v as trimmed text, or "" if v is not a single value.
func scalar(v any) string {
	switch v := v.(type) {
	case nil, yaml.MapSlice, []any:
		return ""
	case time.Time:
		return v.Format(time.DateOnly)
	default:
		return strings.TrimSpace(fmt.Sprint(v))
	}
}

// oneLine is scalar with every run of white space collapsed to one space.
func oneLine(v any) string { return strings.Join(strings.Fields(scalar(v)), " ") }

// list returns v as a list: a single value is a list of one.
func list(v any) []any {
	switch v := v.(type) {
	case nil:
		return nil
	case []any:
		return v
	default:
		return []any{v}
	}
}
