// Command format-go is the PostToolUse (Edit|Write|MultiEdit) hook: it gofmts
// the edited .go file when the file is inside the project. It reads the hook
// JSON on stdin and never fails the hook: every problem is a quiet exit 0.
//
// It lives under a dot directory so that ./... (go build, vet, golangci-lint)
// skips it; the project's tools never see it.
package main

import (
	"bytes"
	"encoding/json"
	"go/format"
	"go/parser"
	"go/token"
	"os"
	"path/filepath"
	"strings"
)

type input struct {
	ToolInput struct {
		FilePath string `json:"file_path"`
	} `json:"tool_input"`
}

func main() {
	var in input
	if json.NewDecoder(os.Stdin).Decode(&in) != nil {
		return
	}
	file := in.ToolInput.FilePath
	if !strings.HasSuffix(file, ".go") {
		return
	}
	if reformat(file) {
		msg := "gofmt reformatted " + file + "; re-read it before editing it again."
		out := map[string]any{"hookSpecificOutput": map[string]string{
			"hookEventName":     "PostToolUse",
			"additionalContext": msg,
		}}
		enc := json.NewEncoder(os.Stdout)
		enc.SetEscapeHTML(false)
		_ = enc.Encode(out) // nowhere to report a failed write to
	}
}

// reformat rewrites file with gofmt's formatting and reports whether that
// changed it. It touches only an existing regular file whose directory is
// inside the project, and leaves a file that does not parse as it is.
func reformat(file string) bool {
	info, err := os.Stat(file)
	if err != nil || !info.Mode().IsRegular() {
		return false
	}
	root := os.Getenv("CLAUDE_PROJECT_DIR")
	if root == "" {
		root = "."
	}
	root, err = filepath.EvalSymlinks(root)
	if err != nil {
		return false
	}
	root, err = filepath.Abs(root)
	if err != nil {
		return false
	}
	dir, err := filepath.EvalSymlinks(filepath.Dir(file))
	if err != nil {
		return false
	}
	dir, err = filepath.Abs(dir)
	if err != nil {
		return false
	}
	// The separator keeps /proj-other out of /proj.
	if dir != root && !strings.HasPrefix(dir, strings.TrimSuffix(root, string(filepath.Separator))+string(filepath.Separator)) {
		return false
	}

	before, err := os.ReadFile(file) //nolint:gosec // the file the hook was told about, checked above
	if err != nil {
		return false
	}
	// format.Source also accepts a fragment with no package clause, which
	// gofmt -w rejects: parse the whole file first.
	if _, err := parser.ParseFile(token.NewFileSet(), file, before, parser.ParseComments); err != nil {
		return false
	}
	after, err := format.Source(before)
	if err != nil || bytes.Equal(before, after) {
		return false
	}
	return overwrite(file, before, after)
}

// overwrite writes data into the file itself, as gofmt -w does, so that a
// symlink stays a link, its target is formatted, and a file that is not
// writable stays as it is. It first saves orig in a backup beside the file
// and restores orig if the write fails. The backup is removed unless the
// restore fails too: then it holds the only complete copy, as gofmt -w
// leaves its own. It reports whether the file now holds data.
func overwrite(file string, orig, data []byte) bool {
	backup, err := os.CreateTemp(filepath.Dir(file), ".format-go-*")
	if err != nil {
		return false
	}
	keep := false
	defer func() {
		if !keep {
			os.Remove(backup.Name()) //nolint:errcheck,gosec // best effort: nothing else to do about it
		}
	}()
	_, werr := backup.Write(orig)
	if cerr := backup.Close(); werr != nil || cerr != nil {
		return false
	}

	f, err := os.OpenFile(file, os.O_WRONLY|os.O_TRUNC, 0) //nolint:gosec // as above
	if err != nil {
		return false
	}
	_, werr = f.Write(data)
	if cerr := f.Close(); werr == nil && cerr == nil {
		return true
	}
	// The file exists, so WriteFile leaves its mode as it is.
	if os.WriteFile(file, orig, 0) != nil { //nolint:gosec // as above
		keep = true
	}
	return false
}
