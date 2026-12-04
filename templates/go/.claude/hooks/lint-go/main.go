// Command lint-go is the Stop hook: it lints the packages with uncommitted
// .go changes and blocks the stop on failure. It reads the hook JSON on
// stdin, skips quietly when there is nothing to lint, and always exits 0:
// a block is JSON on stdout, not a status. It has no go.mod check: go run
// starts it only inside a module, and fails before it without one.
//
// It lives under a dot directory so that ./... (go build, vet, golangci-lint)
// skips it; the project's tools never see it.
package main

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"os"
	"os/exec"
	"path"
	"path/filepath"
	"sort"
	"strings"
	"syscall"
	"time"
)

const (
	limit    = 120 * time.Second // a lint that takes longer is skipped
	maxLines = 30

	timeoutStatus = 124 // what timeout(1) exits with when it cuts a command off
)

type input struct {
	StopHookActive bool `json:"stop_hook_active"`
}

func main() {
	var in input
	if json.NewDecoder(os.Stdin).Decode(&in) != nil || in.StopHookActive {
		return
	}
	root := os.Getenv("CLAUDE_PROJECT_DIR")
	if root == "" {
		root = "."
	}
	if !isGitTopLevel(root) {
		return
	}
	dirs := changedDirs(root)
	if len(dirs) == 0 {
		return
	}

	out, failed := lint(root, dirs)
	if !failed {
		return
	}
	reason := "Fix the lint failures before stopping:\n" + firstLines(out, maxLines)
	enc := json.NewEncoder(os.Stdout)
	enc.SetEscapeHTML(false)
	_ = enc.Encode(map[string]string{"decision": "block", "reason": reason}) // nowhere to report a failed write to
}

// isGitTopLevel reports whether dir is the top of a git work tree: the
// hook lints the project's own changes, never those of an enclosing one.
func isGitTopLevel(dir string) bool {
	top, err := git(dir, "rev-parse", "--show-toplevel")
	if err != nil {
		return false
	}
	a, err1 := filepath.EvalSymlinks(strings.TrimSuffix(string(top), "\n")) // only the newline: a name may end in a space
	b, err2 := filepath.EvalSymlinks(dir)
	return err1 == nil && err2 == nil && a == b
}

func git(dir string, args ...string) ([]byte, error) {
	cmd := exec.Command("git", args...) //nolint:gosec // fixed arguments
	cmd.Dir = dir
	return cmd.Output()
}

// changedDirs lists, sorted and once each, the package directories of the
// .go files that differ from HEAD or are untracked, as arguments for the
// linter: "." or "./sub". A deleted file counts for nothing.
func changedDirs(root string) []string {
	seen := map[string]bool{}
	// Without a commit the diff fails; untracked files still count.
	diff, _ := git(root, "diff", "--name-only", "-z", "HEAD", "--", "*.go")
	others, _ := git(root, "ls-files", "--others", "--exclude-standard", "-z", "--", "*.go")
	for _, name := range strings.Split(string(diff)+string(others), "\x00") {
		if name == "" {
			continue
		}
		if info, err := os.Stat(filepath.Join(root, name)); err != nil || !info.Mode().IsRegular() { //nolint:gosec // name comes from git's list of the project's own files
			continue
		}
		d := path.Dir(name)
		if d != "." {
			d = "./" + d
		}
		seen[d] = true
	}
	dirs := make([]string, 0, len(seen))
	for d := range seen {
		dirs = append(dirs, d)
	}
	sort.Strings(dirs)
	return dirs
}

// lint runs golangci-lint, else go vet, on dirs and returns its combined
// output and whether it failed. A linter that cannot start or runs past the
// limit does not count as a failure.
func lint(root string, dirs []string) (out string, failed bool) {
	args := []string{"vet"}
	name := "go"
	if p, err := exec.LookPath("golangci-lint"); err == nil {
		name, args = p, []string{"run"}
	}
	ctx, cancel := context.WithTimeout(context.Background(), limit)
	defer cancel()
	cmd := exec.CommandContext(ctx, name, append(args, dirs...)...) //nolint:gosec // the linter chosen above, with the project's own package directories
	cmd.Dir = root
	var buf bytes.Buffer
	cmd.Stdout, cmd.Stderr = &buf, &buf
	// Past the limit, kill the linter's whole process group, as timeout(1)
	// does: go vet and golangci-lint start children that would outlive it.
	cmd.SysProcAttr = &syscall.SysProcAttr{Setpgid: true}
	cmd.Cancel = func() error { return syscall.Kill(-cmd.Process.Pid, syscall.SIGKILL) }
	// A child may still hold the pipe open after the kill.
	cmd.WaitDelay = 5 * time.Second
	err := cmd.Run()
	var exit *exec.ExitError
	// Status 124 is timeout(1)'s own, which the shell hook skipped.
	if !errors.As(err, &exit) || ctx.Err() != nil || exit.ExitCode() == timeoutStatus {
		return "", false
	}
	return buf.String(), true
}

// firstLines returns the first n lines of s, without its trailing newlines.
func firstLines(s string, n int) string {
	lines := strings.Split(strings.TrimRight(s, "\n"), "\n")
	if len(lines) > n {
		lines = lines[:n]
	}
	return strings.Join(lines, "\n")
}
