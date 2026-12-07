// Tests for the Claude Code hooks of templates/go. Each test copies the
// template into a temporary project and runs the command settings.json
// names for the hook's event, as Claude Code does: through a shell, in the
// project directory, with CLAUDE_PROJECT_DIR set and the hook's JSON on
// stdin. They need go and git; they use no network.
package hooks

import (
	"bytes"
	"encoding/json"
	"fmt"
	"io/fs"
	"net"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"
)

const templateDir = "../../templates/go"

func TestMain(m *testing.M) {
	if err := isolate(); err != nil {
		fmt.Fprintln(os.Stderr, "isolating the tests:", err)
		os.Exit(1)
	}
	os.Exit(m.Run())
}

func isolate() error {
	for _, name := range []string{"GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_COMMON_DIR",
		"GIT_OBJECT_DIRECTORY", "GIT_ALTERNATE_OBJECT_DIRECTORIES", "GIT_PREFIX"} {
		if err := os.Unsetenv(name); err != nil {
			return err
		}
	}
	env := map[string]string{
		"GIT_CONFIG_GLOBAL":   "/dev/null",
		"GIT_CONFIG_NOSYSTEM": "1",
		// A hook's go run must not fetch a toolchain or a module.
		"GOTOOLCHAIN": "local",
		"GOFLAGS":     "-mod=readonly",
	}

	ln, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		return err
	}
	go func() {
		for {
			conn, err := ln.Accept()
			if err != nil {
				return
			}
			_ = conn.Close() // dropping it is the point; a close error changes nothing
		}
	}()
	for _, name := range []string{"HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY", "http_proxy", "https_proxy", "all_proxy"} {
		env[name] = "http://" + ln.Addr().String()
	}
	for _, name := range []string{"NO_PROXY", "no_proxy"} {
		env[name] = "localhost,127.0.0.1,::1"
	}
	for name, value := range env {
		if err := os.Setenv(name, value); err != nil {
			return err
		}
	}
	return nil
}

// toolPath returns a bin directory holding only the programs the hooks
// need, so that a machine's golangci-lint cannot change which linter a test
// reaches. The shell hooks need the coreutils names; the Go ones, only go
// and git.
func toolPath(t *testing.T) string {
	t.Helper()
	bin := t.TempDir()
	for _, name := range []string{"sh", "go", "gofmt", "git", "jq", "dirname", "sort", "head", "timeout", "cat", "cksum"} {
		p, err := exec.LookPath(name)
		if err != nil {
			continue
		}
		if err := os.Symlink(p, filepath.Join(bin, name)); err != nil {
			t.Fatal(err)
		}
	}
	return bin
}

// stubLinter puts a golangci-lint in front of PATH that records its
// arguments in the file it returns, prints out and exits with status.
func stubLinter(t *testing.T, out string, status int) (dir, argsFile string) {
	t.Helper()
	dir = t.TempDir()
	argsFile = filepath.Join(dir, "args")
	script := fmt.Sprintf("#!/bin/sh\nprintf '%%s\\n' \"$@\" >%q\ncat <<'EOF'\n%sEOF\nexit %d\n", argsFile, out, status)
	if err := os.WriteFile(filepath.Join(dir, "golangci-lint"), []byte(script), 0o755); err != nil { //nolint:gosec // an executable stub in a temp dir
		t.Fatal(err)
	}
	return dir, argsFile
}

type project struct {
	dir  string
	path string // PATH for the hooks
}

// newProject copies the template into a git repository with one commit.
func newProject(t *testing.T) *project { return newProjectNamed(t, "proj") }

func newProjectNamed(t *testing.T, name string) *project {
	t.Helper()
	root, err := filepath.EvalSymlinks(t.TempDir())
	if err != nil {
		t.Fatal(err)
	}
	p := &project{dir: filepath.Join(root, name), path: toolPath(t)}
	err = filepath.WalkDir(templateDir, func(src string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		rel, err := filepath.Rel(templateDir, src)
		if err != nil {
			return err
		}
		dst := filepath.Join(p.dir, rel)
		if d.IsDir() {
			return os.MkdirAll(dst, 0o755) //nolint:gosec // a temp dir
		}
		info, err := d.Info()
		if err != nil {
			return err
		}
		b, err := os.ReadFile(src) //nolint:gosec // the template's own files
		if err != nil {
			return err
		}
		return os.WriteFile(dst, b, info.Mode().Perm())
	})
	if err != nil {
		t.Fatal(err)
	}
	p.git(t, "init", "-q")
	p.commit(t)
	return p
}

func (p *project) git(t *testing.T, args ...string) {
	t.Helper()
	cmd := exec.Command("git", append([]string{"-c", "user.name=test", "-c", "user.email=test@example.invalid", "-c", "commit.gpgsign=false"}, args...)...) //nolint:gosec // test-controlled arguments
	cmd.Dir = p.dir
	cmd.Env = append(os.Environ(), "PATH="+p.path)
	if out, err := cmd.CombinedOutput(); err != nil {
		t.Fatalf("git %v: %v\n%s", args, err, out)
	}
}

func (p *project) commit(t *testing.T) {
	t.Helper()
	p.git(t, "add", ".")
	p.git(t, "commit", "-q", "-m", "state")
}

func (p *project) write(t *testing.T, rel, content string) string {
	t.Helper()
	full := filepath.Join(p.dir, rel)
	if err := os.MkdirAll(filepath.Dir(full), 0o755); err != nil { //nolint:gosec // a temp dir
		t.Fatal(err)
	}
	if err := os.WriteFile(full, []byte(content), 0o600); err != nil {
		t.Fatal(err)
	}
	return full
}

func (p *project) read(t *testing.T, rel string) string {
	t.Helper()
	b, err := os.ReadFile(filepath.Join(p.dir, rel))
	if err != nil {
		t.Fatal(err)
	}
	return string(b)
}

type settings struct {
	Hooks map[string][]struct {
		Matcher string
		Hooks   []struct {
			Type    string
			Command string
			Timeout int
		}
	}
}

// command returns the matcher, command and timeout of the one hook that
// settings.json registers for event.
func (p *project) command(t *testing.T, event string) (matcher, command string, timeout int) {
	t.Helper()
	var s settings
	if err := json.Unmarshal([]byte(p.read(t, ".claude/settings.json")), &s); err != nil {
		t.Fatal(err)
	}
	groups := s.Hooks[event]
	if len(groups) != 1 || len(groups[0].Hooks) != 1 || groups[0].Hooks[0].Type != "command" {
		t.Fatalf("settings.json: want one command hook for %s, got %+v", event, groups)
	}
	return groups[0].Matcher, groups[0].Hooks[0].Command, groups[0].Hooks[0].Timeout
}

// run starts the hook for event as Claude Code does and returns its stdout.
// A hook must exit 0 whatever happens, so any other status fails the test.
func (p *project) run(t *testing.T, event, stdin string, extraPath ...string) string {
	t.Helper()
	_, command, _ := p.command(t, event)
	cmd := exec.Command("sh", "-c", command) //nolint:gosec // the command is the template's own
	cmd.Dir = p.dir
	cmd.Env = append(os.Environ(), "CLAUDE_PROJECT_DIR="+p.dir,
		"PATH="+strings.Join(append(extraPath, p.path), string(os.PathListSeparator)))
	cmd.Stdin = strings.NewReader(stdin)
	var stdout, stderr bytes.Buffer
	cmd.Stdout, cmd.Stderr = &stdout, &stderr
	if err := cmd.Run(); err != nil {
		t.Fatalf("hook %q failed: %v\nstderr:\n%s", command, err, stderr.String())
	}
	return stdout.String()
}

func TestSettings(t *testing.T) {
	p := newProject(t)
	tests := []struct {
		event, matcher string
		timeout        int
	}{
		{"PostToolUse", "Edit|Write|MultiEdit", 0},
		{"Stop", "", 150},
	}
	for _, tc := range tests {
		t.Run(tc.event, func(t *testing.T) {
			matcher, _, timeout := p.command(t, tc.event)
			if matcher != tc.matcher || timeout != tc.timeout {
				t.Errorf("matcher %q timeout %d, want %q and %d", matcher, timeout, tc.matcher, tc.timeout)
			}
		})
	}
}

const (
	unformatted = "package x\nfunc F(  ) {\n}\n"
	formatted   = "package x\n\nfunc F() {\n}\n"
)

func editInput(file string) string {
	b, err := json.Marshal(map[string]any{
		"hook_event_name": "PostToolUse",
		"tool_name":       "Write",
		"tool_input":      map[string]any{"file_path": file},
	})
	if err != nil {
		panic(err)
	}
	return string(b)
}

func TestFormat(t *testing.T) {
	const event = "PostToolUse"

	t.Run("reformats a changed .go file and says so", func(t *testing.T) {
		p := newProject(t)
		file := p.write(t, "x.go", unformatted)
		out := p.run(t, event, editInput(file))
		var got struct {
			HookSpecificOutput struct {
				HookEventName     string `json:"hookEventName"`
				AdditionalContext string `json:"additionalContext"`
			} `json:"hookSpecificOutput"`
		}
		if err := json.Unmarshal([]byte(out), &got); err != nil {
			t.Fatalf("output %q is not JSON: %v", out, err)
		}
		if got.HookSpecificOutput.HookEventName != "PostToolUse" {
			t.Errorf("hookEventName = %q", got.HookSpecificOutput.HookEventName)
		}
		want := "gofmt reformatted " + file + "; re-read it before editing it again."
		if got.HookSpecificOutput.AdditionalContext != want {
			t.Errorf("additionalContext = %q, want %q", got.HookSpecificOutput.AdditionalContext, want)
		}
		if p.read(t, "x.go") != formatted {
			t.Errorf("x.go = %q, want %q", p.read(t, "x.go"), formatted)
		}
	})

	t.Run("reformats a file named by a path relative to the project", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "sub/x.go", unformatted)
		out := p.run(t, event, editInput("sub/x.go"))
		if !strings.Contains(out, "gofmt reformatted sub/x.go;") {
			t.Errorf("output = %q", out)
		}
		if p.read(t, "sub/x.go") != formatted {
			t.Errorf("sub/x.go not reformatted: %q", p.read(t, "sub/x.go"))
		}
	})

	t.Run("prints nothing for a formatted file", func(t *testing.T) {
		p := newProject(t)
		file := p.write(t, "x.go", formatted)
		if out := p.run(t, event, editInput(file)); out != "" {
			t.Errorf("output = %q", out)
		}
		if p.read(t, "x.go") != formatted {
			t.Errorf("x.go changed: %q", p.read(t, "x.go"))
		}
	})

	t.Run("leaves a file outside the project alone", func(t *testing.T) {
		p := newProject(t)
		// A sibling whose name starts with the project's: a prefix test
		// without a separator would let it through.
		sibling := p.dir + "-other"
		if err := os.MkdirAll(sibling, 0o755); err != nil { //nolint:gosec // a temp dir
			t.Fatal(err)
		}
		for _, file := range []string{filepath.Join(t.TempDir(), "x.go"), filepath.Join(sibling, "x.go")} {
			if err := os.WriteFile(file, []byte(unformatted), 0o600); err != nil {
				t.Fatal(err)
			}
			if out := p.run(t, event, editInput(file)); out != "" {
				t.Errorf("%s: output = %q", file, out)
			}
			if b, _ := os.ReadFile(file); string(b) != unformatted { //nolint:gosec // a temp file
				t.Errorf("%s was changed: %q", file, b)
			}
		}
	})

	t.Run("leaves a file that is not .go alone", func(t *testing.T) {
		p := newProject(t)
		file := p.write(t, "notes.txt", unformatted)
		if out := p.run(t, event, editInput(file)); out != "" {
			t.Errorf("output = %q", out)
		}
		if p.read(t, "notes.txt") != unformatted {
			t.Errorf("notes.txt changed")
		}
	})

	t.Run("leaves a .go file without a package clause alone", func(t *testing.T) {
		p := newProject(t)
		const fragment = "func F(  ) {}\n"
		file := p.write(t, "x.go", fragment)
		if out := p.run(t, event, editInput(file)); out != "" {
			t.Errorf("output = %q", out)
		}
		if p.read(t, "x.go") != fragment {
			t.Errorf("x.go changed: %q", p.read(t, "x.go"))
		}
	})

	t.Run("formats the target of a symlink and keeps the link", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "real.go", unformatted)
		link := filepath.Join(p.dir, "link.go")
		if err := os.Symlink("real.go", link); err != nil {
			t.Fatal(err)
		}
		if out := p.run(t, event, editInput(link)); !strings.Contains(out, "gofmt reformatted") {
			t.Errorf("output = %q", out)
		}
		if info, err := os.Lstat(link); err != nil || info.Mode()&os.ModeSymlink == 0 {
			t.Errorf("link.go is no longer a symlink: %v, %v", info, err)
		}
		if p.read(t, "real.go") != formatted {
			t.Errorf("real.go = %q, want %q", p.read(t, "real.go"), formatted)
		}
	})

	t.Run("leaves a read-only file alone", func(t *testing.T) {
		if os.Geteuid() == 0 {
			t.Skip("root writes a read-only file")
		}
		p := newProject(t)
		file := p.write(t, "x.go", unformatted)
		if err := os.Chmod(file, 0o444); err != nil {
			t.Fatal(err)
		}
		before, err := os.ReadDir(p.dir)
		if err != nil {
			t.Fatal(err)
		}
		if out := p.run(t, event, editInput(file)); out != "" {
			t.Errorf("output = %q", out)
		}
		if p.read(t, "x.go") != unformatted {
			t.Errorf("x.go changed: %q", p.read(t, "x.go"))
		}
		if after, err := os.ReadDir(p.dir); err != nil || len(after) != len(before) {
			t.Errorf("a backup or temporary file is left: %v (err %v)", after, err)
		}
	})

	t.Run("keeps the file's permission bits and leaves no backup or temporary file", func(t *testing.T) {
		p := newProject(t)
		file := p.write(t, "sub/x.go", unformatted)
		if err := os.Chmod(file, 0o640); err != nil {
			t.Fatal(err)
		}
		p.run(t, event, editInput(file))
		info, err := os.Stat(file)
		if err != nil {
			t.Fatal(err)
		}
		if info.Mode().Perm() != 0o640 || p.read(t, "sub/x.go") != formatted {
			t.Errorf("mode %v, content %q", info.Mode().Perm(), p.read(t, "sub/x.go"))
		}
		entries, err := os.ReadDir(filepath.Dir(file))
		if err != nil || len(entries) != 1 {
			t.Errorf("sub holds %v (err %v), want only x.go", entries, err)
		}
	})

	t.Run("leaves a .go file that does not parse alone", func(t *testing.T) {
		p := newProject(t)
		const broken = "package x\nfunc F(  ) {\n"
		file := p.write(t, "x.go", broken)
		if out := p.run(t, event, editInput(file)); out != "" {
			t.Errorf("output = %q", out)
		}
		if p.read(t, "x.go") != broken {
			t.Errorf("x.go changed: %q", p.read(t, "x.go"))
		}
	})

	t.Run("exits 0 quietly for a missing file, bad JSON and no path", func(t *testing.T) {
		p := newProject(t)
		for _, in := range []string{editInput(filepath.Join(p.dir, "missing.go")), "not json", "{}", ""} {
			if out := p.run(t, event, in); out != "" {
				t.Errorf("input %q: output = %q", in, out)
			}
		}
	})
}

func stopInput(active bool) string {
	return fmt.Sprintf(`{"hook_event_name":"Stop","stop_hook_active":%t}`, active)
}

// A package go vet rejects: a format verb that does not fit its argument.
const vetFailure = "package bad\n\nimport \"fmt\"\n\nfunc F() { fmt.Printf(\"%d\\n\", \"x\") }\n"

const blockPrefix = "Fix the lint failures before stopping:\n"

type block struct {
	Decision string `json:"decision"`
	Reason   string `json:"reason"`
}

func parseBlock(t *testing.T, out string) block {
	t.Helper()
	var b block
	if err := json.Unmarshal([]byte(out), &b); err != nil {
		t.Fatalf("output %q is not JSON: %v", out, err)
	}
	return b
}

func TestLint(t *testing.T) {
	const event = "Stop"

	t.Run("blocks on go vet's failure in an untracked package", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "bad/bad.go", vetFailure)
		b := parseBlock(t, p.run(t, event, stopInput(false)))
		if b.Decision != "block" || !strings.HasPrefix(b.Reason, blockPrefix) || !strings.Contains(b.Reason, "bad.go") {
			t.Errorf("block = %+v", b)
		}
	})

	t.Run("blocks on a tracked file changed since the commit", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "bad/bad.go", "package bad\n")
		p.commit(t)
		if out := p.run(t, event, stopInput(false)); out != "" {
			t.Fatalf("clean tree: output = %q", out)
		}
		p.write(t, "bad/bad.go", vetFailure)
		b := parseBlock(t, p.run(t, event, stopInput(false)))
		if b.Decision != "block" {
			t.Errorf("block = %+v", b)
		}
	})

	t.Run("lets the stop through once the change is committed", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "bad/bad.go", vetFailure)
		p.commit(t)
		if out := p.run(t, event, stopInput(false)); out != "" {
			t.Errorf("output = %q", out)
		}
	})

	t.Run("lets the stop through when the stop hook is already active", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "bad/bad.go", vetFailure)
		// The same project blocks when the hook is not active.
		parseBlock(t, p.run(t, event, stopInput(false)))
		if out := p.run(t, event, stopInput(true)); out != "" {
			t.Errorf("output = %q", out)
		}
	})

	t.Run("lets the stop through when the tool passes", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "good/good.go", "package good\n")
		if out := p.run(t, event, stopInput(false)); out != "" {
			t.Errorf("output = %q", out)
		}
	})

	t.Run("skips a project that is not the git top level", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "sub/go.mod", "module sub\n\ngo 1.25\n")
		p.write(t, "sub/bad/bad.go", vetFailure)
		sub := &project{dir: filepath.Join(p.dir, "sub"), path: p.path}
		if err := os.MkdirAll(filepath.Join(sub.dir, ".claude"), 0o755); err != nil { //nolint:gosec // a temp dir
			t.Fatal(err)
		}
		if err := os.CopyFS(filepath.Join(sub.dir, ".claude"), os.DirFS(filepath.Join(p.dir, ".claude"))); err != nil {
			t.Fatal(err)
		}
		if out := sub.run(t, event, stopInput(false)); out != "" {
			t.Errorf("output = %q", out)
		}
		// The same code blocks once its directory is the top level.
		parseBlock(t, p.run(t, event, stopInput(false)))
	})

	t.Run("skips when no .go file changed", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "notes.txt", "x\n")
		if out := p.run(t, event, stopInput(false)); out != "" {
			t.Errorf("output = %q", out)
		}
	})

	t.Run("runs golangci-lint when present, on each changed package once", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "main.go", "package main\n")
		p.write(t, "a/one.go", "package a\n")
		p.write(t, "a/two.go", "package a\n")
		p.write(t, "b/c/three.go", "package c\n")
		dir, argsFile := stubLinter(t, "stub says no\n", 1)
		b := parseBlock(t, p.run(t, event, stopInput(false), dir))
		if b.Decision != "block" || b.Reason != blockPrefix+"stub says no" {
			t.Errorf("block = %+v", b)
		}
		args, err := os.ReadFile(argsFile) //nolint:gosec // a temp file
		if err != nil {
			t.Fatal(err)
		}
		if want := "run\n.\n./a\n./b/c\n"; string(args) != want {
			t.Errorf("golangci-lint args = %q, want %q", args, want)
		}
	})

	t.Run("lets the stop through when golangci-lint passes", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "bad/bad.go", vetFailure) // go vet would fail it
		dir, _ := stubLinter(t, "fine\n", 0)
		if out := p.run(t, event, stopInput(false), dir); out != "" {
			t.Errorf("output = %q", out)
		}
	})

	t.Run("reports at most 30 lines of the output", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "x.go", "package main\n")
		var out strings.Builder
		for i := 1; i <= 50; i++ {
			fmt.Fprintf(&out, "line %d\n", i)
		}
		dir, _ := stubLinter(t, out.String(), 1)
		b := parseBlock(t, p.run(t, event, stopInput(false), dir))
		lines := strings.Split(strings.TrimPrefix(b.Reason, blockPrefix), "\n")
		if len(lines) != 30 || lines[0] != "line 1" || lines[29] != "line 30" {
			t.Errorf("got %d lines, first %q, last %q", len(lines), lines[0], lines[len(lines)-1])
		}
	})

	t.Run("keeps characters JSON does not need escaped readable", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "x.go", "package main\n")
		dir, _ := stubLinter(t, "a <b> & \"c\"\n", 1)
		raw := p.run(t, event, stopInput(false), dir)
		// The raw text, not the parsed value: < parses back to <.
		if !strings.Contains(raw, "a <b> & ") {
			t.Errorf("stdout escapes < > or &: %q", raw)
		}
		if b := parseBlock(t, raw); b.Reason != blockPrefix+`a <b> & "c"` {
			t.Errorf("reason = %q", b.Reason)
		}
	})

	t.Run("lets the stop through when the linter exits 124, as timeout does", func(t *testing.T) {
		p := newProject(t)
		p.write(t, "x.go", "package main\n")
		dir, argsFile := stubLinter(t, "timed out\n", 124)
		if out := p.run(t, event, stopInput(false), dir); out != "" {
			t.Errorf("output = %q", out)
		}
		if _, err := os.Stat(argsFile); err != nil { // the linter ran
			t.Error(err)
		}
	})

	t.Run("blocks in a project whose directory name ends in a space", func(t *testing.T) {
		p := newProjectNamed(t, "proj ")
		p.write(t, "x.go", "package main\n")
		dir, _ := stubLinter(t, "stub says no\n", 1)
		if b := parseBlock(t, p.run(t, event, stopInput(false), dir)); b.Decision != "block" {
			t.Errorf("block = %+v", b)
		}
	})
}
