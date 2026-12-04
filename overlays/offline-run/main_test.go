package main

import (
	"bytes"
	"encoding/json"
	"fmt"
	"net"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"syscall"
	"testing"
)

// The test binary stands in for bubblewrap when this is set: it writes what
// it was given to the file named here and ends as OFFLINE_RUN_FAKE_END says.
// A fake, since bubblewrap needs Linux namespaces; passthru.tests.sandbox in
// bwrap.nix runs the real one.
const fakeOut = "OFFLINE_RUN_FAKE_OUT"

type fakeRun struct {
	Args []string
	Etc  map[string]string
}

func TestMain(m *testing.M) {
	if out := os.Getenv(fakeOut); out != "" {
		fakeBwrap(out)
	}

	// Nothing here reaches the network; a request that tries fails at this
	// proxy rather than leaving the machine.
	proxy, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		panic(err)
	}
	go func() {
		for {
			conn, err := proxy.Accept()
			if err != nil {
				return
			}
			conn.Close()
		}
	}()
	for _, name := range []string{"HTTP_PROXY", "HTTPS_PROXY", "http_proxy", "https_proxy"} {
		os.Setenv(name, "http://"+proxy.Addr().String())
	}
	os.Setenv("NO_PROXY", "localhost")
	os.Exit(m.Run())
}

func fakeBwrap(out string) {
	run := fakeRun{Args: os.Args[1:], Etc: map[string]string{}}
	for i, arg := range run.Args {
		if arg == "/etc" && i > 0 {
			entries, _ := os.ReadDir(run.Args[i-1])
			for _, e := range entries {
				content, _ := os.ReadFile(filepath.Join(run.Args[i-1], e.Name()))
				run.Etc[e.Name()] = string(content)
			}
		}
	}
	data, _ := json.Marshal(run)
	if err := os.WriteFile(out, data, 0o644); err != nil {
		panic(err)
	}
	switch end := os.Getenv("OFFLINE_RUN_FAKE_END"); end {
	case "KILL":
		syscall.Kill(os.Getpid(), syscall.SIGKILL)
	case "TERM":
		// To offline-run, which must hold it off until this ends.
		syscall.Kill(os.Getppid(), syscall.SIGTERM)
		os.Exit(0)
	default:
		var status int
		fmt.Sscan(end, &status)
		os.Exit(status)
	}
	select {}
}

type runner struct {
	t      *testing.T
	tmp    string
	out    string
	build  build
	stderr bytes.Buffer
}

// newRunner points TMPDIR, HOME and USER into the test, and builds
// offline-run as bwrap.nix would, with the test binary as bubblewrap.
func newRunner(t *testing.T, end string) *runner {
	dir := t.TempDir()
	r := &runner{t: t, tmp: filepath.Join(dir, "tmp"), out: filepath.Join(dir, "fake.json")}
	if err := os.Mkdir(r.tmp, 0o755); err != nil {
		t.Fatal(err)
	}
	storePaths := filepath.Join(dir, "store-paths")
	if err := os.WriteFile(storePaths, []byte("/nix/store/a\n/nix/store/b\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	self, err := os.Executable()
	if err != nil {
		t.Fatal(err)
	}
	r.build = build{bwrap: self, shell: "/nix/store/x-bash/bin/bash", path: "/nix/store/t/bin", storePaths: storePaths}
	t.Setenv("TMPDIR", r.tmp)
	t.Setenv("HOME", "/home/tester")
	t.Setenv("USER", "tester")
	t.Setenv(fakeOut, r.out)
	t.Setenv("OFFLINE_RUN_FAKE_END", end)
	return r
}

func (r *runner) run(args ...string) int {
	return run(args, r.build, &r.stderr)
}

// fake is what the fake bubblewrap was given, or nil if it did not run.
func (r *runner) fake() *fakeRun {
	data, err := os.ReadFile(r.out)
	if os.IsNotExist(err) {
		return nil
	}
	if err != nil {
		r.t.Fatal(err)
	}
	var run fakeRun
	if err := json.Unmarshal(data, &run); err != nil {
		r.t.Fatal(err)
	}
	return &run
}

// scratchLeft fails the test if offline-run left anything in TMPDIR.
func (r *runner) scratchLeft() {
	entries, err := os.ReadDir(r.tmp)
	if err != nil {
		r.t.Fatal(err)
	}
	if len(entries) != 0 {
		r.t.Errorf("offline-run left %v in TMPDIR", entries)
	}
}

func TestRunPassesTheStatusThroughAndRemovesEtc(t *testing.T) {
	r := newRunner(t, "3")
	ws := t.TempDir()

	if status := r.run("--workspace", ws, "--", "cmd", "arg"); status != 3 {
		t.Fatalf("offline-run exited %d, want the command's 3; stderr: %s", status, &r.stderr)
	}
	fake := r.fake()
	if fake == nil {
		t.Fatal("bubblewrap did not run")
	}
	etc := fake.Args[7]
	if !strings.HasPrefix(etc, r.tmp+"/offline-run.") || fake.Args[8] != "/etc" {
		t.Fatalf("/etc is bound from %s, want a directory under %s", etc, r.tmp)
	}
	wantArgs := []string{
		"--ro-bind", "/nix/store/a", "/nix/store/a",
		"--ro-bind", "/nix/store/b", "/nix/store/b",
		"--ro-bind", etc, "/etc",
		"--dev", "/dev", "--proc", "/proc",
		"--tmpfs", "/tmp", "--tmpfs", "/run", "--tmpfs", "/var/run", "--tmpfs", "/home/tester",
		"--unshare-all", "--new-session", "--die-with-parent", "--clearenv",
		"--setenv", "PATH", "/nix/store/t/bin",
		"--ro-bind", ws, ws,
		"--chdir", ws,
		"--setenv", "HOME", "/home/tester",
		"--setenv", "XDG_CONFIG_HOME", "/home/tester/.config",
		"--setenv", "XDG_CACHE_HOME", "/home/tester/.cache",
		"--", "cmd", "arg",
	}
	if !reflect.DeepEqual(fake.Args, wantArgs) {
		t.Errorf("bubblewrap got\n%q\nwant\n%q", fake.Args, wantArgs)
	}
	wantPasswd := fmt.Sprintf("tester:x:%d:%d::/home/tester:/nix/store/x-bash/bin/bash\n", os.Geteuid(), os.Getegid())
	if fake.Etc["passwd"] != wantPasswd || len(fake.Etc) != 4 {
		t.Errorf("/etc held %q, want 4 files and passwd %q", fake.Etc, wantPasswd)
	}
	r.scratchLeft()
}

func TestRunReportsACommandEndedBySignal(t *testing.T) {
	r := newRunner(t, "KILL")
	if status := r.run("--", "cmd"); status != 128+int(syscall.SIGKILL) {
		t.Fatalf("offline-run exited %d, want %d; stderr: %s", status, 128+int(syscall.SIGKILL), &r.stderr)
	}
	r.scratchLeft()
}

func TestRunHoldsOffTERMUntilTheCommandEnds(t *testing.T) {
	r := newRunner(t, "TERM")
	if status := r.run("--", "cmd"); status != 0 {
		t.Fatalf("offline-run exited %d, want the command's 0; stderr: %s", status, &r.stderr)
	}
	if r.fake() == nil {
		t.Fatal("bubblewrap did not run")
	}
	r.scratchLeft()
}

func TestRunRefuses(t *testing.T) {
	missing := t.TempDir() + "/missing"
	for _, tc := range []struct {
		name   string
		args   []string
		status int
		stderr string
	}{
		{"an unknown option", []string{"--allow-host", "x", "--", "true"}, 2, "offline-run: unknown option --allow-host\n"},
		{"a missing workspace", []string{"--workspace", missing, "--", "true"}, 1, "offline-run: cd: " + missing + ": no such file or directory\n"},
		{"a workspace through a missing directory", []string{"--workspace", missing + "/..", "--", "true"}, 1, "offline-run: cd: " + missing + "/..: no such file or directory\n"},
		// The test's PATH holds no systemd-run.
		{"limits without systemd-run", []string{"--memory", "2G", "--cpus", "2", "--", "true"}, 2, "offline-run: --memory and --cpus need systemd-run and a reachable user manager to be enforced\n"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			r := newRunner(t, "0")
			t.Setenv("PATH", t.TempDir())
			if status := r.run(tc.args...); status != tc.status || r.stderr.String() != tc.stderr {
				t.Errorf("offline-run exited %d with %q, want %d with %q", status, &r.stderr, tc.status, tc.stderr)
			}
			if r.fake() != nil {
				t.Error("bubblewrap ran")
			}
			r.scratchLeft()
		})
	}
}

func TestRunRefusesLimitsTheUserManagerRejects(t *testing.T) {
	// The test binary as systemd-run, exiting 1 for the probe scope as
	// systemd-run does without a reachable user manager.
	r := newRunner(t, "1")
	bin := t.TempDir()
	if err := os.Symlink(r.build.bwrap, filepath.Join(bin, "systemd-run")); err != nil {
		t.Fatal(err)
	}
	t.Setenv("PATH", bin)

	want := "offline-run: --memory and --cpus need systemd-run and a reachable user manager to be enforced\n"
	if status := r.run("--memory", "2G", "--", "true"); status != 2 || r.stderr.String() != want {
		t.Errorf("offline-run exited %d with %q, want 2 with %q", status, &r.stderr, want)
	}
	// What ran was the probe alone, and not bubblewrap under the scope.
	probe := []string{"--user", "--scope", "--quiet", "-p", "MemoryMax=2G", "-p", "MemorySwapMax=0", "true"}
	if fake := r.fake(); fake == nil || !reflect.DeepEqual(fake.Args, probe) {
		t.Errorf("systemd-run ran with %+v, want only the probe %q", fake, probe)
	}
	r.scratchLeft()
}

func TestRunRefusesToStartWithoutItsStorePaths(t *testing.T) {
	for _, name := range []string{"bwrap", "shell", "path", "storePaths"} {
		t.Run(name, func(t *testing.T) {
			r := newRunner(t, "0")
			switch name {
			case "bwrap":
				r.build.bwrap = ""
			case "shell":
				r.build.shell = ""
			case "path":
				r.build.path = ""
			case "storePaths":
				r.build.storePaths = ""
			}
			want := "offline-run: built without its store paths; build it with bwrap.nix\n"
			if status := r.run("--", "true"); status != 1 || r.stderr.String() != want {
				t.Errorf("offline-run exited %d with %q, want 1 with %q", status, &r.stderr, want)
			}
			if r.fake() != nil {
				t.Error("bubblewrap ran")
			}
			r.scratchLeft()
		})
	}
}
