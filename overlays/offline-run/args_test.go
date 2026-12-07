package main

import (
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"testing"
)

const stateRefusal = " takes only an empty value: nothing of this machine is mounted but --ro-mount"

func TestParseArgsRefuses(t *testing.T) {
	for _, tc := range []struct {
		name string
		args []string
		want string
	}{
		{"no arguments", nil, "runs only a command given after --"},
		{"nothing after --", []string{"--offline", "--"}, "runs only a command given after --"},
		{"an option without its value", []string{"--workspace"}, "--workspace needs a value"},
		{"an unknown option", []string{"--allow-host", "127.0.0.1", "--", "true"}, "unknown option --allow-host"},
		{"a bare word before --", []string{"true"}, "unknown option true"},
		{"a non-empty --state", []string{"--state", "/tmp", "--", "true"}, "--state" + stateRefusal},
		{"a non-empty --config", []string{"--config", "/tmp", "--", "true"}, "--config" + stateRefusal},
		{"a relative --guest-path", []string{"--guest-path", "src", "--", "true"}, "--guest-path expects an absolute path other than /, got src"},
		{"/ as --guest-path", []string{"--guest-path", "//", "--", "true"}, "--guest-path expects an absolute path other than /, got //"},
		// The shell runner checked --guest-path only once every option was read.
		{"an unknown option after a bad --guest-path", []string{"--guest-path", "src", "--bogus"}, "unknown option --bogus"},
		{"a bad --guest-path before the missing command", []string{"--guest-path", "src"}, "--guest-path expects an absolute path other than /, got src"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			_, err := parseArgs(tc.args, "/pwd")
			var usage usageError
			if !errors.As(err, &usage) || err.Error() != tc.want {
				t.Fatalf("parseArgs(%q) = %v, want usage error %q", tc.args, err, tc.want)
			}
		})
	}
}

func TestParseArgsAccepts(t *testing.T) {
	for _, tc := range []struct {
		name string
		args []string
		want options
	}{
		{
			"the workspace defaults to pwd",
			[]string{"--", "true"},
			options{workspace: "/pwd", command: []string{"true"}},
		},
		{
			"the options both runners take, the last --workspace winning",
			[]string{
				"--offline", "--state", "", "--config", "", "--image", "img",
				"--workspace", "a", "--workspace", "b", "--guest-path", "/src",
				"--ro-mount", "x:/x", "--ro-mount", "y:/y",
				"--memory", "4g", "--cpus", "2", "--", "go", "test", "--", "./...",
			},
			options{
				workspace: "b", guestPath: "/src", roMounts: []string{"x:/x", "y:/y"},
				memory: "4g", cpus: "2", command: []string{"go", "test", "--", "./..."},
			},
		},
		{
			"a value that looks like an option",
			[]string{"--workspace", "--", "--", "true"},
			options{workspace: "--", command: []string{"true"}},
		},
		{
			// Checked by resolve, after the workspace and mounts.
			"a bad --memory and --cpus",
			[]string{"--memory", "lots", "--cpus", "0", "--", "true"},
			options{workspace: "/pwd", memory: "lots", cpus: "0", command: []string{"true"}},
		},
	} {
		t.Run(tc.name, func(t *testing.T) {
			got, err := parseArgs(tc.args, "/pwd")
			if err != nil {
				t.Fatalf("parseArgs(%q): %v", tc.args, err)
			}
			if !reflect.DeepEqual(got, tc.want) {
				t.Fatalf("parseArgs(%q) = %+v, want %+v", tc.args, got, tc.want)
			}
		})
	}
}

// tree makes pwd/ws, pwd/a:b, pwd/file and pwd/link, a link to pwd/ws/sub,
// and returns pwd.
func tree(t *testing.T) string {
	t.Helper()
	pwd := t.TempDir()
	for _, dir := range []string{"ws/sub", "a:b"} {
		if err := os.MkdirAll(filepath.Join(pwd, dir), 0o755); err != nil {
			t.Fatal(err)
		}
	}
	if err := os.WriteFile(filepath.Join(pwd, "file"), nil, 0o644); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(filepath.Join(pwd, "ws", "sub"), filepath.Join(pwd, "link")); err != nil {
		t.Fatal(err)
	}
	return pwd
}

func TestResolve(t *testing.T) {
	pwd := tree(t)
	// Host paths are checked against the process's directory, as test -d did.
	t.Chdir(pwd)

	got, err := resolve(options{
		workspace: "link/..",
		roMounts:  []string{"a:b:/opt/ab", pwd + "/link:/l"},
		memory:    "4G",
		cpus:      "2",
		command:   []string{"true"},
	}, pwd)
	if err != nil {
		t.Fatal(err)
	}
	want := sandbox{
		// cd removes .. as text, so link/.. is pwd and not pwd/ws.
		workspace: pwd,
		guestDir:  pwd,
		mounts:    []mount{{pwd + "/a:b", "/opt/ab"}, {pwd + "/link", "/l"}},
		memory:    "4G",
		cpus:      "2",
		command:   []string{"true"},
	}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("resolve = %+v, want %+v", got, want)
	}

	got, err = resolve(options{workspace: "ws", guestPath: "/src", command: []string{"true"}}, pwd)
	if err != nil {
		t.Fatal(err)
	}
	if got.workspace != pwd+"/ws" || got.guestDir != "/src" {
		t.Fatalf("resolve put workspace %s at %s, want %s at /src", got.workspace, got.guestDir, pwd+"/ws")
	}
}

// The paths and errors bash 5.3 gave for `cd DIR && pwd` on the same tree.
func TestChangeDirAsBashCd(t *testing.T) {
	pwd := tree(t)
	t.Chdir(pwd)
	if err := os.Symlink(filepath.Join(pwd, "gone"), filepath.Join(pwd, "dangling")); err != nil {
		t.Fatal(err)
	}
	real, err := filepath.EvalSymlinks(pwd)
	if err != nil {
		t.Fatal(err)
	}

	for _, tc := range []struct {
		dir, want, err string
	}{
		// Logical: .. removes the component before it as text, once what
		// precedes it is a directory.
		{"link/..", pwd, ""},
		{pwd + "/link/..", pwd, ""},
		{"ws//sub/./", pwd + "/ws/sub", ""},
		{"./ws/../ws", pwd + "/ws", ""},
		// When the logical path is no directory, cd takes the path as the
		// kernel resolves it, and pwd prints where that is.
		{"link/../sub", real + "/ws/sub", ""},
		{"link/../../ws", real + "/ws", ""},
		{"gone", "", "cd: gone: no such file or directory"},
		{"gone/..", "", "cd: gone/..: no such file or directory"},
		{pwd + "/missing/..", "", "cd: " + pwd + "/missing/..: no such file or directory"},
		{"dangling/..", "", "cd: dangling/..: no such file or directory"},
		{"link/sub2/..", "", "cd: link/sub2/..: no such file or directory"},
		{"file/..", "", "cd: file/..: not a directory"},
	} {
		got, err := changeDir(pwd, tc.dir)
		if tc.err != "" {
			if err == nil || err.Error() != tc.err {
				t.Errorf("changeDir(%q) = %q, %v; want error %q", tc.dir, got, err, tc.err)
			}
			continue
		}
		if err != nil || got != tc.want {
			t.Errorf("changeDir(%q) = %q, %v; want %q", tc.dir, got, err, tc.want)
		}
	}
}

func TestChangeDirNeedsSearchPermission(t *testing.T) {
	if os.Geteuid() == 0 {
		t.Skip("root searches any directory")
	}
	pwd := t.TempDir()
	locked := filepath.Join(pwd, "locked")
	if err := os.MkdirAll(filepath.Join(locked, "inner"), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.Chmod(locked, 0); err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { os.Chmod(locked, 0o755) })

	if got, err := changeDir(pwd, "locked/.."); err != nil || got != pwd {
		t.Errorf("changeDir(locked/..) = %q, %v; want %q", got, err, pwd)
	}
	for _, dir := range []string{"locked", "locked/inner/.."} {
		want := "cd: " + dir + ": permission denied"
		if _, err := changeDir(pwd, dir); err == nil || err.Error() != want {
			t.Errorf("changeDir(%q) = %v, want %q", dir, err, want)
		}
	}
}

func TestResolveRefuses(t *testing.T) {
	pwd := tree(t)
	t.Chdir(pwd)

	for _, tc := range []struct {
		name  string
		opts  options
		want  string
		usage bool
	}{
		{"a missing workspace", options{workspace: "gone"}, "cd: gone: no such file or directory", false},
		{"a file as workspace", options{workspace: "file"}, "cd: file: not a directory", false},
		{"an empty workspace", options{workspace: ""}, "cd: null directory", false},
		{"a workspace through a missing directory", options{workspace: pwd + "/missing/.."}, "cd: " + pwd + "/missing/..: no such file or directory", false},
		{"a mount through a missing directory", options{workspace: pwd, roMounts: []string{"ws/gone/..:/x"}}, "--ro-mount ws/gone/.. is not a directory", true},
		{"a mount without a colon", options{workspace: pwd, roMounts: []string{"ws"}}, "--ro-mount expects HOST:GUEST with an absolute GUEST, got ws", true},
		{"a mount without a host", options{workspace: pwd, roMounts: []string{":/x"}}, "--ro-mount expects HOST:GUEST with an absolute GUEST, got :/x", true},
		{"a mount at a relative path", options{workspace: pwd, roMounts: []string{"ws:x"}}, "--ro-mount expects HOST:GUEST with an absolute GUEST, got ws:x", true},
		{"a mount at /", options{workspace: pwd, roMounts: []string{"ws://"}}, "--ro-mount expects HOST:GUEST with an absolute GUEST, got ws://", true},
		{"a mount of a missing host", options{workspace: pwd, roMounts: []string{"gone:/x"}}, "--ro-mount gone is not a directory", true},
		{"a mount of a file", options{workspace: pwd, roMounts: []string{"file:/x"}}, "--ro-mount file is not a directory", true},
		{"a size with a unit of two letters", options{workspace: pwd, memory: "4GB"}, "--memory expects a size such as 4G, got 4GB", true},
		{"a size of zero", options{workspace: pwd, memory: "0"}, "--memory expects a size such as 4G, got 0", true},
		{"a size with a newline", options{workspace: pwd, memory: "4G\n"}, "--memory expects a size such as 4G, got 4G\n", true},
		{"a fraction of a CPU", options{workspace: pwd, cpus: "1.5"}, "--cpus expects a positive whole number, got 1.5", true},
		{"a count with a leading zero", options{workspace: pwd, cpus: "01"}, "--cpus expects a positive whole number, got 01", true},
		{"a bad mount before a bad size", options{workspace: pwd, roMounts: []string{"ws"}, memory: "x"}, "--ro-mount expects HOST:GUEST with an absolute GUEST, got ws", true},
		{"a bad size before a bad count", options{workspace: pwd, memory: "x", cpus: "x"}, "--memory expects a size such as 4G, got x", true},
	} {
		t.Run(tc.name, func(t *testing.T) {
			_, err := resolve(tc.opts, pwd)
			if err == nil || err.Error() != tc.want {
				t.Fatalf("resolve(%+v) = %v, want %q", tc.opts, err, tc.want)
			}
			var usage usageError
			if errors.As(err, &usage) != tc.usage {
				t.Fatalf("resolve(%+v) = %#v, a usage error: %v, want %v", tc.opts, err, !tc.usage, tc.usage)
			}
		})
	}
}

func TestLimitArgs(t *testing.T) {
	for _, tc := range []struct {
		memory, cpus string
		want         []string
	}{
		{"", "", nil},
		{"4g", "", []string{"systemd-run", "--user", "--scope", "--quiet", "-p", "MemoryMax=4G", "-p", "MemorySwapMax=0"}},
		{"", "2", []string{"systemd-run", "--user", "--scope", "--quiet", "-p", "CPUQuota=200%"}},
		{"256M", "16", []string{"systemd-run", "--user", "--scope", "--quiet", "-p", "MemoryMax=256M", "-p", "MemorySwapMax=0", "-p", "CPUQuota=1600%"}},
	} {
		if got := limitArgs(tc.memory, tc.cpus); !reflect.DeepEqual(got, tc.want) {
			t.Errorf("limitArgs(%q, %q) = %q, want %q", tc.memory, tc.cpus, got, tc.want)
		}
	}
}

func TestEtcFiles(t *testing.T) {
	got := etcFiles(identity{user: "wgn", uid: 1000, gid: 100, group: "users", home: "/home/wgn"}, "/nix/store/x-bash/bin/bash")
	want := []file{
		{"passwd", "wgn:x:1000:100::/home/wgn:/nix/store/x-bash/bin/bash\n"},
		{"group", "users:x:100:\n"},
		{"nsswitch.conf", "passwd: files\ngroup: files\nhosts: files\n"},
		{"hosts", "127.0.0.1 localhost\n::1 localhost\n"},
	}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("etcFiles = %q, want %q", got, want)
	}
}

func TestReadStorePaths(t *testing.T) {
	got, err := readStorePaths(strings.NewReader("/nix/store/a\n\n  /nix/store/b\t\n/nix/store/c"))
	if err != nil {
		t.Fatal(err)
	}
	want := []string{"/nix/store/a", "/nix/store/b", "/nix/store/c"}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("readStorePaths = %q, want %q", got, want)
	}
}

func TestBwrapArgs(t *testing.T) {
	s := sandbox{
		workspace: "/home/wgn/project",
		guestDir:  "/src",
		mounts:    []mount{{"/opt/go", "/go"}, {"/data", "/mnt/data"}},
	}
	got := bwrapArgs(s, []string{"/nix/store/a", "/nix/store/b"}, "/tmp/offline-run.1/etc", "/home/wgn", "/nix/store/t/bin")
	want := []string{
		"--ro-bind", "/nix/store/a", "/nix/store/a",
		"--ro-bind", "/nix/store/b", "/nix/store/b",
		"--ro-bind", "/tmp/offline-run.1/etc", "/etc",
		"--dev", "/dev",
		"--proc", "/proc",
		"--tmpfs", "/tmp",
		"--tmpfs", "/run",
		"--tmpfs", "/var/run",
		"--tmpfs", "/home/wgn",
		"--unshare-all",
		"--new-session",
		"--die-with-parent",
		"--clearenv",
		"--setenv", "PATH", "/nix/store/t/bin",
		"--ro-bind", "/home/wgn/project", "/src",
		"--chdir", "/src",
		"--setenv", "HOME", "/home/wgn",
		"--setenv", "XDG_CONFIG_HOME", "/home/wgn/.config",
		"--setenv", "XDG_CACHE_HOME", "/home/wgn/.cache",
		"--ro-bind", "/opt/go", "/go",
		"--ro-bind", "/data", "/mnt/data",
	}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("bwrapArgs =\n%q\nwant\n%q", got, want)
	}
}
