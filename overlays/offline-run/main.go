// Command offline-run runs one command under bubblewrap with nothing but
// loopback, the workspace read-only and nothing else of this machine but the
// store paths its tools need and what --ro-mount hands it. For code nobody
// has vetted for this machine, such as a pull request's tests.
//
// bwrap.nix builds it and sets the store paths below with -ldflags -X.
package main

import (
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
	"os/signal"
	"os/user"
	"path/filepath"
	"strconv"
	"syscall"
)

// Set at build time by bwrap.nix.
var (
	// bwrapPath is bubblewrap's executable.
	bwrapPath string
	// shellPath is the login shell of the stub passwd entry.
	shellPath string
	// offlinePath is the PATH a command gets: the bin directories of the
	// tools whose closure storePathsFile lists.
	offlinePath string
	// storePathsFile is closureInfo's store-paths: every store path a run
	// sees.
	storePathsFile string
)

type build struct {
	bwrap, shell, path, storePaths string
}

func main() {
	os.Exit(run(os.Args[1:], build{bwrapPath, shellPath, offlinePath, storePathsFile}, os.Stderr))
}

// run runs the command and returns the status offline-run exits with: the
// command's own, 128 plus the signal that ended it, 2 when the arguments are
// refused, or 1 when the run cannot be set up.
func run(args []string, b build, stderr io.Writer) int {
	fail := func(status int, err error) int {
		fmt.Fprintf(stderr, "offline-run: %v\n", err)
		return status
	}
	refuse := func(err error) int {
		var usage usageError
		if errors.As(err, &usage) {
			return fail(2, err)
		}
		return fail(1, err)
	}

	if b.bwrap == "" || b.shell == "" || b.path == "" || b.storePaths == "" {
		return fail(1, errors.New("built without its store paths; build it with bwrap.nix"))
	}

	pwd, err := os.Getwd()
	if err != nil {
		return fail(1, err)
	}
	opts, err := parseArgs(args, pwd)
	if err != nil {
		return refuse(err)
	}
	s, err := resolve(opts, pwd)
	if err != nil {
		return refuse(err)
	}

	limit := limitArgs(s.memory, s.cpus)
	if limit != nil && !limitsHold(limit) {
		return fail(2, errors.New("--memory and --cpus need systemd-run and a reachable user manager to be enforced"))
	}

	home, ok := os.LookupEnv("HOME")
	if !ok {
		return fail(2, errors.New("HOME is not set"))
	}

	// Caught from here on, so that the scratch /etc is removed. While the
	// command runs they are only held off: removing /etc under it would
	// empty its /etc, so the run ends when the command does. A signal the
	// caller ignores, as nohup ignores HUP, stays ignored for the command.
	signals := make(chan os.Signal, 1)
	for _, sig := range []os.Signal{syscall.SIGINT, syscall.SIGTERM, syscall.SIGHUP} {
		if !signal.Ignored(sig) {
			signal.Notify(signals, sig)
		}
	}
	defer signal.Stop(signals)

	scratch, err := os.MkdirTemp(os.TempDir(), "offline-run.")
	if err != nil {
		return fail(1, err)
	}
	defer os.RemoveAll(scratch)

	etc := filepath.Join(scratch, "etc")
	if err := writeEtc(etc, currentIdentity(home), b.shell); err != nil {
		return fail(1, err)
	}
	storePaths, err := readStorePathsFile(b.storePaths)
	if err != nil {
		return fail(1, err)
	}

	argv := append(append([]string{}, limit...), b.bwrap)
	argv = append(argv, bwrapArgs(s, storePaths, etc, home, b.path)...)
	argv = append(argv, "--")
	argv = append(argv, s.command...)

	select {
	case sig := <-signals:
		return 128 + int(sig.(syscall.Signal))
	default:
	}

	cmd := exec.Command(argv[0], argv[1:]...)
	cmd.Stdin, cmd.Stdout, cmd.Stderr = os.Stdin, os.Stdout, os.Stderr
	if err := cmd.Start(); err != nil {
		if errors.Is(err, exec.ErrNotFound) || errors.Is(err, os.ErrNotExist) {
			return fail(127, err)
		}
		return fail(126, err)
	}
	_ = cmd.Wait()
	return exitStatus(cmd.ProcessState)
}

// limitsHold reports whether systemd-run can start a scope with the limits.
func limitsHold(limit []string) bool {
	if _, err := exec.LookPath(limit[0]); err != nil {
		return false
	}
	probe := exec.Command(limit[0], append(limit[1:], "true")...)
	probe.Stdin, probe.Stdout = os.Stdin, os.Stdout
	return probe.Run() == nil
}

// currentIdentity is who this process runs as, its group named through the C
// library's name services as id(1) names it, or "users" without a name.
func currentIdentity(home string) identity {
	id := identity{user: os.Getenv("USER"), uid: os.Geteuid(), gid: os.Getegid(), home: home}
	if id.user == "" {
		id.user = "user"
	}
	id.group = "users"
	if g, err := user.LookupGroupId(strconv.Itoa(id.gid)); err == nil {
		id.group = g.Name
	}
	return id
}

func writeEtc(dir string, id identity, shell string) error {
	if err := os.Mkdir(dir, 0o777); err != nil {
		return err
	}
	for _, f := range etcFiles(id, shell) {
		if err := os.WriteFile(filepath.Join(dir, f.name), []byte(f.content), 0o666); err != nil {
			return err
		}
	}
	return nil
}

func readStorePathsFile(name string) ([]string, error) {
	f, err := os.Open(name)
	if err != nil {
		return nil, err
	}
	defer f.Close()
	return readStorePaths(f)
}

// exitStatus is the status a shell reports for a finished command.
func exitStatus(state *os.ProcessState) int {
	if ws, ok := state.Sys().(syscall.WaitStatus); ok && ws.Signaled() {
		return 128 + int(ws.Signal())
	}
	return state.ExitCode()
}
