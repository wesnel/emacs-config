package main

import (
	"bufio"
	"errors"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"syscall"
)

// usageError is a refusal of the arguments, reported as `offline-run: MSG`
// with exit status 2.
type usageError string

func (e usageError) Error() string { return string(e) }

type options struct {
	workspace string
	guestPath string
	roMounts  []string
	memory    string
	cpus      string
	command   []string
}

// parseArgs reads the options of offline-run.mjs, the Gondolin runner, and
// refuses what it refuses, so that one set of arguments is right or wrong for
// both. pwd is the default workspace.
//
// Usage: offline-run [--workspace DIR] [--guest-path PATH] [--image IMAGE]
//
//	[--ro-mount HOST:GUEST]... [--memory SIZE] [--cpus N] -- CMD...
func parseArgs(args []string, pwd string) (options, error) {
	opts := options{workspace: pwd}

	for i := 0; i < len(args); i++ {
		arg := args[i]
		switch arg {
		case "--":
			opts.command = args[i+1:]
			i = len(args)
		// Every run is offline; accepted so that callers may say so.
		case "--offline":
		case "--workspace", "--guest-path", "--image", "--ro-mount", "--memory", "--cpus", "--state", "--config":
			if i+1 >= len(args) {
				return options{}, usageError(arg + " needs a value")
			}
			i++
			value := args[i]
			switch arg {
			case "--workspace":
				opts.workspace = value
			case "--guest-path":
				opts.guestPath = value
			case "--ro-mount":
				opts.roMounts = append(opts.roMounts, value)
			case "--memory":
				opts.memory = value
			case "--cpus":
				opts.cpus = value
			// Accepted so that one set of arguments serves both runners;
			// this one has no guest image to select.
			case "--image":
			// Accepted empty, meaning nothing mounted, which is all a run
			// gets.
			case "--state", "--config":
				if value != "" {
					return options{}, usageError(arg + " takes only an empty value: nothing of this machine is mounted but --ro-mount")
				}
			}
		default:
			return options{}, usageError("unknown option " + arg)
		}
	}

	if opts.guestPath != "" && !isGuestPath(opts.guestPath) {
		return options{}, usageError("--guest-path expects an absolute path other than /, got " + opts.guestPath)
	}
	if len(opts.command) == 0 {
		return options{}, usageError("runs only a command given after --")
	}
	return opts, nil
}

var allSlashes = regexp.MustCompile(`^/+$`)

// isGuestPath reports whether path is absolute and not the guest's root.
func isGuestPath(path string) bool {
	return strings.HasPrefix(path, "/") && !allSlashes.MatchString(path)
}

type mount struct {
	host  string
	guest string
}

// sandbox is a run's validated options, with host paths made absolute.
type sandbox struct {
	workspace string
	guestDir  string
	mounts    []mount
	memory    string
	cpus      string
	command   []string
}

var (
	memorySize = regexp.MustCompile(`^[1-9][0-9]*[KMGTkmgt]?$`)
	wholeCount = regexp.MustCompile(`^[1-9][0-9]*$`)
)

// resolve checks what parseArgs leaves to the filesystem, in the order the
// shell runner did, and makes the host paths absolute against pwd. An error
// that is not a usageError is one the shell runner exited on with status 1.
func resolve(opts options, pwd string) (sandbox, error) {
	workspace, err := changeDir(pwd, opts.workspace)
	if err != nil {
		return sandbox{}, err
	}
	s := sandbox{
		workspace: workspace,
		guestDir:  opts.guestPath,
		memory:    opts.memory,
		cpus:      opts.cpus,
		command:   opts.command,
	}
	if s.guestDir == "" {
		s.guestDir = workspace
	}

	// Split at the last colon: the guest side is an absolute path, and host
	// paths are the likelier of the two to contain one.
	for _, spec := range opts.roMounts {
		colon := strings.LastIndex(spec, ":")
		if colon < 0 || colon == 0 || !isGuestPath(spec[colon+1:]) {
			return sandbox{}, usageError("--ro-mount expects HOST:GUEST with an absolute GUEST, got " + spec)
		}
		host, guest := spec[:colon], spec[colon+1:]
		if info, err := os.Stat(host); err != nil || !info.IsDir() {
			return sandbox{}, usageError("--ro-mount " + host + " is not a directory")
		}
		abs, err := changeDir(pwd, host)
		if err != nil {
			return sandbox{}, err
		}
		s.mounts = append(s.mounts, mount{host: abs, guest: guest})
	}

	if s.memory != "" && !memorySize.MatchString(s.memory) {
		return sandbox{}, usageError("--memory expects a size such as 4G, got " + s.memory)
	}
	if s.cpus != "" && !wholeCount.MatchString(s.cpus) {
		return sandbox{}, usageError("--cpus expects a positive whole number, got " + s.cpus)
	}
	return s, nil
}

// changeDir returns the directory that the shell runner's `cd DIR && pwd`
// printed, as bash 5.3's cd does it outside POSIX mode (builtins/cd.def):
//
//   - DIR is made absolute against pwd, and . and .. are removed as text, so
//     a symbolic link before a .. stays in the path; but each .. needs what
//     precedes it to be a directory, and the result must be one;
//   - where that fails, cd takes DIR as the kernel resolves it, links first,
//     and pwd prints that directory's physical path.
func changeDir(pwd, dir string) (string, error) {
	if dir == "" {
		return "", errors.New("cd: null directory")
	}
	path := dir
	if !filepath.IsAbs(path) {
		path = pwd + "/" + path
	}
	if logical, ok := canonical(path); ok && searchable(logical) == nil {
		return logical, nil
	}
	err := searchable(path)
	var physical string
	if err == nil {
		physical, err = filepath.EvalSymlinks(path)
	}
	if err != nil {
		var pathErr *os.PathError
		if errors.As(err, &pathErr) {
			err = pathErr.Err
		}
		return "", fmt.Errorf("cd: %s: %w", dir, err)
	}
	return physical, nil
}

// canonical is bash's sh_canonpath with PATH_CHECKDOTDOT and
// PATH_CHECKEXISTS: the absolute path with . and .. removed as text, where
// what precedes each .. and the result are directories.
func canonical(path string) (string, bool) {
	var parts []string
	for _, part := range strings.Split(path, "/") {
		switch part {
		case "", ".":
		case "..":
			if len(parts) > 0 {
				if !isDir("/" + strings.Join(parts, "/")) {
					return "", false
				}
				parts = parts[:len(parts)-1]
			}
		default:
			parts = append(parts, part)
		}
	}
	result := "/" + strings.Join(parts, "/")
	return result, isDir(result)
}

func isDir(path string) bool {
	info, err := os.Stat(path)
	return err == nil && info.IsDir()
}

// searchable is nil if chdir to path would succeed: it is a directory this
// process may search.
func searchable(path string) error {
	info, err := os.Stat(path)
	if err == nil && !info.IsDir() {
		err = syscall.ENOTDIR
	}
	if err == nil {
		err = syscall.Access(path, 1)
	}
	return err
}

// limitArgs is the command that a run with --memory or --cpus goes under, nil
// without either. Bubblewrap sets no limits itself, so such a run goes in a
// transient systemd scope of the user manager, which does. systemd reads K,
// M, G and T as powers of 1024, in capitals only. Without a reachable user
// manager the limits cannot hold, and run refuses the run. This is the one
// statement of how this runner treats the limits; the README and callers
// point here.
func limitArgs(memory, cpus string) []string {
	if memory == "" && cpus == "" {
		return nil
	}
	args := []string{"systemd-run", "--user", "--scope", "--quiet"}
	if memory != "" {
		args = append(args, "-p", "MemoryMax="+strings.ToUpper(memory), "-p", "MemorySwapMax=0")
	}
	if cpus != "" {
		// cpus is a whole number, so this is cpus * 100 without overflow.
		args = append(args, "-p", "CPUQuota="+cpus+"00%")
	}
	return args
}

// identity is who the command runs as, for the stub /etc.
type identity struct {
	user  string
	uid   int
	gid   int
	group string
	home  string
}

type file struct {
	name    string
	content string
}

// etcFiles are all of /etc a run sees: nothing but the names a program looks
// up. shell is the login shell the passwd entry names.
func etcFiles(id identity, shell string) []file {
	return []file{
		{"passwd", fmt.Sprintf("%s:x:%d:%d::%s:%s\n", id.user, id.uid, id.gid, id.home, shell)},
		{"group", fmt.Sprintf("%s:x:%d:\n", id.group, id.gid)},
		{"nsswitch.conf", "passwd: files\ngroup: files\nhosts: files\n"},
		{"hosts", "127.0.0.1 localhost\n::1 localhost\n"},
	}
}

// readStorePaths reads closureInfo's store-paths, one path a line.
func readStorePaths(r io.Reader) ([]string, error) {
	var paths []string
	lines := bufio.NewScanner(r)
	for lines.Scan() {
		if path := strings.Trim(lines.Text(), " \t"); path != "" {
			paths = append(paths, path)
		}
	}
	return paths, lines.Err()
}

// bwrapArgs are bubblewrap's arguments up to the `--` before the command:
// the store paths bound read-only, etc as /etc, empty /tmp, /run, /var/run
// and home, no namespace shared with the host (so only loopback), an
// environment of PATH and the HOME and XDG variables alone, the workspace
// read-only at the guest path, and the --ro-mount directories. Sockets and
// secrets under /run cannot be reached.
func bwrapArgs(s sandbox, storePaths []string, etc, home, path string) []string {
	var args []string
	for _, p := range storePaths {
		args = append(args, "--ro-bind", p, p)
	}
	args = append(args,
		"--ro-bind", etc, "/etc",
		"--dev", "/dev",
		"--proc", "/proc",
		"--tmpfs", "/tmp",
		"--tmpfs", "/run",
		"--tmpfs", "/var/run",
		"--tmpfs", home,
		"--unshare-all",
		"--new-session",
		"--die-with-parent",
		"--clearenv",
		"--setenv", "PATH", path,
		"--ro-bind", s.workspace, s.guestDir,
		"--chdir", s.guestDir,
		"--setenv", "HOME", home,
		"--setenv", "XDG_CONFIG_HOME", home+"/.config",
		"--setenv", "XDG_CACHE_HOME", home+"/.cache",
	)
	for _, m := range s.mounts {
		args = append(args, "--ro-bind", m.host, m.guest)
	}
	return args
}
