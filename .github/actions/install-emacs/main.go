// Command install-emacs installs emacs-nox and the words of $EXTRA_PACKAGES,
// run by action.yml.
//
// A slow Azure mirror once took 8 minutes for 18.7 MB (PR #10). The index
// update and the package download are each tried up to 3 times, cut off
// after 40 seconds apiece: 4 minutes at the worst, inside the calling step's
// 5. Only those run under `timeout`: killing dpkg mid-install leaves it
// needing repair. The install reads the downloaded files, so it is quick
// and has no timeout of its own.
package main

import (
	"errors"
	"fmt"
	"os"
	"os/exec"
	"strings"
)

// start runs name with args, its output going to this process's streams.
func start(name string, args ...string) error {
	cmd := exec.Command(name, args...)
	cmd.Stdin, cmd.Stdout, cmd.Stderr = os.Stdin, os.Stdout, os.Stderr
	return cmd.Run()
}

// retry runs `sudo timeout 40 args...` up to 3 times and reports whether one
// succeeded, noting each failure on stderr.
func retry(args ...string) bool {
	for attempt := 1; attempt <= 3; attempt++ {
		if start("sudo", append([]string{"timeout", "40"}, args...)...) == nil {
			return true
		}
		fmt.Fprintf(os.Stderr, "attempt %d of '%s' failed\n", attempt, strings.Join(args, " "))
	}
	return false
}

// exitCode is the status to exit with after err from a child: its own, else 1.
func exitCode(err error) int {
	var ee *exec.ExitError
	if errors.As(err, &ee) && ee.ExitCode() > 0 {
		return ee.ExitCode()
	}
	return 1
}

// words splits s as bash does by default: on space, tab and newline only,
// so a Unicode space stays inside its word.
func words(s string) []string {
	return strings.FieldsFunc(s, func(r rune) bool { return r == ' ' || r == '\t' || r == '\n' })
}

func main() {
	packages := append([]string{"emacs-nox"}, words(os.Getenv("EXTRA_PACKAGES"))...)

	// By default a transient network failure makes update exit 0, so ask for a
	// failure to be reported and retried. Emacs needs nothing from the repos
	// the runner image adds (packages.microsoft.com), so when the retries are
	// spent go on with the lists apt has: the download below is the gate.
	if !retry("apt-get", "-o", "APT::Update::Error-Mode=any", "update") {
		fmt.Fprintln(os.Stderr, "warning: apt-get update kept failing; using the existing package lists")
	}

	install := append([]string{"install", "--no-install-recommends", "-y"}, packages...)
	download := append([]string{"apt-get", "install", "--download-only", "--no-install-recommends", "-y"}, packages...)
	if !retry(download...) {
		os.Exit(1)
	}
	if err := start("sudo", append([]string{"apt-get"}, install...)...); err != nil {
		os.Exit(exitCode(err))
	}
}
