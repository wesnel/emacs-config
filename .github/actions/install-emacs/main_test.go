package main

import (
	"bytes"
	"errors"
	"os"
	"os/exec"
	"path/filepath"
	"reflect"
	"regexp"
	"strings"
	"testing"
)

// program is how the tests start the installer: the binary TestMain builds,
// or the words of INSTALL_EMACS_COMMAND when set (e.g. "bash install.sh"),
// which runs the same scenarios against another implementation.
var program []string

func TestMain(m *testing.M) {
	os.Exit(testMain(m))
}

func testMain(m *testing.M) int {
	if cmd := os.Getenv("INSTALL_EMACS_COMMAND"); cmd != "" {
		program = strings.Fields(cmd)
		return m.Run()
	}
	dir, err := os.MkdirTemp("", "install-emacs-bin-")
	if err != nil {
		panic(err)
	}
	defer os.RemoveAll(dir)
	bin := filepath.Join(dir, "install-emacs")
	if out, err := exec.Command("go", "build", "-o", bin, ".").CombinedOutput(); err != nil {
		panic("go build: " + err.Error() + "\n" + string(out))
	}
	program = []string{bin}
	return m.Run()
}

// sudo and timeout just run their command, and apt-get is a stand-in: the
// real one needs root and the network. It logs each call and fails the
// first UPDATE_FAILS updates and DOWNLOAD_FAILS downloads, as a stalled
// mirror's `timeout` kill does (exit 124).
var stubs = map[string]string{
	"sudo": "#!/bin/bash\nexec \"$@\"\n",
	// Hands its duration to the command it runs, so apt-get can record it.
	"timeout": "#!/bin/bash\nexport UNDER_TIMEOUT=\"$1\"\nshift\nexec \"$@\"\n",
	"apt-get": `#!/bin/bash
echo "$*" >> "$LOG"
echo "apt-get stdout"
echo "apt-get stderr" >&2
kind=install
case "$*" in
  *" update"*) kind=update ;;
  *--download-only*) kind=download ;;
esac
echo "$kind ${UNDER_TIMEOUT:-none}" >> "$LOG.timeouts"
case "$kind" in
  update) [ "$(grep -c ' update$' "$LOG")" -le "${UPDATE_FAILS:-0}" ] && exit 124 ;;
  download) [ "$(grep -c -- '--download-only' "$LOG")" -le "${DOWNLOAD_FAILS:-0}" ] && exit 124 ;;
esac
exit 0
`,
}

type opts struct {
	extra         *string // EXTRA_PACKAGES; nil leaves it unset
	updateFails   string
	downloadFails string
}

type result struct {
	status    int
	stdout    string
	stderr    string
	calls     []string
	timeouts  [][]string // each call's kind and the timeout duration it ran under, or "none"
	updates   int
	downloads int
	installs  int
}

func str(s string) *string { return &s }

func lines(t *testing.T, path string) []string {
	t.Helper()
	b, err := os.ReadFile(path)
	if err != nil {
		t.Fatal(err)
	}
	var out []string
	for _, l := range strings.Split(string(b), "\n") {
		if l != "" {
			out = append(out, l)
		}
	}
	return out
}

func run(t *testing.T, o opts) result {
	t.Helper()
	root := t.TempDir()
	bin := filepath.Join(root, "bin")
	if err := os.Mkdir(bin, 0o755); err != nil {
		t.Fatal(err)
	}
	for name, body := range stubs {
		if err := os.WriteFile(filepath.Join(bin, name), []byte(body), 0o755); err != nil {
			t.Fatal(err)
		}
	}
	log := filepath.Join(root, "log")
	if err := os.WriteFile(log, nil, 0o644); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(log+".timeouts", nil, 0o644); err != nil {
		t.Fatal(err)
	}
	cmd := exec.Command(program[0], program[1:]...)
	cmd.Env = []string{
		"PATH=" + bin + ":" + os.Getenv("PATH"),
		"LOG=" + log,
		"UPDATE_FAILS=" + o.updateFails,
		"DOWNLOAD_FAILS=" + o.downloadFails,
	}
	if o.extra != nil {
		cmd.Env = append(cmd.Env, "EXTRA_PACKAGES="+*o.extra)
	}
	var stdout, stderr bytes.Buffer
	cmd.Stdout, cmd.Stderr = &stdout, &stderr
	status := 0
	if err := cmd.Run(); err != nil {
		var ee *exec.ExitError
		if !errors.As(err, &ee) {
			t.Fatal(err)
		}
		status = ee.ExitCode()
	}
	r := result{status: status, stdout: stdout.String(), stderr: stderr.String(), calls: lines(t, log)}
	for _, l := range lines(t, log+".timeouts") {
		r.timeouts = append(r.timeouts, strings.Split(l, " "))
	}
	for _, c := range r.calls {
		switch {
		case strings.HasSuffix(c, " update"):
			r.updates++
		case strings.Contains(c, "--download-only"):
			r.downloads++
		case strings.HasPrefix(c, "install"):
			r.installs++
		}
	}
	return r
}

func counts(r result) [3]int { return [3]int{r.updates, r.downloads, r.installs} }

func TestCleanRunUpdatesDownloadsAndInstallsOnceEach(t *testing.T) {
	r := run(t, opts{})
	if r.status != 0 {
		t.Fatalf("status %d, stderr %q", r.status, r.stderr)
	}
	if got := counts(r); got != [3]int{1, 1, 1} {
		t.Errorf("update/download/install = %v, want [1 1 1]", got)
	}
}

func TestUpdateAndDownloadRunUnderTimeout40TheInstallUnderNone(t *testing.T) {
	r := run(t, opts{})
	want := [][]string{{"update", "40"}, {"download", "40"}, {"install", "none"}}
	if !reflect.DeepEqual(r.timeouts, want) {
		t.Errorf("timeouts = %v, want %v", r.timeouts, want)
	}
}

func TestDownloadThatTimesOutOnceIsRetriedThenInstalled(t *testing.T) {
	r := run(t, opts{downloadFails: "1"})
	if r.status != 0 {
		t.Fatalf("status %d", r.status)
	}
	if got := counts(r); got != [3]int{1, 2, 1} {
		t.Errorf("counts = %v, want [1 2 1]", got)
	}
	want := "attempt 1 of 'apt-get install --download-only --no-install-recommends -y emacs-nox' failed"
	if !strings.Contains(r.stderr, want+"\n") {
		t.Errorf("stderr %q lacks %q", r.stderr, want)
	}
}

func TestRunFailsAndInstallsNothingWhenEveryDownloadAttemptFails(t *testing.T) {
	r := run(t, opts{downloadFails: "3"})
	if r.status == 0 {
		t.Fatal("status 0, want failure")
	}
	if r.downloads != 3 || r.installs != 0 {
		t.Errorf("downloads, installs = %d, %d, want 3, 0", r.downloads, r.installs)
	}
	for n := 1; n <= 3; n++ {
		re := regexp.MustCompile(`(?m)^attempt ` + string(rune('0'+n)) + ` of 'apt-get install --download-only .*' failed$`)
		if !re.MatchString(r.stderr) {
			t.Errorf("stderr %q lacks attempt %d line", r.stderr, n)
		}
	}
}

func TestUpdateThatFailsOnceIsRetried(t *testing.T) {
	r := run(t, opts{updateFails: "1"})
	if r.status != 0 {
		t.Fatalf("status %d", r.status)
	}
	if got := counts(r); got != [3]int{2, 1, 1} {
		t.Errorf("counts = %v, want [2 1 1]", got)
	}
	want := "attempt 1 of 'apt-get -o APT::Update::Error-Mode=any update' failed\n"
	if !strings.Contains(r.stderr, want) {
		t.Errorf("stderr %q lacks %q", r.stderr, want)
	}
}

func TestUpdateThatKeepsFailingWarnsAndGoesOnToTheDownload(t *testing.T) {
	r := run(t, opts{updateFails: "3"})
	if r.status != 0 {
		t.Fatalf("status %d", r.status)
	}
	if got := counts(r); got != [3]int{3, 1, 1} {
		t.Errorf("counts = %v, want [3 1 1]", got)
	}
	want := "warning: apt-get update kept failing; using the existing package lists\n"
	if !strings.Contains(r.stderr, want) {
		t.Errorf("stderr %q lacks %q", r.stderr, want)
	}
}

func TestUpdateAsksAptToReportATransientFailure(t *testing.T) {
	r := run(t, opts{})
	if !strings.HasSuffix(r.calls[0], "-o APT::Update::Error-Mode=any update") {
		t.Errorf("first call %q", r.calls[0])
	}
}

func TestExtraPackagesFollowEmacsNoxAndNoneAddsNothing(t *testing.T) {
	none := run(t, opts{extra: str("")})
	unset := run(t, opts{})
	one := run(t, opts{extra: str("elpa-markdown-mode")})
	two := run(t, opts{extra: str("a  b")})
	download := func(r result) string {
		for _, c := range r.calls {
			if strings.Contains(c, "--download-only") {
				return c
			}
		}
		return ""
	}
	for _, c := range []struct{ got, want string }{
		{download(none), "install --download-only --no-install-recommends -y emacs-nox"},
		{download(unset), "install --download-only --no-install-recommends -y emacs-nox"},
		{download(one), "install --download-only --no-install-recommends -y emacs-nox elpa-markdown-mode"},
		{download(two), "install --download-only --no-install-recommends -y emacs-nox a b"},
		{one.calls[len(one.calls)-1], "install --no-install-recommends -y emacs-nox elpa-markdown-mode"},
	} {
		if c.got != c.want {
			t.Errorf("call %q, want %q", c.got, c.want)
		}
	}
}

// bash splits on space, tab and newline only: a non-breaking space (U+00A0)
// stays inside its word.
func TestExtraPackagesSplitOnSpaceTabAndNewlineOnly(t *testing.T) {
	r := run(t, opts{extra: str("a\tb\nc d e")})
	want := "install --no-install-recommends -y emacs-nox a b c d e"
	if got := r.calls[len(r.calls)-1]; got != want {
		t.Errorf("call %q, want %q", got, want)
	}
}

func TestChildOutputGoesToTheSameStreams(t *testing.T) {
	r := run(t, opts{})
	// Three apt-get calls, each printing one line to each stream.
	if got := strings.Count(r.stdout, "apt-get stdout\n"); got != 3 {
		t.Errorf("stdout %q has %d child lines, want 3", r.stdout, got)
	}
	if got := strings.Count(r.stderr, "apt-get stderr\n"); got != 3 {
		t.Errorf("stderr %q has %d child lines, want 3", r.stderr, got)
	}
	if strings.Contains(r.stdout, "stderr") || strings.Contains(r.stderr, "stdout") {
		t.Errorf("streams mixed: stdout %q stderr %q", r.stdout, r.stderr)
	}
}
