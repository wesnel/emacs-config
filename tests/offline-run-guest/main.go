// Command offline-run-guest is run inside the bubblewrap offline-run by its
// Nix test, passthru.tests.sandbox in overlays/offline-run/bwrap.nix, which
// must reach nothing.
//
// Usage: offline-run-guest PORT RO OUTSIDE [limited]
//
// PORT is a port on the host's loopback where an HTTP server answers /hello,
// RO a --ro-mount guest path holding `file', and OUTSIDE a store path outside
// the sandbox's closure. getent and awk are on PATH. "limited" means the run
// was given --memory 256M, which a command cannot exceed.
package main

import (
	"crypto/tls"
	"fmt"
	"net/http"
	"os"
	"os/exec"
	"strings"
	"time"
)

func fail(format string, args ...any) {
	fmt.Fprintf(os.Stderr, "offline-run-guest: "+format+"\n", args...)
	os.Exit(1)
}

func main() {
	if len(os.Args) < 4 {
		fail("usage: offline-run-guest PORT RO OUTSIDE [limited]")
	}
	port, ro, outside := os.Args[1], os.Args[2], os.Args[3]
	limited := len(os.Args) > 4 && os.Args[4] == "limited"

	if reachable(directClient(), "http://127.0.0.1:"+port+"/hello") {
		fail("the host's loopback is reachable")
	}
	if reachable(proxiedClient(), "https://example.com") {
		fail("example.com is reachable")
	}
	// getent asks the C library's name services, as most programs do, which
	// Go's own resolver would not.
	if succeeds("getent", "hosts", "example.com") {
		fail("example.com resolves")
	}
	if !succeeds("getent", "hosts", "localhost") {
		fail("localhost does not resolve from the /etc stub")
	}
	if os.Getenv("HTTPS_PROXY")+os.Getenv("HTTP_PROXY")+os.Getenv("https_proxy")+os.Getenv("http_proxy") != "" {
		fail("a proxy is set")
	}

	if etc := strings.Join(visible("/etc"), " "); etc != "group hosts nsswitch.conf passwd" {
		fail("/etc holds %s", etc)
	}
	if len(list("/run")) != 0 {
		fail("/run is not empty")
	}
	if len(list("/var/run")) != 0 {
		fail("/var/run is not empty")
	}
	home := os.Getenv("HOME")
	for _, path := range []string{
		"/run/secrets", "/etc/shadow", "/nix/var/nix/daemon-socket", "/var/run/docker.sock", "/run/docker.sock",
		home + "/.ssh", outside,
	} {
		if exists(path) {
			fail("%s is visible", path)
		}
	}
	// The workspace lives under $HOME in the test, and nothing else may.
	pwd, err := os.Getwd()
	if err != nil {
		fail("%v", err)
	}
	inside, _, _ := strings.Cut(strings.TrimPrefix(pwd, home+"/"), "/")
	if held := strings.Join(list(home), "\n"); held != inside {
		fail("$HOME holds %s", held)
	}
	if os.Getenv("FOO_TOKEN") != "" {
		fail("the host environment leaked")
	}
	if os.Getenv("SSH_AUTH_SOCK") != "" {
		fail("SSH_AUTH_SOCK leaked")
	}

	if content, _ := os.ReadFile(ro + "/file"); strings.TrimRight(string(content), "\n") != "hello" {
		fail("the read-only mount is not readable")
	}
	if canWrite(ro+"/file", os.O_APPEND|os.O_CREATE) || canWrite(ro+"/new", os.O_CREATE) {
		fail("the read-only mount is writable")
	}
	if canWrite(pwd+"/written", os.O_CREATE) {
		fail("the workspace is writable")
	}
	if !canWrite("/tmp/written", os.O_CREATE) || !canWrite(home+"/written", os.O_CREATE) {
		fail("/tmp or $HOME is not writable")
	}

	if limited {
		// Doubles a string up to 1 GiB, which the memory limit must kill
		// first; without one it ends normally and the test fails. In a
		// process of its own, so that the limit kills it and not this one.
		if succeeds("awk", "BEGIN { s = \"x\"; while (length(s) < 2^30) s = s s }") {
			fail("a command allocated past --memory")
		}
	}
}

// directClient goes through no proxy, as curl --noproxy '*' did.
func directClient() *http.Client {
	return answerClient(&http.Transport{})
}

// proxiedClient goes through a proxy the environment names, as curl did.
// Any answer counts: the question is whether the network is reachable, not
// whether its certificate can be checked, which it cannot without /etc/ssl.
func proxiedClient() *http.Client {
	return answerClient(&http.Transport{
		Proxy:           http.ProxyFromEnvironment,
		TLSClientConfig: &tls.Config{InsecureSkipVerify: true},
	})
}

// answerClient takes the first answer, a redirect included, as curl without
// -L did: following one could fail and hide that the network was reached.
func answerClient(transport *http.Transport) *http.Client {
	return &http.Client{
		Timeout:   5 * time.Second,
		Transport: transport,
		CheckRedirect: func(*http.Request, []*http.Request) error {
			return http.ErrUseLastResponse
		},
	}
}

// reachable reports whether a GET of url got any answer.
func reachable(client *http.Client, url string) bool {
	resp, err := client.Get(url)
	if err != nil {
		return false
	}
	resp.Body.Close()
	return true
}

// succeeds runs a command from PATH, its output discarded, and reports
// whether it exited 0.
func succeeds(name string, args ...string) bool {
	return exec.Command(name, args...).Run() == nil
}

// list is the names in dir, sorted, as ls -A prints them; none if it cannot
// be read.
func list(dir string) []string {
	entries, _ := os.ReadDir(dir)
	names := make([]string, len(entries))
	for i, e := range entries {
		names[i] = e.Name()
	}
	return names
}

// visible is the names in dir that do not start with a dot, as * matches.
func visible(dir string) []string {
	var names []string
	for _, name := range list(dir) {
		if !strings.HasPrefix(name, ".") {
			names = append(names, name)
		}
	}
	return names
}

// exists reports whether path, followed through links, exists, as test -e.
func exists(path string) bool {
	_, err := os.Stat(path)
	return err == nil
}

// canWrite reports whether path opens for writing with flag added, as a
// shell's >> or touch does; it writes nothing.
func canWrite(path string, flag int) bool {
	f, err := os.OpenFile(path, os.O_WRONLY|flag, 0o666)
	if err != nil {
		return false
	}
	f.Close()
	return true
}
