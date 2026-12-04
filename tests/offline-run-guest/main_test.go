package main

import (
	"net"
	"net/http"
	"net/http/httptest"
	"os"
	"testing"
)

func TestMain(m *testing.M) {
	// Nothing here leaves loopback; a request that tries fails at this proxy
	// rather than leaving the machine.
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

// A redirect is an answer: the network was reached, whatever the redirect
// points at, as for curl without -L. The redirect here points at a scheme no
// client can follow, so following it would fail.
func redirect(w http.ResponseWriter, r *http.Request) {
	http.Redirect(w, r, "ftp://offline-run-guest.invalid/", http.StatusFound)
}

func TestARedirectIsReachable(t *testing.T) {
	plain := httptest.NewServer(http.HandlerFunc(redirect))
	defer plain.Close()
	if !reachable(directClient(), plain.URL+"/hello") {
		t.Error("the direct client took a redirect for unreachable")
	}

	secure := httptest.NewTLSServer(http.HandlerFunc(redirect))
	defer secure.Close()
	if !reachable(proxiedClient(), secure.URL) {
		t.Error("the proxied client took a redirect for unreachable")
	}
}
