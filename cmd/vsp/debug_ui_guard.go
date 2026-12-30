package main

import (
	"bytes"
	"crypto/rand"
	"crypto/sha256"
	"crypto/subtle"
	"encoding/base64"
	"net"
	"net/http"
	"strings"
)

// debugUITokenHeader carries the run's secret. A header of our own also makes
// the browser ask permission before a foreign site may send it, and nothing
// here ever grants that.
const debugUITokenHeader = "X-VSP-Token" //nolint:gosec // a header name, not a credential

// newDebugUIToken makes the secret for one run.
func newDebugUIToken() string { return rand.Text() + rand.Text() }

// guardDebugUI decides who may use the debugger page. Its API sets breakpoints
// and calls function modules as the logged-on user, and any website open in
// the same browser can send requests to 127.0.0.1, so listening on the local
// address alone protects nothing.
//
// The page itself is served without the token: it holds no secret and can do
// nothing until it is given one.
func guardDebugUI(token string, next http.Handler) http.Handler {
	return http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		h := w.Header()
		h.Set("X-Frame-Options", "DENY")
		h.Set("X-Content-Type-Options", "nosniff")
		h.Set("Referrer-Policy", "no-referrer")
		h.Set("Cache-Control", "no-store")

		// A foreign name that resolves to 127.0.0.1 (DNS rebinding) would make
		// a foreign page same-origin with this server.
		if !isLocalHost(r.Host) {
			http.Error(w, "refused: open the debugger under 127.0.0.1 or localhost", http.StatusForbidden)
			return
		}
		if !strings.HasPrefix(r.URL.Path, "/api/") {
			next.ServeHTTP(w, r)
			return
		}
		if r.Method != http.MethodPost {
			h.Set("Allow", http.MethodPost)
			http.Error(w, "refused: use POST", http.StatusMethodNotAllowed)
			return
		}
		if origin := r.Header.Get("Origin"); origin != "" && origin != "http://"+r.Host {
			http.Error(w, "refused: the request comes from another site", http.StatusForbidden)
			return
		}
		if subtle.ConstantTimeCompare([]byte(r.Header.Get(debugUITokenHeader)), []byte(token)) != 1 {
			http.Error(w, "Not connected. Open the full link that vsp printed in the terminal; each run has a new one.", http.StatusForbidden)
			return
		}
		next.ServeHTTP(w, r)
	})
}

// isLocalHost reports whether a Host header names this machine. The port is
// not compared: a forwarded port is still local.
func isLocalHost(host string) bool {
	if name, _, err := net.SplitHostPort(host); err == nil {
		host = name
	}
	return strings.EqualFold(host, "localhost") || host == "127.0.0.1"
}

// debugUIPolicy lets the page run its own script and talk to this server, and
// nothing else: text from SAP that reached the page as markup could not run.
func debugUIPolicy(page []byte) string {
	_, rest, _ := bytes.Cut(page, []byte("<script>"))
	script, _, _ := bytes.Cut(rest, []byte("</script>"))
	sum := sha256.Sum256(script)
	return "default-src 'none'; style-src 'unsafe-inline'; connect-src 'self'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'; " +
		"script-src 'sha256-" + base64.StdEncoding.EncodeToString(sum[:]) + "'"
}
