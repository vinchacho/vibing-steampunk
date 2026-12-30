package main

import (
	"net/http"
	"net/http/httptest"
	"strings"
	"testing"
)

const testUIToken = "demo-token"

var debugUIRoutes = []string{"/api/state", "/api/bp", "/api/sys", "/api/listen", "/api/run", "/api/step", "/api/source", "/api/detach"}

// uiRequest is what the page itself sends; edit makes it something else.
func uiRequest(t *testing.T, path string, edit func(*http.Request)) *httptest.ResponseRecorder {
	t.Helper()
	req := httptest.NewRequestWithContext(t.Context(), http.MethodPost, "http://127.0.0.1:7799"+path, nil)
	req.Header.Set("Origin", "http://127.0.0.1:7799")
	req.Header.Set(debugUITokenHeader, testUIToken)
	if edit != nil {
		edit(req)
	}
	rec := httptest.NewRecorder()
	// The server has no debug session: a request that got past the guard into
	// a handler that talks to SAP would panic instead of answering 403 or 405.
	(&debugUIServer{target: "ZDEMO"}).handler(testUIToken).ServeHTTP(rec, req)
	return rec
}

func TestDebugUIRefusesForeignRequests(t *testing.T) {
	for name, tc := range map[string]struct {
		want int
		edit func(*http.Request)
	}{
		"no token":            {http.StatusForbidden, func(r *http.Request) { r.Header.Del(debugUITokenHeader) }},
		"wrong token":         {http.StatusForbidden, func(r *http.Request) { r.Header.Set(debugUITokenHeader, "other") }},
		"token in query only": {http.StatusForbidden, func(r *http.Request) { r.Header.Del(debugUITokenHeader); r.URL.RawQuery = "token=" + testUIToken }},
		"other site":          {http.StatusForbidden, func(r *http.Request) { r.Header.Set("Origin", "https://site.example") }},
		"other local port":    {http.StatusForbidden, func(r *http.Request) { r.Header.Set("Origin", "http://127.0.0.1:8080") }},
		"opaque origin":       {http.StatusForbidden, func(r *http.Request) { r.Header.Set("Origin", "null") }},
		"rebound host name": {http.StatusForbidden, func(r *http.Request) {
			r.Host = "site.example:7799"
			r.Header.Set("Origin", "http://site.example:7799")
		}},
		"GET":  {http.StatusMethodNotAllowed, func(r *http.Request) { r.Method = http.MethodGet }},
		"HEAD": {http.StatusMethodNotAllowed, func(r *http.Request) { r.Method = http.MethodHead }},
	} {
		for _, route := range debugUIRoutes {
			if rec := uiRequest(t, route, tc.edit); rec.Code != tc.want {
				t.Errorf("%s: %s = %d, want %d", name, route, rec.Code, tc.want)
			}
		}
	}
}

// A preflight must not be answered with permission.
func TestDebugUIGrantsNoCORS(t *testing.T) {
	rec := uiRequest(t, "/api/run", func(r *http.Request) {
		r.Method = http.MethodOptions
		r.Header.Set("Origin", "https://site.example")
	})
	if rec.Code < 400 || rec.Header().Get("Access-Control-Allow-Origin") != "" {
		t.Fatalf("preflight: %d %v", rec.Code, rec.Header())
	}
}

func TestDebugUIAcceptsItsOwnPage(t *testing.T) {
	for name, edit := range map[string]func(*http.Request){
		"page": nil,
		"localhost": func(r *http.Request) {
			r.Host = "localhost:7799"
			r.Header.Set("Origin", "http://localhost:7799")
		},
		"forwarded port": func(r *http.Request) {
			r.Host = "127.0.0.1:9000"
			r.Header.Set("Origin", "http://127.0.0.1:9000")
		},
		"curl with the token": func(r *http.Request) { r.Header.Del("Origin") },
	} {
		if rec := uiRequest(t, "/api/state", edit); rec.Code != http.StatusOK {
			t.Errorf("%s = %d: %s", name, rec.Code, rec.Body)
		}
	}
}

// The page is served without a token, so it must not hold one, and it must
// not be framed or cached.
func TestDebugUIPageIsHarmlessOnItsOwn(t *testing.T) {
	asPage := func(r *http.Request) { r.Method = http.MethodGet; r.Header = http.Header{} }
	rec := uiRequest(t, "/", asPage)
	if rec.Code != http.StatusOK || strings.Contains(rec.Body.String(), testUIToken) {
		t.Fatalf("GET / = %d, token in page: %v", rec.Code, strings.Contains(rec.Body.String(), testUIToken))
	}
	csp := rec.Header().Get("Content-Security-Policy")
	for _, want := range []string{"default-src 'none'", "script-src 'sha256-", "connect-src 'self'", "frame-ancestors 'none'"} {
		if !strings.Contains(csp, want) {
			t.Errorf("CSP lacks %q: %s", want, csp)
		}
	}
	for h, want := range map[string]string{"X-Frame-Options": "DENY", "Referrer-Policy": "no-referrer", "Cache-Control": "no-store"} {
		if got := rec.Header().Get(h); got != want {
			t.Errorf("%s = %q, want %q", h, got, want)
		}
	}
	rec = uiRequest(t, "/", func(r *http.Request) { asPage(r); r.Host = "site.example:7799" })
	if rec.Code != http.StatusForbidden {
		t.Errorf("the page under a foreign host name = %d", rec.Code)
	}
}

func TestDebugUITokenIsNewEachRun(t *testing.T) {
	a, b := newDebugUIToken(), newDebugUIToken()
	if a == b || len(a) < 32 {
		t.Fatalf("tokens %q, %q", a, b)
	}
}
