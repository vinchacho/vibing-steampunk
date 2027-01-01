package adt

import (
	"bytes"
	"context"
	"io"
	"net/http"
	"net/http/httptest"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

// captureTrace sends trace output to a buffer for the length of the test.
func captureTrace(t *testing.T) *bytes.Buffer {
	t.Helper()
	var buf bytes.Buffer
	traceOutMu.Lock()
	old := traceOut
	traceOut = &buf
	traceOutMu.Unlock()
	t.Cleanup(func() {
		traceOutMu.Lock()
		traceOut = old
		traceOutMu.Unlock()
	})
	return &buf
}

func tracedWrite(t *testing.T, mode string) string {
	t.Helper()
	t.Setenv("VSP_HTTP_TRACE", mode)
	buf := captureTrace(t)
	srv := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		_, _ = io.Copy(io.Discard, r.Body)
		w.Header().Set("X-CSRF-Token", "CSRFSECRET")
		w.Header().Add("Set-Cookie", "SAP_SESSIONID=COOKIESECRET; path=/")
		w.Header().Set("Content-Location", "/sap/bc/adt/x?_LOCK_HANDLE=HANDLESECRET&version=active")
		_, _ = io.WriteString(w, "<data>ROWSECRET</data>")
	}))
	t.Cleanup(srv.Close)
	tr := NewTransport(NewConfig(srv.URL, "TESTUSER", "PASSSECRET"))
	_, err := tr.Request(context.Background(), "/sap/bc/adt/programs/programs/zdemo/source/main", &RequestOptions{
		Method: http.MethodPut,
		Query:  map[string][]string{"lockHandle": {"HANDLESECRET"}, "corrNr": {"TR-EXAMPLE"}},
		Body:   []byte("REPORT zdemo. \" SOURCESECRET"),
	})
	if err != nil {
		t.Fatal(err)
	}
	return buf.String()
}

func TestHTTPTraceKeepsSecretsOut(t *testing.T) {
	for _, mode := range []string{"1", "true"} {
		out := tracedWrite(t, mode)
		for _, secret := range []string{"CSRFSECRET", "COOKIESECRET", "HANDLESECRET", "ROWSECRET", "SOURCESECRET", "PASSSECRET", "Basic "} {
			if strings.Contains(out, secret) {
				t.Errorf("VSP_HTTP_TRACE=%s prints %s:\n%s", mode, secret, out)
			}
		}
		// What the trace is for has to survive: where it went, what came back,
		// how the token handshake ran, and how big the bodies were.
		for _, want := range []string{"PUT http://", "/programs/programs/zdemo/source/main", "corrNr=TR-EXAMPLE", "version=active", "HTTP 200", "fetch", "28 bytes", "22 bytes"} {
			if !strings.Contains(out, want) {
				t.Errorf("VSP_HTTP_TRACE=%s lost %q:\n%s", mode, want, out)
			}
		}
	}
}

func TestHTTPTraceBodyModePrintsBodiesWithAWarning(t *testing.T) {
	out := tracedWrite(t, "body")
	for _, want := range []string{"SOURCESECRET", "ROWSECRET", "do not share"} {
		if !strings.Contains(out, want) {
			t.Errorf("the trace lacks %q:\n%s", want, out)
		}
	}
	for _, secret := range []string{"CSRFSECRET", "COOKIESECRET", "HANDLESECRET", "PASSSECRET"} {
		if strings.Contains(out, secret) {
			t.Errorf("the trace prints %s:\n%s", secret, out)
		}
	}
}

func TestDebugXMLStaysOutOfTheWorkingFolder(t *testing.T) {
	work, tmp := t.TempDir(), t.TempDir()
	t.Chdir(work)
	t.Setenv("TMPDIR", tmp)
	t.Setenv("TMP", tmp)
	t.Setenv("VSP_DEBUG_XML", "1")
	const answer = `<aunit:runResult xmlns:aunit="http://www.sap.com/adt/aunit"/>`
	if _, err := parseUnitTestResult([]byte(answer)); err != nil {
		t.Fatal(err)
	}
	if left, _ := os.ReadDir(work); len(left) != 0 {
		t.Errorf("%s was written into the working folder", left[0].Name())
	}
	files, _ := filepath.Glob(filepath.Join(tmp, "*.xml"))
	if len(files) != 1 {
		t.Fatalf("%d files in the temp folder, want 1", len(files))
	}
	if got, err := os.ReadFile(files[0]); err != nil || string(got) != answer {
		t.Errorf("the file holds %q (%v)", got, err)
	}
	if info, err := os.Stat(files[0]); err != nil || info.Mode().Perm()&0o077 != 0 {
		t.Errorf("other users can read the file: %v %v", info.Mode(), err)
	}
}

func TestTraceURL(t *testing.T) {
	for in, want := range map[string]string{
		"/sap/bc/adt/x?a=1&b=%2Fy":                  "/sap/bc/adt/x?a=1&b=%2Fy",
		"/x?lock%48andle=S&a=1":                     "/x?lock%48andle=[REDACTED]&a=1",
		"https://u:S@sap.example/x":                 "https://REDACTED@sap.example/x",
		"https://idp.example/cb?code=S&state=ok":    "https://idp.example/cb?code=[REDACTED]&state=ok",
		"https://idp.example/cb#access_token=S":     "https://idp.example/cb#REDACTED",
		"https://idp.example/sso?SAMLResponse=S%3D": "https://idp.example/sso?SAMLResponse=[REDACTED]",
		"http://sap.example/%zz?ticket=S":           "[unreadable address]",
	} {
		if got := traceURL(in); got != want {
			t.Errorf("traceURL(%q) = %q, want %q", in, got, want)
		}
	}
}
