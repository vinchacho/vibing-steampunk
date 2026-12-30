package main

import (
	"io"
	"net/http"
	"net/http/httptest"
	"strings"
	"sync"
	"testing"

	"github.com/spf13/cobra"
)

// The commands name an object to SAP by its address: in the path for an edit,
// in the body for a test or an ATC run.
func TestCommandsEscapeANamespacedNameOnce(t *testing.T) {
	var mu sync.Mutex
	var sent strings.Builder
	srv := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		body, _ := io.ReadAll(r.Body)
		mu.Lock()
		sent.WriteString(r.URL.EscapedPath() + "\n" + string(body) + "\n")
		mu.Unlock()
		w.Header().Set("X-CSRF-Token", "TOKEN")
		_, _ = io.WriteString(w, "WL1")
	}))
	t.Cleanup(srv.Close)
	t.Chdir(t.TempDir())
	t.Setenv("SAP_URL", srv.URL)
	t.Setenv("SAP_USER", "TESTUSER")
	t.Setenv("SAP_PASSWORD", "x")

	setFlag := func(cmd *cobra.Command, name, value string) {
		old := cmd.Flags().Lookup(name).Value.String()
		if err := cmd.Flags().Set(name, value); err != nil {
			t.Fatal(err)
		}
		t.Cleanup(func() { _ = cmd.Flags().Set(name, old) })
	}
	setFlag(sourceEditCmd, "old", "absent")
	setFlag(sourceEditCmd, "new", "x")
	setFlag(atcCmd, "variant", "DEMO")

	run := func(label, want string, f func() error) {
		t.Helper()
		mu.Lock()
		sent.Reset()
		mu.Unlock()
		_ = f() // the server's answers are no use to the command; its requests are
		mu.Lock()
		defer mu.Unlock()
		if !strings.Contains(sent.String(), want) {
			t.Errorf("%s: %s was not sent:\n%s", label, want, sent.String())
		}
	}
	for name, enc := range map[string]string{
		"ZCL_DEMO": "zcl_demo", "/DMO/CL_DEMO": "%2Fdmo%2Fcl_demo", "%2FDMO%2FCL_DEMO": "%2Fdmo%2Fcl_demo",
	} {
		want := "/sap/bc/adt/oo/classes/" + enc
		run("source edit "+name, want+"/source/main", func() error { return runSourceEdit(sourceEditCmd, []string{"CLAS", name}) })
		run("test "+name, want+`"`, func() error { return runTest(testCmd, []string{"CLAS", name}) })
		run("atc "+name, want+`"`, func() error { return runATC(atcCmd, []string{"CLAS", name}) })
	}
	for pkg, enc := range map[string]string{"$TMP": "$TMP", "/DMO/FLIGHT": "%2FDMO%2FFLIGHT", "%2FDMO%2FFLIGHT": "%2FDMO%2FFLIGHT"} {
		setFlag(testCmd, "package", pkg)
		run("test --package "+pkg, "/sap/bc/adt/packages/"+enc+`"`, func() error { return runTest(testCmd, nil) })
	}
}
