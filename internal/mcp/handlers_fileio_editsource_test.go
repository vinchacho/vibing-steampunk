package mcp

import (
	"net/http"
	"net/http/httptest"
	"strings"
	"sync"
	"sync/atomic"
	"testing"
)

// TestHandleEditSource_PassesObjectURLUnchanged: EditSourceWithOptions copes
// with an uppercase object_url itself (#118), so the handler hands the URL on
// as given. A namespaced class keeps its name uppercase in vsp's own URLs, and
// lowercasing it here would send /sap/bc/adt/oo/classes/%2fdmo%2fcl_flight.
func TestHandleEditSource_PassesObjectURLUnchanged(t *testing.T) {
	var mu sync.Mutex
	var reads []string
	sap := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		w.Header().Set("X-CSRF-Token", "TOKEN")
		if r.Method == http.MethodGet {
			mu.Lock()
			reads = append(reads, r.URL.EscapedPath())
			mu.Unlock()
			// The old string is not in here, so the edit stops after the read.
			_, _ = w.Write([]byte("CLASS ltc DEFINITION FOR TESTING.\nENDCLASS."))
		}
	}))
	defer sap.Close()

	const objectURL = "/sap/bc/adt/oo/classes/%2FDMO%2FCL_FLIGHT/includes/testclasses"
	s := NewServer(&Config{BaseURL: sap.URL, Username: "TESTUSER", Client: "001", Mode: "expert"})
	if _, err := s.handleEditSource(t.Context(), newRequest(map[string]any{
		"object_url":   objectURL,
		"old_string":   "not in the source",
		"new_string":   "x",
		"syntax_check": false,
	})); err != nil {
		t.Fatalf("handleEditSource: %v", err)
	}

	mu.Lock()
	defer mu.Unlock()
	if len(reads) == 0 || reads[0] != objectURL {
		t.Errorf("source read = %v, want %q first", reads, objectURL)
	}
}

// edits[] and the single pair are alternatives, and a malformed edits list is
// refused before anything is sent to SAP.
func TestHandleEditSource_EditsRefusals(t *testing.T) {
	var requests atomic.Int32
	sap := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		requests.Add(1)
	}))
	defer sap.Close()
	s := NewServer(&Config{BaseURL: sap.URL, Username: "TESTUSER", Client: "001", Mode: "expert"})

	edit := map[string]any{"old_string": "a", "new_string": "b"}
	for name, tc := range map[string]struct {
		args map[string]any
		want string
	}{
		"both forms": {map[string]any{"object_url": "/sap/bc/adt/programs/programs/ZDEMO", "old_string": "x", "new_string": "y", "edits": []any{edit}}, "not both"},
		"no-op edit": {map[string]any{"object_url": "/sap/bc/adt/programs/programs/ZDEMO", "edits": []any{map[string]any{"old_string": "a", "new_string": "a"}}}, "changes nothing"},
		"not a list": {map[string]any{"object_url": "/sap/bc/adt/programs/programs/ZDEMO", "edits": "a->b"}, "must be an array"},
		"neither":    {map[string]any{"object_url": "/sap/bc/adt/programs/programs/ZDEMO"}, "old_string is required"},
	} {
		t.Run(name, func(t *testing.T) {
			res, err := s.handleEditSource(t.Context(), newRequest(tc.args))
			if err != nil {
				t.Fatalf("handleEditSource: %v", err)
			}
			if !res.IsError || !strings.Contains(toolResultText(t, res), tc.want) {
				t.Fatalf("want an error containing %q, got %q", tc.want, toolResultText(t, res))
			}
		})
	}
	if n := requests.Load(); n != 0 {
		t.Fatalf("refused calls sent %d requests to SAP", n)
	}
}
