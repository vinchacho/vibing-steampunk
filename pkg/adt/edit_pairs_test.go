package adt

import (
	"context"
	"encoding/base64"
	"io"
	"net/http"
	"net/http/httptest"
	"regexp"
	"strings"
	"sync"
	"testing"
)

func TestApplyEditsInOrder(t *testing.T) {
	src := "WRITE / 'x'.\n"
	got, counts, miss := applyEdits(src, []EditPair{
		{OldString: "WRITE / 'x'.", NewString: "WRITE / 'x'.\nWRITE / 'marker'."},
		{OldString: "'marker'", NewString: "'y'"}, // matches text the first edit inserted
	}, false, "")
	if miss != "" {
		t.Fatalf("miss = %q", miss)
	}
	if got != "WRITE / 'x'.\nWRITE / 'y'.\n" {
		t.Fatalf("got %q", got)
	}
	if len(counts) != 2 || counts[0] != 1 || counts[1] != 1 {
		t.Fatalf("counts = %v", counts)
	}
}

func TestApplyEditsNamesTheEditThatMissed(t *testing.T) {
	_, counts, miss := applyEdits("a\nb\n", []EditPair{
		{OldString: "a", NewString: "A"},
		{OldString: "zzz", NewString: "Z"},
	}, false, "")
	if !strings.Contains(miss, "edits[1].old_string not found") {
		t.Fatalf("miss = %q", miss)
	}
	if len(counts) != 2 || counts[1] != 0 {
		t.Fatalf("counts = %v", counts)
	}
}

func TestApplyEditsAmbiguousUnlessReplaceAll(t *testing.T) {
	_, _, miss := applyEdits("x x\n", []EditPair{{OldString: "x", NewString: "y"}, {OldString: "y", NewString: "z"}}, false, "")
	if !strings.Contains(miss, "edits[0].old_string matches 2 locations") {
		t.Fatalf("miss = %q", miss)
	}
	got, _, miss := applyEdits("x x\n", []EditPair{{OldString: "x", NewString: "y", ReplaceAll: true}, {OldString: "y y", NewString: "z"}}, false, "")
	if miss != "" || got != "z\n" {
		t.Fatalf("got %q miss %q", got, miss)
	}
}

// One pair keeps the messages EditSource has always returned.
func TestApplyEditsSinglePairKeepsLegacyMessages(t *testing.T) {
	_, _, miss := applyEdits("a\n", []EditPair{{OldString: "zzz", NewString: "Z"}}, false, "")
	if miss != "old_string not found in source. Check for exact match (including whitespace, line breaks, case)." {
		t.Fatalf("miss = %q", miss)
	}
	_, _, miss = applyEdits("a a\n", []EditPair{{OldString: "a", NewString: "b"}}, false, "FOO")
	if miss != "old_string matches 2 locations in method FOO (not unique). Set replaceAll=true or include more context." {
		t.Fatalf("miss = %q", miss)
	}
}

func TestValidateEditPairs(t *testing.T) {
	for name, edits := range map[string][]EditPair{
		"empty":    {},
		"no old":   {{OldString: "", NewString: "x"}},
		"no-op":    {{OldString: "a", NewString: "a"}},
		"too many": make([]EditPair, MaxEditPairs+1),
	} {
		if err := ValidateEditPairs(edits); err == nil {
			t.Errorf("%s: want an error", name)
		}
	}
	if err := ValidateEditPairs([]EditPair{{OldString: "a", NewString: "b"}}); err != nil {
		t.Errorf("valid edit refused: %v", err)
	}
}

// declImplCheckServer stands in for SAP's compiler on one rule: a local class
// method needs both its declaration and its implementation. The check run
// reports an error when the checked content has one without the other, which
// is exactly why adding a method used to need two EditSource calls that each
// failed.
type editCall struct{ method, path, action, body string }

func declImplCheckServer(t *testing.T, source string) (*Client, func() []editCall) {
	t.Helper()
	var mu sync.Mutex
	var calls []editCall
	content := regexp.MustCompile(`<chkrun:content>([^<]*)</chkrun:content>`)
	srv := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		body, _ := io.ReadAll(r.Body)
		mu.Lock()
		calls = append(calls, editCall{r.Method, r.URL.Path, r.URL.Query().Get("_action"), string(body)})
		mu.Unlock()
		w.Header().Set("x-csrf-token", "TOKEN")
		switch {
		case strings.Contains(r.URL.Path, "checkruns"):
			decoded := ""
			if m := content.FindStringSubmatch(string(body)); m != nil {
				raw, _ := base64.StdEncoding.DecodeString(m[1])
				decoded = string(raw)
			}
			hasDecl := strings.Contains(decoded, "CLASS-METHODS b.")
			hasImpl := strings.Contains(decoded, "METHOD b.")
			w.Header().Set("Content-Type", "application/xml")
			if hasDecl != hasImpl {
				_, _ = w.Write([]byte(`<?xml version="1.0"?><chkrun:checkRunReports xmlns:chkrun="http://www.sap.com/adt/checkrun"><chkrun:checkReport><chkrun:checkMessageList><chkrun:checkMessage chkrun:uri="/sap/bc/adt/programs/programs/ZDEMO_EDIT/source/main#start=4,0" chkrun:type="E" chkrun:shortText="Method B is not declared or not implemented"/></chkrun:checkMessageList></chkrun:checkReport></chkrun:checkRunReports>`))
				return
			}
			_, _ = w.Write([]byte(`<?xml version="1.0"?><chkrun:checkRunReports xmlns:chkrun="http://www.sap.com/adt/checkrun"/>`))
		case r.URL.Query().Get("_action") == "LOCK":
			w.Header().Set("Content-Type", "application/xml")
			_, _ = w.Write([]byte(`<?xml version="1.0"?><asx:abap xmlns:asx="http://www.sap.com/abapxml"><asx:values><DATA><LOCK_HANDLE>HANDLE-1</LOCK_HANDLE></DATA></asx:values></asx:abap>`))
		case r.Method == http.MethodGet && strings.HasSuffix(r.URL.Path, "/source/main"):
			_, _ = w.Write([]byte(source))
		default:
			w.WriteHeader(http.StatusOK)
		}
	}))
	t.Cleanup(srv.Close)
	return NewClient(srv.URL, "TESTUSER", "pw"), func() []editCall {
		mu.Lock()
		defer mu.Unlock()
		return append([]editCall(nil), calls...)
	}
}

const localClassProgram = "REPORT zdemo_edit.\nCLASS lcl DEFINITION.\n  PUBLIC SECTION.\n    CLASS-METHODS a.\nENDCLASS.\nCLASS lcl IMPLEMENTATION.\n  METHOD a.\n  ENDMETHOD.\nENDCLASS.\n"

var addMethodB = []EditPair{
	{OldString: "    CLASS-METHODS a.\n", NewString: "    CLASS-METHODS a.\n    CLASS-METHODS b.\n"},
	{OldString: "  METHOD a.\n  ENDMETHOD.\n", NewString: "  METHOD a.\n  ENDMETHOD.\n  METHOD b.\n  ENDMETHOD.\n"},
}

func countEditCalls(calls []editCall, keep func(editCall) bool) int {
	n := 0
	for _, c := range calls {
		if keep(c) {
			n++
		}
	}
	return n
}

func TestEditSourceAddsAMethodWithOneCheck(t *testing.T) {
	c, snapshot := declImplCheckServer(t, localClassProgram)
	res, err := c.EditSourceWithOptions(context.Background(), "/sap/bc/adt/programs/programs/ZDEMO_EDIT", "", "",
		&EditSourceOptions{SyntaxCheck: true, Edits: addMethodB})
	if err != nil {
		t.Fatalf("EditSourceWithOptions: %v", err)
	}
	if !res.Success {
		t.Fatalf("want success, got %q (syntax errors %v)", res.Message, res.SyntaxErrors)
	}
	calls := snapshot()
	if n := countEditCalls(calls, func(c editCall) bool { return strings.Contains(c.path, "checkruns") }); n != 1 {
		t.Errorf("check runs = %d, want 1", n)
	}
	var puts []editCall
	for _, c := range calls {
		if c.method == http.MethodPut {
			puts = append(puts, c)
		}
	}
	if len(puts) != 1 || !strings.Contains(puts[0].body, "CLASS-METHODS b.") || !strings.Contains(puts[0].body, "METHOD b.") {
		t.Fatalf("want one PUT carrying both edits, got %+v", puts)
	}
	if len(res.EditMatchCounts) != 2 || res.EditMatchCounts[0] != 1 || res.EditMatchCounts[1] != 1 {
		t.Errorf("EditMatchCounts = %v", res.EditMatchCounts)
	}
}

// The same change as one pair fails the check, which is the gap this closes.
func TestEditSourceOneHalfOfAMethodStillFails(t *testing.T) {
	c, snapshot := declImplCheckServer(t, localClassProgram)
	res, err := c.EditSourceWithOptions(context.Background(), "/sap/bc/adt/programs/programs/ZDEMO_EDIT",
		addMethodB[1].OldString, addMethodB[1].NewString, &EditSourceOptions{SyntaxCheck: true})
	if err != nil {
		t.Fatalf("EditSourceWithOptions: %v", err)
	}
	if res.Success || len(res.SyntaxErrors) == 0 {
		t.Fatalf("an implementation without its declaration must fail the check: %+v", res)
	}
	if n := countEditCalls(snapshot(), func(c editCall) bool { return c.method == http.MethodPut }); n != 0 {
		t.Fatalf("PUTs = %d, want 0", n)
	}
}

func TestEditSourceEditsMissSendsNothing(t *testing.T) {
	c, snapshot := declImplCheckServer(t, localClassProgram)
	res, err := c.EditSourceWithOptions(context.Background(), "/sap/bc/adt/programs/programs/ZDEMO_EDIT", "", "",
		&EditSourceOptions{SyntaxCheck: true, Edits: []EditPair{addMethodB[0], {OldString: "not there", NewString: "x"}}})
	if err != nil {
		t.Fatalf("EditSourceWithOptions: %v", err)
	}
	if res.Success || !strings.Contains(res.Message, "edits[1].old_string not found") {
		t.Fatalf("result = %+v", res)
	}
	if n := countEditCalls(snapshot(), func(c editCall) bool {
		return c.action == "LOCK" || c.method == http.MethodPut || strings.Contains(c.path, "checkruns")
	}); n != 0 {
		t.Fatalf("a miss must stop before check, lock and write; %d such calls", n)
	}
}

func TestEditSourceRefusesBothForms(t *testing.T) {
	c, snapshot := declImplCheckServer(t, localClassProgram)
	_, err := c.EditSourceWithOptions(context.Background(), "/sap/bc/adt/programs/programs/ZDEMO_EDIT", "a", "b",
		&EditSourceOptions{SyntaxCheck: true, Edits: addMethodB})
	if err == nil || !strings.Contains(err.Error(), "not both") {
		t.Fatalf("err = %v", err)
	}
	if len(snapshot()) != 0 {
		t.Fatal("a refused call must send nothing")
	}
}
