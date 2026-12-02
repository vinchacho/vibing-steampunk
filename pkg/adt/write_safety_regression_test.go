// Regression tests carried over from the fork's 2026-08-15 write-safety
// audit. Upstream took most of those fixes independently; these pin what
// still matters: a lock-correlated transport is judged by transport policy
// and sent with the write, rename writes to the source endpoint and stops
// before deleting when activation fails, a failed create never deletes a
// pre-existing object, and the package marker never bypasses operation or
// transport policy.

package adt

import (
	"context"
	"errors"
	"io"
	"net/http"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

//nolint:bodyclose // Transport.Request owns and closes every synthetic response body.

// syntheticLocalLockXML is a lock response for a local ($TMP-style) object:
// a handle and no transport.
const syntheticLocalLockXML = `<?xml version="1.0" encoding="UTF-8"?>
<asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values><DATA>
    <LOCK_HANDLE>SYNTHETIC-HANDLE</LOCK_HANDLE>
  </DATA></asx:values>
</asx:abap>`

func TestActivatePackageClassifiesLogicalFailure(t *testing.T) {
	inactiveXML := `<inactiveObjects><entry><object user="SYNTHETIC"><ref uri="/sap/bc/adt/programs/programs/ZSYNTHETIC" type="PROG/P" name="ZSYNTHETIC" parentUri="/sap/bc/adt/packages/$TMP"/></object></entry></inactiveObjects>`
	activationXML := `<activation><messages><msg type="E"><shortText><txt>synthetic activation failure</txt></shortText></msg></messages></activation>`
	mock := &mockHTTPClient{responses: []*http.Response{
		newMockResponse(http.StatusOK, inactiveXML, nil),
		newMockResponse(http.StatusOK, activationXML, nil),
	}}
	cfg := NewConfig("https://sap.example.com:44300", "user", "pass")
	transport := NewTransportWithClient(cfg, mock)
	transport.setCSRFToken("synthetic-token")
	client := NewClientWithTransport(cfg, transport)

	result, err := client.ActivatePackage(context.Background(), "$TMP", 10)
	if err != nil {
		t.Fatalf("ActivatePackage() error = %v", err)
	}
	if len(result.Activated) != 0 {
		t.Fatalf("activated = %d, want 0", len(result.Activated))
	}
	if len(result.Failed) != 1 || !strings.Contains(result.Failed[0].Reason, "synthetic activation failure") {
		t.Fatalf("failed = %#v, want one logical activation failure", result.Failed)
	}
	if len(mock.requests) != 2 {
		t.Fatalf("requests = %d, want inactive lookup plus activation", len(mock.requests))
	}
}

func TestEditSource_NoPackageLookupBetweenLockAndWriteAndUnlocksOnFailure(t *testing.T) {
	mock := &methodPathMock{routes: []routedResponse{
		resp(http.MethodGet, "informationsystem/search", http.StatusOK, `<?xml version="1.0"?><adtcore:objectReferences xmlns:adtcore="http://www.sap.com/adt/core"><adtcore:objectReference adtcore:uri="/sap/bc/adt/programs/programs/zsynthetic" adtcore:type="PROG/P" adtcore:name="ZSYNTHETIC" adtcore:packageName="$TMP"/></adtcore:objectReferences>`),
		resp(http.MethodGet, "/source/main", http.StatusOK, "REPORT zsynthetic."),
		resp(http.MethodPost, "/programs/programs/ZSYNTHETIC", http.StatusOK, syntheticLocalLockXML),
		resp(http.MethodPut, "/source/main", http.StatusLocked, "synthetic lock failure"),
	}}
	cfg := NewConfig("https://sap.example.com:44300", "user", "pass", WithAllowedPackages("$TMP"))
	client := NewClientWithTransport(cfg, NewTransportWithClient(cfg, mock))
	result, err := client.EditSourceWithOptions(
		context.Background(),
		"/sap/bc/adt/programs/programs/ZSYNTHETIC",
		"REPORT zsynthetic.",
		"REPORT zsynthetic_changed.",
		&EditSourceOptions{SyntaxCheck: false},
	)
	if err != nil {
		t.Fatalf("EditSourceWithOptions returned error: %v", err)
	}
	if result == nil || !strings.Contains(result.Message, "Failed to update source") {
		t.Fatalf("unexpected result: %#v", result)
	}

	searches, lockIndex, putIndex, unlockIndex := 0, -1, -1, -1
	for i, call := range mock.calls {
		if strings.Contains(call.path, "informationsystem/search") {
			searches++
		}
		if call.method == http.MethodPost && call.query.Get("_action") == "LOCK" {
			lockIndex = i
		}
		if call.method == http.MethodPut {
			putIndex = i
		}
		if call.method == http.MethodPost && call.query.Get("_action") == "UNLOCK" {
			unlockIndex = i
		}
	}
	if searches != 1 || lockIndex < 0 || putIndex != lockIndex+1 || unlockIndex <= putIndex {
		t.Fatalf("unsafe request order: %#v", mock.calls)
	}
}

// TestLockObject_PreservesModificationSupport covers issue #141:
// MODIFICATION_SUPPORT is Modification Assistant metadata, not an edit
// permission. LockObject must preserve the value for callers without
// converting a successful server lock into a client-side rejection.
func TestLockObject_PreservesModificationSupport(t *testing.T) {
	const noModLockXML = `<?xml version="1.0" encoding="UTF-8"?>
<asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
    <DATA>
      <LOCK_HANDLE>HANDLE-X</LOCK_HANDLE>
      <CORRNR></CORRNR>
      <CORRUSER></CORRUSER>
      <CORRTEXT></CORRTEXT>
      <IS_LOCAL></IS_LOCAL>
      <IS_LINK_UP></IS_LINK_UP>
      <MODIFICATION_SUPPORT>NoModification</MODIFICATION_SUPPORT>
    </DATA>
  </asx:values>
</asx:abap>`
	mock := &methodPathMock{
		routes: []routedResponse{
			resp("", "discovery", 200, "ok"),
			resp(http.MethodPost, "/oo/classes/ZREADONLY", 200, noModLockXML),
		},
	}
	cfg := NewConfig("https://sap.example.com:44300", "user", "pass")
	transport := NewTransportWithClient(cfg, mock)
	client := NewClientWithTransport(cfg, transport)

	result, err := client.LockObject(
		context.Background(),
		"/sap/bc/adt/oo/classes/ZREADONLY",
		"MODIFY",
	)
	if err != nil {
		t.Fatalf("LockObject returned an error for valid metadata: %v", err)
	}
	if result.LockHandle != "HANDLE-X" {
		t.Errorf("LockHandle = %q, want HANDLE-X", result.LockHandle)
	}
	if result.ModificationSupport != "NoModification" {
		t.Errorf("ModificationSupport = %q, want NoModification", result.ModificationSupport)
	}
}

func TestPackageExistsUsesDirectResource(t *testing.T) {
	tests := []struct {
		name       string
		status     int
		wantExists bool
		wantErr    bool
	}{
		{name: "existing empty package", status: http.StatusOK, wantExists: true},
		{name: "missing package", status: http.StatusNotFound},
		{name: "inconclusive server error", status: http.StatusInternalServerError, wantErr: true},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			mock := &methodPathMock{routes: []routedResponse{
				resp(http.MethodGet, "/packages/$SYNTHETIC", tt.status, "synthetic response"),
			}}
			client := newReconcileClient(t, mock)
			exists, err := client.PackageExists(context.Background(), "$SYNTHETIC")
			if (err != nil) != tt.wantErr {
				t.Fatalf("error = %v, wantErr=%t", err, tt.wantErr)
			}
			if exists != tt.wantExists {
				t.Fatalf("exists = %t, want %t", exists, tt.wantExists)
			}
			if len(mock.calls) != 1 || mock.calls[0].method != http.MethodGet {
				t.Fatalf("unexpected calls: %#v", mock.calls)
			}
		})
	}
}

func TestReconcileFailedCreate_DoesNotDeletePreExistingObject(t *testing.T) {
	mock := &methodPathMock{}
	client := newReconcileClient(t, mock)
	createErr := &APIError{
		StatusCode: http.StatusBadRequest,
		Message:    "ExceptionResourceAlreadyExists: synthetic object already exists",
	}

	err := client.reconcileFailedCreate(context.Background(), CreateObjectOptions{
		ObjectType:  ObjectTypePackage,
		Name:        "$SYNTHETIC",
		PackageName: "$SYNTHETIC",
	}, createErr)
	if !errors.Is(err, createErr) {
		t.Fatalf("error = %v, want original already-exists error", err)
	}
	if len(mock.calls) != 0 {
		t.Fatalf("reconciliation touched a pre-existing object: %#v", mock.calls)
	}
}

//nolint:bodyclose // Transport.Request owns and closes every synthetic response body.
func TestRenameStopsBeforeDeletingOldObjectWhenActivationFails(t *testing.T) {
	lockXML := `<?xml version="1.0"?><asx:abap xmlns:asx="http://www.sap.com/abapxml"><asx:values><DATA><LOCK_HANDLE>SYNTHETIC-HANDLE</LOCK_HANDLE></DATA></asx:values></asx:abap>`
	activationXML := `<activation><messages><msg type="E"><shortText><txt>synthetic activation failure</txt></shortText></msg></messages></activation>`
	mock := &mockHTTPClient{responses: []*http.Response{
		newMockResponse(http.StatusOK, "REPORT zold.", nil), // Read old source.
		newMockResponse(http.StatusOK, "", nil),             // Verify package.
		newMockResponse(http.StatusCreated, "", nil),        // Create new object.
		newMockResponse(http.StatusOK, lockXML, nil),        // Lock new object.
		newMockResponse(http.StatusOK, "", nil),             // Write new source.
		newMockResponse(http.StatusOK, "", nil),             // Unlock new object.
		newMockResponse(http.StatusOK, activationXML, nil),  // Logical activation failure.
	}}
	cfg := NewConfig("https://sap.example.com:44300", "user", "pass")
	transport := NewTransportWithClient(cfg, mock)
	transport.setCSRFToken("synthetic-token")
	client := NewClientWithTransport(cfg, transport)

	result, err := client.RenameObject(context.Background(), ObjectTypeProgram, "ZOLD", "ZNEW", "$TMP", "")
	if err != nil {
		t.Fatalf("RenameObject() error = %v", err)
	}
	if result.Success {
		t.Fatal("RenameObject() success = true after logical activation failure")
	}
	if len(result.Errors) == 0 || !strings.Contains(result.Errors[0], "synthetic activation failure") {
		t.Fatalf("errors = %#v, want activation diagnostic", result.Errors)
	}
	if result.Impact != nil {
		t.Fatalf("Impact = %+v, want nil with the impact gate off (default)", result.Impact)
	}
	if len(mock.requests) != 7 {
		t.Fatalf("requests = %d, want flow to stop immediately after activation", len(mock.requests))
	}
	if got := mock.requests[4].URL.Path; !strings.HasSuffix(got, "/znew/source/main") {
		t.Fatalf("write path = %q, want new object's source endpoint", got)
	}
	for _, req := range mock.requests {
		if strings.Contains(req.URL.Path, "/zold") && req.URL.Query().Get("_action") == "LOCK" {
			t.Fatalf("old object was locked for deletion after activation failure: %s", req.URL.String())
		}
	}
}

func TestUpdateFromFile_SyntaxFailureDoesNotAcquireLock(t *testing.T) {
	filePath := filepath.Join(t.TempDir(), "zsynthetic.prog.abap")
	if err := os.WriteFile(filePath, []byte("REPORT zsynthetic.\n"), 0o600); err != nil {
		t.Fatalf("writing synthetic source fixture: %v", err)
	}

	const syntaxErrorXML = `<?xml version="1.0" encoding="UTF-8"?>
<chkrun:checkRunReports xmlns:chkrun="http://www.sap.com/adt/checkrun">
  <chkrun:checkReport>
    <chkrun:checkMessageList>
      <chkrun:checkMessage chkrun:uri="/synthetic#start=1,1" chkrun:type="E" chkrun:shortText="synthetic syntax error"/>
    </chkrun:checkMessageList>
  </chkrun:checkReport>
</chkrun:checkRunReports>`
	mock := &methodPathMock{routes: []routedResponse{
		resp("", "discovery", http.StatusOK, ""),
		resp(http.MethodPost, "/sap/bc/adt/checkruns", http.StatusOK, syntaxErrorXML),
		resp(http.MethodPost, "/sap/bc/adt/programs/programs/ZSYNTHETIC", http.StatusOK, syntheticLocalLockXML),
	}}
	cfg := NewConfig("https://sap.example.com:44300", "user", "pass")
	client := NewClientWithTransport(cfg, NewTransportWithClient(cfg, mock))

	result, err := client.UpdateFromFile(context.Background(), filePath, "")
	if err != nil {
		t.Fatalf("UpdateFromFile returned error: %v", err)
	}
	if result == nil || result.Success || len(result.SyntaxErrors) != 1 {
		t.Fatalf("unexpected result: %#v", result)
	}
	for _, call := range mock.calls {
		if call.query.Get("_action") == "LOCK" || strings.Contains(call.path, "/source/main") {
			t.Fatalf("syntax failure should stop before lock/write, calls: %#v", mock.calls)
		}
	}
}

func TestUpdateSource_ExplicitTransportOverridesLockCorrelation(t *testing.T) {
	mock := &methodPathMock{routes: []routedResponse{
		resp("", "discovery", http.StatusOK, ""),
		resp(http.MethodPost, "/programs/programs/ZSYNTHETIC", http.StatusOK, syntheticTransportLockXML),
		resp(http.MethodPut, "/source/main", http.StatusOK, ""),
	}}
	cfg := NewConfig("https://sap.example.com:44300", "user", "pass",
		WithAllowTransportableEdits(),
		WithAllowedTransports("REQ-EXPLICIT-*"),
	)
	client := NewClientWithTransport(cfg, NewTransportWithClient(cfg, mock))

	lock, err := client.LockObject(context.Background(), "/sap/bc/adt/programs/programs/ZSYNTHETIC", "MODIFY")
	if err != nil {
		t.Fatalf("LockObject failed: %v", err)
	}
	if err := client.UpdateSource(context.Background(), "/sap/bc/adt/programs/programs/ZSYNTHETIC/source/main", "REPORT zsynthetic.", lock.LockHandle, "REQ-EXPLICIT-001"); err != nil {
		t.Fatalf("UpdateSource failed: %v", err)
	}

	foundPUT := false
	for _, call := range mock.calls {
		if call.method == http.MethodPut {
			foundPUT = true
			if call.query.Get("corrNr") != "REQ-EXPLICIT-001" {
				t.Fatalf("PUT corrNr = %q, want explicit transport", call.query.Get("corrNr"))
			}
		}
	}
	if !foundPUT {
		t.Fatal("no PUT request was sent")
	}
}

func TestUpdateSource_LockCorrelationStillHonorsSafety(t *testing.T) {
	tests := []struct {
		name    string
		options []Option
	}{
		{name: "transportable edits disabled"},
		{name: "transport not allowed", options: []Option{WithAllowTransportableEdits(), WithAllowedTransports("REQ-OTHER-*")}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			mock := &methodPathMock{routes: []routedResponse{
				resp("", "discovery", http.StatusOK, ""),
				resp(http.MethodPost, "/programs/programs/ZSYNTHETIC", http.StatusOK, syntheticTransportLockXML),
			}}
			cfg := NewConfig("https://sap.example.com:44300", "user", "pass", tt.options...)
			client := NewClientWithTransport(cfg, NewTransportWithClient(cfg, mock))
			lock, err := client.LockObject(context.Background(), "/sap/bc/adt/programs/programs/ZSYNTHETIC", "MODIFY")
			if err != nil {
				t.Fatalf("LockObject failed: %v", err)
			}
			err = client.UpdateSource(context.Background(), "/sap/bc/adt/programs/programs/ZSYNTHETIC/source/main", "REPORT zsynthetic.", lock.LockHandle, "")
			if err == nil {
				t.Fatal("UpdateSource should be blocked by transport safety")
			}
			for _, call := range mock.calls {
				if call.method == http.MethodPut {
					t.Fatal("blocked mutation sent a PUT request")
				}
			}
		})
	}
}

func TestUpdateSource_PropagatesWriteFailuresWithoutBlindRetry(t *testing.T) {
	for _, status := range []int{http.StatusLocked, http.StatusConflict, http.StatusBadRequest} {
		t.Run(http.StatusText(status), func(t *testing.T) {
			mock := &methodPathMock{routes: []routedResponse{
				resp("", "discovery", http.StatusOK, ""),
				resp(http.MethodPut, "/source/main", status, "synthetic write failure"),
			}}
			cfg := NewConfig("https://sap.example.com:44300", "user", "pass")
			client := NewClientWithTransport(cfg, NewTransportWithClient(cfg, mock))
			err := client.UpdateSource(context.Background(), "/sap/bc/adt/programs/programs/ZSYNTHETIC/source/main", "REPORT zsynthetic.", "SYNTHETIC-HANDLE", "")
			var apiErr *APIError
			if !errors.As(err, &apiErr) || apiErr.StatusCode != status {
				t.Fatalf("error = %v, want API status %d", err, status)
			}
			putCount := 0
			for _, call := range mock.calls {
				if call.method == http.MethodPut {
					putCount++
				}
			}
			if putCount != 1 {
				t.Fatalf("PUT count = %d, want 1", putCount)
			}
		})
	}
}

func TestUpdateSource_UsesLockCorrelationTransport(t *testing.T) {
	mock := &methodPathMock{routes: []routedResponse{
		resp("", "discovery", http.StatusOK, ""),
		resp(http.MethodPost, "/programs/programs/ZSYNTHETIC", http.StatusOK, syntheticTransportLockXML),
		resp(http.MethodPut, "/source/main", http.StatusOK, ""),
	}}
	cfg := NewConfig("https://sap.example.com:44300", "user", "pass",
		WithAllowTransportableEdits(),
		WithAllowedTransports("REQ-SYN-*"),
	)
	client := NewClientWithTransport(cfg, NewTransportWithClient(cfg, mock))

	lock, err := client.LockObject(context.Background(), "/sap/bc/adt/programs/programs/ZSYNTHETIC", "MODIFY")
	if err != nil {
		t.Fatalf("LockObject failed: %v", err)
	}
	if err := client.UpdateSource(context.Background(), "/sap/bc/adt/programs/programs/ZSYNTHETIC/source/main", "REPORT zsynthetic.", lock.LockHandle, ""); err != nil {
		t.Fatalf("UpdateSource failed: %v", err)
	}

	for _, call := range mock.calls {
		if call.method == http.MethodPut {
			if got := call.query.Get("corrNr"); got != "REQ-SYN-001" {
				t.Fatalf("PUT corrNr = %q, want REQ-SYN-001", got)
			}
			return
		}
	}
	t.Fatal("no PUT request was sent")
}

func newWorkflowStatusResponse(status int, body string) *http.Response {
	return &http.Response{
		StatusCode: status,
		Body:       io.NopCloser(strings.NewReader(body)),
		Header:     http.Header{"X-CSRF-Token": []string{"test-token"}},
	}
}

const syntheticTransportLockXML = `<?xml version="1.0" encoding="UTF-8"?>
<asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values><DATA>
    <LOCK_HANDLE>SYNTHETIC-HANDLE</LOCK_HANDLE>
    <CORRNR>REQ-SYN-001</CORRNR>
    <MODIFICATION_SUPPORT>NoModification</MODIFICATION_SUPPORT>
  </DATA></asx:values>
</asx:abap>`

func TestMutationPackageMarkerDoesNotBypassOperationOrTransportPolicy(t *testing.T) {
	const objectURL = "/sap/bc/adt/programs/programs/ZSYNTHETIC"
	ctx := withMutationPackageChecked(context.Background(), objectURL)
	t.Run("operation", func(t *testing.T) {
		cfg := NewConfig("https://sap.example.com:44300", "user", "pass", WithSafety(SafetyConfig{DisallowedOps: "U"}))
		client := NewClientWithTransport(cfg, NewTransportWithClient(cfg, &methodPathMock{}))
		if err := client.checkMutation(ctx, MutationContext{Op: OpUpdate, OpName: "synthetic update", ObjectURL: objectURL}); err == nil {
			t.Fatal("marked context bypassed operation policy")
		}
	})
	t.Run("transport", func(t *testing.T) {
		cfg := NewConfig("https://sap.example.com:44300", "user", "pass")
		client := NewClientWithTransport(cfg, NewTransportWithClient(cfg, &methodPathMock{}))
		if err := client.checkMutation(ctx, MutationContext{Op: OpUpdate, OpName: "synthetic update", ObjectURL: objectURL, Transport: "REQ-SYN-001"}); err == nil {
			t.Fatal("marked context bypassed transport policy")
		}
	})
}
