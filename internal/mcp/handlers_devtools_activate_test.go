package mcp

import (
	"net/http"
	"net/http/httptest"
	"strings"
	"testing"

	"github.com/vinchacho/vibing-steampunk/pkg/adt"
)

const failedActivationXML = `<?xml version="1.0" encoding="utf-8"?><chkl:messages xmlns:chkl="http://www.sap.com/abapxml/checklist"><msg objDescr="Class ZCL_PROBE" type="E" line="1"><shortText><txt>LTCL is unknown</txt></shortText></msg><chkl:properties checkExecuted="true" activationExecuted="false" generationExecuted="false"/></chkl:messages>`

// A batch activation that leaves objects inactive is an error, carrying the
// messages, as Activate's already is.
func TestActivateMultipleFailureIsAnError(t *testing.T) {
	sap := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		w.Header().Set("X-CSRF-Token", "TOKEN")
		if strings.HasSuffix(r.URL.Path, "/activation") {
			w.Header().Set("Content-Type", "application/xml")
			_, _ = w.Write([]byte(failedActivationXML))
		}
	}))
	defer sap.Close()
	s := NewServer(&Config{BaseURL: sap.URL, Username: "TESTUSER", Client: "001", Mode: "expert"})

	res, err := s.handleActivateMultiple(t.Context(), newRequest(map[string]any{
		"objects": []any{map[string]any{"url": "/sap/bc/adt/oo/classes/zcl_probe", "name": "ZCL_PROBE"}},
	}))
	if err != nil {
		t.Fatalf("handleActivateMultiple: %v", err)
	}
	text := toolResultText(t, res)
	if !res.IsError {
		t.Fatalf("a failed activation must set isError; got %s", text)
	}
	if !strings.Contains(text, "LTCL is unknown") || !strings.Contains(text, `"success": false`) {
		t.Fatalf("the error must carry the messages and the result JSON: %s", text)
	}
}

func TestActivatePackageResultErrorNamesFailures(t *testing.T) {
	err := activatePackageResultError(&adt.ActivatePackageResult{Failed: []adt.ActivationFailed{{Name: "ZCL_PROBE", Type: "CLAS/OC", Reason: "LTCL is unknown"}}})
	if err == nil || !strings.Contains(err.Error(), "CLAS/OC ZCL_PROBE: LTCL is unknown") {
		t.Fatalf("err = %v", err)
	}
	if activatePackageResultError(&adt.ActivatePackageResult{}) != nil {
		t.Fatal("no failures must mean no error")
	}
	if activatePackageResultError(nil) != nil {
		t.Fatal("a nil result must mean no error")
	}
}
