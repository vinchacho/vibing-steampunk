package adt

import (
	"context"
	"encoding/base64"
	"strings"
	"testing"
)

func TestSyntaxCheckClassSetSendsBothArtifacts(t *testing.T) {
	c, snapshot := includeServer{}.start(t)
	_, err := c.syntaxCheckClassSet(context.Background(), "/sap/bc/adt/oo/classes/ZCL_PROBE", "CLASS main.", "CLASS tests.")
	if err != nil {
		t.Fatalf("syntaxCheckClassSet: %v", err)
	}
	var body string
	for _, call := range snapshot() {
		if strings.Contains(call.path, "/checkruns") {
			body = call.body
		}
	}
	for _, want := range []string{
		`adtcore:uri="/sap/bc/adt/oo/classes/ZCL_PROBE"`,
		`chkrun:uri="/sap/bc/adt/oo/classes/ZCL_PROBE/source/main"`,
		`chkrun:uri="/sap/bc/adt/oo/classes/ZCL_PROBE/includes/testclasses"`,
		base64.StdEncoding.EncodeToString([]byte("CLASS main.")),
		base64.StdEncoding.EncodeToString([]byte("CLASS tests.")),
	} {
		if !strings.Contains(body, want) {
			t.Errorf("check run body lacks %s:\n%s", want, body)
		}
	}
	if strings.Count(body, "<chkrun:checkObject ") != 1 {
		t.Errorf("want one checkObject carrying both artifacts:\n%s", body)
	}
}
