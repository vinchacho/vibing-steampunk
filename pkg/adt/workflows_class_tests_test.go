package adt

import (
	"context"
	"encoding/base64"
	"errors"
	"fmt"
	"net/http"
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

const probeMain = "CLASS zcl_probe DEFINITION PUBLIC. PUBLIC SECTION. METHODS b. ENDCLASS. CLASS zcl_probe IMPLEMENTATION. METHOD b. ENDMETHOD. ENDCLASS."
const probeTests = "CLASS ltcl DEFINITION FOR TESTING. PRIVATE SECTION. METHODS t FOR TESTING. ENDCLASS. CLASS ltcl IMPLEMENTATION. METHOD t. NEW zcl_probe( )->b( ). ENDMETHOD. ENDCLASS."

const testIncludeErrorCheck = `<?xml version="1.0" encoding="UTF-8"?><chkrun:checkRunReports xmlns:chkrun="http://www.sap.com/adt/checkrun"><chkrun:checkReport><chkrun:checkMessageList><chkrun:checkMessage chkrun:uri="/sap/bc/adt/oo/classes/ZCL_PROBE/includes/testclasses#start=1,60" chkrun:type="E" chkrun:shortText="Method B is unknown"/></chkrun:checkMessageList></chkrun:checkReport></chkrun:checkRunReports>`

func writeProbeWithTests(t *testing.T, c *Client) *WriteSourceResult {
	t.Helper()
	res, err := c.WriteSource(context.Background(), "CLAS", "ZCL_PROBE", probeMain,
		&WriteSourceOptions{Mode: WriteModeUpdate, TestSource: probeTests})
	if err != nil {
		t.Fatalf("WriteSource: %v", err)
	}
	return res
}

func TestWriteClassWithTestsCheckFailureWritesNothing(t *testing.T) {
	c, snapshot := includeServer{checkBody: testIncludeErrorCheck}.start(t)
	res := writeProbeWithTests(t, c)
	if res.Success {
		t.Fatal("a failed check must not report success")
	}
	if puts := putPaths(snapshot()); len(puts) != 0 {
		t.Fatalf("PUTs = %v, want none", puts)
	}
	for _, call := range snapshot() {
		if call.action == "LOCK" {
			t.Fatal("a failed check must stop before the lock")
		}
	}
	if len(res.SyntaxErrors) != 1 || !strings.Contains(res.Message, "testclasses") || !strings.Contains(res.Message, "nothing was saved") {
		t.Fatalf("result = %q %+v", res.Message, res.SyntaxErrors)
	}
}

func TestWriteClassWithTestsWritesBothUnderOneLockAndActivatesOnce(t *testing.T) {
	c, snapshot := includeServer{}.start(t)
	res := writeProbeWithTests(t, c)
	if !res.Success {
		t.Fatalf("want success, got %q", res.Message)
	}
	want := []string{"/sap/bc/adt/oo/classes/ZCL_PROBE/includes/testclasses", "/sap/bc/adt/oo/classes/ZCL_PROBE/source/main"}
	if puts := putPaths(snapshot()); strings.Join(puts, ",") != strings.Join(want, ",") {
		t.Fatalf("PUTs = %v, want %v", puts, want)
	}
	var locks, activations, checks int
	for _, call := range snapshot() {
		switch {
		case call.action == "LOCK":
			locks++
		case strings.HasSuffix(call.path, "/activation"):
			activations++
			if !strings.Contains(call.body, `adtcore:uri="/sap/bc/adt/oo/classes/ZCL_PROBE"`) {
				t.Errorf("activation must name the class: %s", call.body)
			}
		case strings.Contains(call.path, "/checkruns"):
			checks++
		}
	}
	if locks != 1 || activations != 1 || checks != 1 {
		t.Fatalf("locks=%d activations=%d checks=%d, want 1 each", locks, activations, checks)
	}
}

func TestWriteClassWithTestsReportsFailedActivation(t *testing.T) {
	c, _ := includeServer{activationBody: activationErrorXML}.start(t)
	res := writeProbeWithTests(t, c)
	if res.Success {
		t.Fatalf("the class stayed inactive, yet success was reported: %q", res.Message)
	}
	if !strings.Contains(res.Message, "activation failed") || res.Activation == nil || len(res.Activation.Messages) == 0 {
		t.Fatalf("message=%q activation=%+v", res.Message, res.Activation)
	}
}

func TestWriteClassWithTestsCreatesMissingTestInclude(t *testing.T) {
	c, snapshot := includeServer{missingTestInclude: true, missingStatus: http.StatusNotFound}.start(t)
	res := writeProbeWithTests(t, c)
	if !res.Success || !strings.Contains(res.Message, "created") {
		t.Fatalf("result = %q", res.Message)
	}
	var created bool
	for _, call := range snapshot() {
		if call.method == http.MethodPost && strings.HasSuffix(call.path, "/includes") {
			created = true
		}
	}
	if !created {
		t.Fatal("the missing test include was not created")
	}
}

func TestWriteClassWithTestsSaysWhenNoTestsRan(t *testing.T) {
	c, _ := includeServer{}.start(t) // unit run answers with no classes
	res := writeProbeWithTests(t, c)
	if !res.Success || !strings.Contains(res.Message, "no test classes") {
		t.Fatalf("result = %q", res.Message)
	}
}

// In block mode WriteSource judges the class once, before the lock. The test
// include and main writes that follow must both ride on that judgement: one
// confirmation token authorises the whole change.
func TestWriteClassWithTestsOneConfirmAuthorisesBothWrites(t *testing.T) {
	routes := []routedResponse{
		{method: http.MethodGet, pathSubstring: "/source/main", status: http.StatusOK, body: "CLASS zcl_demo DEFINITION. ENDCLASS."},
		{method: http.MethodPost, pathSubstring: "usageReferences", status: http.StatusOK, body: highImpactUsageXML(30)},
		{method: http.MethodPost, pathSubstring: "datapreview/freestyle", status: http.StatusOK, body: impactEmptyE071XML},
		{method: http.MethodPost, pathSubstring: "/checkruns", status: http.StatusOK, body: impactCleanSyntaxXML},
		{method: http.MethodPost, pathSubstring: "/abapunit/testruns", status: http.StatusOK, body: `<aunit:runResult xmlns:aunit="http://www.sap.com/adt/aunit"/>`},
		{method: http.MethodPost, pathSubstring: "/activation", status: http.StatusOK, body: ""},
		{method: http.MethodPost, pathSubstring: "/oo/classes/ZCL_DEMO", status: http.StatusOK, body: syntheticLocalLockXML},
		{method: http.MethodPut, pathSubstring: "/oo/classes/ZCL_DEMO", status: http.StatusOK, body: ""},
	}
	mock := &methodPathMock{routes: routes}
	client := newImpactWorkflowClient(mock)
	client.Safety().ImpactGate = ImpactGateBlock
	client.Safety().ImpactThreshold = ImpactThresholdHigh
	opts := &WriteSourceOptions{Mode: WriteModeUpdate, TestSource: "CLASS ltcl DEFINITION FOR TESTING. ENDCLASS."}

	_, err := client.WriteSource(context.Background(), "CLAS", "ZCL_DEMO", "CLASS zcl_demo DEFINITION. ENDCLASS.", opts)
	var blocked *ImpactBlockedError
	if !errors.As(err, &blocked) {
		t.Fatalf("first call: want an impact block, got %v", err)
	}
	if callIndex(mock.calls, isPutCall) >= 0 {
		t.Fatal("a blocked call reached a PUT")
	}

	mock.calls = nil
	res, err := client.WriteSource(WithImpactConfirm(context.Background(), blocked.Token), "CLAS", "ZCL_DEMO", "CLASS zcl_demo DEFINITION. ENDCLASS.", opts)
	if err != nil {
		t.Fatalf("confirmed call: %v (one token must authorise both writes)", err)
	}
	if !res.Success {
		t.Fatalf("confirmed call: %q", res.Message)
	}
	puts := 0
	for _, call := range mock.calls {
		if isPutCall(call) {
			puts++
		}
	}
	if puts != 2 {
		t.Fatalf("PUTs = %d, want 2 (test include and main)", puts)
	}
}

const spliceSource = "CLASS zcl_probe DEFINITION PUBLIC.\n  PUBLIC SECTION.\n    METHODS a.\nENDCLASS.\nCLASS zcl_probe IMPLEMENTATION.\n  METHOD a.\n  ENDMETHOD.\nENDCLASS."

func structureWithMethodA(start, end int) string {
	return fmt.Sprintf(`<?xml version="1.0" encoding="UTF-8"?>
<abapsource:objectStructureElement xmlns:abapsource="http://www.sap.com/adt/abapsource" xmlns:atom="http://www.w3.org/2005/Atom" name="ZCL_PROBE" type="CLAS/OC">
  <abapsource:objectStructureElement name="A" type="CLAS/OM">
    <atom:link rel="http://www.sap.com/adt/relations/source/implementationBlock" href="/sap/bc/adt/oo/classes/zcl_probe/source/main#start=%d,2;end=%d,11"/>
  </abapsource:objectStructureElement>
</abapsource:objectStructureElement>`, start, end)
}

func spliceServer(t *testing.T, start, end int) (*Client, func() []includeWireCall) {
	return includeServer{initial: map[string]string{
		"/sap/bc/adt/oo/classes/ZCL_PROBE/source/main":     spliceSource,
		"/sap/bc/adt/oo/classes/ZCL_PROBE/objectstructure": structureWithMethodA(start, end),
	}}.start(t)
}

func TestSpliceClassMethodReplacesTheBlock(t *testing.T) {
	c, _ := spliceServer(t, 6, 7)
	got, err := c.spliceClassMethod(context.Background(), "ZCL_PROBE", "a", "  METHOD a.\n    DATA(x) = 1.\n  ENDMETHOD.")
	if err != nil {
		t.Fatalf("spliceClassMethod: %v", err)
	}
	if !strings.Contains(got, "DATA(x) = 1.") || strings.Count(got, "METHOD a.") != 1 {
		t.Fatalf("got:\n%s", got)
	}
}

// Stale structure lines (G6) would splice into the wrong place; refuse instead.
func TestSpliceClassMethodRefusesStaleLines(t *testing.T) {
	c, _ := spliceServer(t, 5, 7) // line 5 is "CLASS zcl_probe IMPLEMENTATION."
	_, err := c.spliceClassMethod(context.Background(), "ZCL_PROBE", "a", "  METHOD a.\n  ENDMETHOD.")
	if err == nil || !strings.Contains(err.Error(), "does not start with METHOD A") {
		t.Fatalf("err = %v", err)
	}
}

// The method-only path refuses the same way and writes nothing.
func TestWriteSourceMethodRefusesStaleLines(t *testing.T) {
	c, snapshot := spliceServer(t, 5, 7)
	res, err := c.WriteSource(context.Background(), "CLAS", "ZCL_PROBE", "  METHOD a.\n  ENDMETHOD.",
		&WriteSourceOptions{Mode: WriteModeUpdate, Method: "a"})
	if err != nil {
		t.Fatalf("WriteSource: %v", err)
	}
	if res.Success || !strings.HasPrefix(res.Message, "Line range of method A does not start with METHOD A") {
		t.Fatalf("result = %q", res.Message)
	}
	if puts := putPaths(snapshot()); len(puts) != 0 {
		t.Fatalf("PUTs = %v, want none", puts)
	}
}

func TestWriteSourceMethodWithTestsGoesThroughTheCombinedCheck(t *testing.T) {
	c, snapshot := spliceServer(t, 6, 7)
	res, err := c.WriteSource(context.Background(), "CLAS", "ZCL_PROBE", "  METHOD a.\n    DATA(x) = 1.\n  ENDMETHOD.",
		&WriteSourceOptions{Mode: WriteModeUpdate, Method: "a", TestSource: probeTests})
	if err != nil {
		t.Fatalf("WriteSource: %v", err)
	}
	if !res.Success || res.Method != "A" {
		t.Fatalf("result = %+v", res)
	}
	want := []string{"/sap/bc/adt/oo/classes/ZCL_PROBE/includes/testclasses", "/sap/bc/adt/oo/classes/ZCL_PROBE/source/main"}
	if puts := putPaths(snapshot()); strings.Join(puts, ",") != strings.Join(want, ",") {
		t.Fatalf("PUTs = %v, want %v (tests were dropped before)", puts, want)
	}
	var mainPut string
	for _, call := range snapshot() {
		if call.method == http.MethodPut && strings.HasSuffix(call.path, "/source/main") {
			mainPut = call.body
		}
	}
	if !strings.Contains(mainPut, "DATA(x) = 1.") || !strings.Contains(mainPut, "CLASS zcl_probe DEFINITION PUBLIC.") {
		t.Fatalf("the main PUT must carry the whole class with the spliced method:\n%s", mainPut)
	}
}
