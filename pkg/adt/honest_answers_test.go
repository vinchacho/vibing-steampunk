package adt

import (
	"encoding/json"
	"strings"
	"testing"
)

// A 200 can carry something other than the document that was asked for: a
// logon or error page, a proxy's answer, an exception document. The parsers
// match elements by name, find none, and used to report that silence as a
// clean result.
var foreignAnswers = map[string]string{
	"html page": htmlErrorPage,
	"exception": `<?xml version="1.0"?><exc:exception xmlns:exc="http://www.sap.com/abapxml/types/communicationframework">` +
		`<type id="ExceptionResourceNoAccess"/><message lang="EN">Demo refusal</message></exc:exception>`,
	"feed": `<feed><entry><title>demo</title></entry></feed>`,
}

func TestForeignAnswerIsNotACleanResult(t *testing.T) {
	parsers := map[string]func([]byte) error{
		"syntax check":    func(b []byte) error { _, err := parseSyntaxCheckResults(b); return err },
		"unit tests":      func(b []byte) error { _, err := parseUnitTestResult(b); return err },
		"coverage":        func(b []byte) error { _, err := parseCoverageResult(b); return err },
		"inactive":        func(b []byte) error { _, err := parseInactiveObjects(b); return err },
		"atc customizing": func(b []byte) error { _, err := parseATCCustomizing(b); return err },
		"atc run":         func(b []byte) error { _, err := parseATCRunResult(b); return err },
		"atc worklist":    func(b []byte) error { _, err := parseATCWorklist(b); return err },
	}
	for name, parse := range parsers {
		for kind, body := range foreignAnswers {
			err := parse([]byte(body))
			if err == nil {
				t.Errorf("%s: %s read as a clean result", name, kind)
				continue
			}
			root := map[string]string{"html page": "<html>", "exception": "<exception>", "feed": "<feed>"}[kind]
			if !strings.Contains(err.Error(), root) {
				t.Errorf("%s: the error does not name %s: %v", name, root, err)
			}
		}
	}
}

func TestForeignAnswerErrorCarriesItsText(t *testing.T) {
	_, err := parseUnitTestResult([]byte(foreignAnswers["exception"]))
	if err == nil || !strings.Contains(err.Error(), "Demo refusal") {
		t.Fatalf("SAP's own message is lost: %v", err)
	}
	long := `<html><head><style>p{color:red}</style></head><body>` + strings.Repeat("filler ", 5000) + `</body></html>`
	_, err = parseUnitTestResult([]byte(long))
	if err == nil || len(err.Error()) > 600 || strings.Contains(err.Error(), "color:red") {
		t.Fatalf("want a short error without the stylesheet, got %d bytes", len(err.Error()))
	}
}

// Activation keeps its contract (a result, never a Go error), so an answer it
// does not know is a failed result that says the outcome is unknown.
func TestActivationForeignAnswerIsUnknownNotSuccess(t *testing.T) {
	for kind, body := range foreignAnswers {
		res, err := parseActivationResult([]byte(body))
		if err != nil {
			t.Fatalf("%s: %v", kind, err)
		}
		if res.Success {
			t.Errorf("%s: reported as activated", kind)
		}
		if len(res.Messages) != 1 || !strings.Contains(res.Messages[0].ShortText, "activation result unknown") ||
			!strings.Contains(res.Messages[0].ShortText, "inactive objects") {
			t.Errorf("%s: messages = %+v", kind, res.Messages)
		}
		if ActivationResultError(res) == nil {
			t.Errorf("%s: no error for the caller", kind)
		}
	}
}

func TestActivationKnownAnswersStillSucceed(t *testing.T) {
	for name, body := range map[string]string{
		"empty":           "",
		"empty checklist": `<chkl:messages xmlns:chkl="http://www.sap.com/abapxml/checklist"/>`,
		"no inactive":     `<ioc:inactiveObjects xmlns:ioc="http://www.sap.com/abapxml/inactiveCtsObjects"/>`,
		"wrapped":         `<activation><messages/></activation>`,
	} {
		res, err := parseActivationResult([]byte(body))
		if err != nil || !res.Success {
			t.Errorf("%s: err=%v result=%+v", name, err, res)
		}
	}
}

func TestCleanSyntaxCheckIsAnEmptyListNotNull(t *testing.T) {
	res, err := parseSyntaxCheckResults([]byte(`<chkrun:checkRunReports xmlns:chkrun="http://www.sap.com/adt/checkrun"/>`))
	if err != nil {
		t.Fatal(err)
	}
	if out, _ := json.Marshal(res); string(out) != "[]" {
		t.Fatalf("got %s", out)
	}
}

// Dropping a checklist's messages would call broken source clean.
func TestSyntaxCheckAcceptsOnlyAnEmptyChecklist(t *testing.T) {
	const open = `<chkl:messages xmlns:chkl="http://www.sap.com/adt/checklist">`
	if res, err := parseSyntaxCheckResults([]byte(open + `</chkl:messages>`)); err != nil || len(res) != 0 {
		t.Fatalf("empty checklist: %+v, %v", res, err)
	}
	_, err := parseSyntaxCheckResults([]byte(open + `<msg type="E"><shortText><txt>Demo error</txt></shortText></msg></chkl:messages>`))
	if err == nil || !strings.Contains(err.Error(), "Demo error") {
		t.Fatalf("a checklist with an error read as clean: %v", err)
	}
}

func TestCoverageWithoutFiguresIsNotMeasured(t *testing.T) {
	for name, body := range map[string]string{
		"empty":       "",
		"no coverage": `<aunit:runResult xmlns:aunit="http://www.sap.com/adt/aunit"><program/></aunit:runResult>`,
	} {
		res, err := parseCoverageResult([]byte(body))
		if err != nil {
			t.Fatalf("%s: %v", name, err)
		}
		out, _ := json.Marshal(res)
		if res.Measured || res.Note == "" || strings.Contains(string(out), "percent") {
			t.Errorf("%s: an unmeasured run shows figures: %s", name, out)
		}
	}
	res, err := parseCoverageResult([]byte(`<runResult><coverage><statement><node uri="/x" total="10" covered="0"/></statement></coverage></runResult>`))
	if err != nil || !res.Measured || res.Note != "" {
		t.Fatalf("a measured 0%% must stay measured: %+v, %v", res, err)
	}
	if out, _ := json.Marshal(res); !strings.Contains(string(out), `"percent":0`) {
		t.Fatalf("a measured 0%% is hidden: %s", out)
	}
}

const passingClassXML = `<testClasses><testClass name="LTC_A"><testMethods><testMethod name="M1"/></testMethods></testClass></testClasses>`

func programAlertRun(t *testing.T, alert, classes string) *UnitTestResult {
	t.Helper()
	res, err := parseUnitTestResult([]byte(`<aunit:runResult xmlns:aunit="http://www.sap.com/adt/aunit" xmlns:adtcore="http://www.sap.com/adt/core">` +
		`<program adtcore:uri="/sap/bc/adt/oo/classes/zcl_demo" adtcore:type="CLAS/OC" adtcore:name="ZCL_DEMO">` +
		`<alerts>` + alert + `</alerts>` + classes + `</program></aunit:runResult>`))
	if err != nil {
		t.Fatal(err)
	}
	return res
}

func TestProgramFailureFailsTheRun(t *testing.T) {
	res := programAlertRun(t, `<alert kind="exception" severity="critical"><title>Demo syntax error</title></alert>`, passingClassXML)
	for _, onlyFailures := range []bool{false, true} {
		report := NewUnitTestReport(res, onlyFailures)
		if report.OK || report.Counts.ProgramFailures != 1 || report.Counts.Classes != 1 {
			t.Errorf("onlyFailures=%v: %+v", onlyFailures, report)
		}
		if out, _ := json.Marshal(report); !strings.Contains(string(out), "Demo syntax error") {
			t.Errorf("onlyFailures=%v: the alert is dropped: %s", onlyFailures, out)
		}
	}
}

func TestProgramWarningKeepsAGreenRunGreen(t *testing.T) {
	res := programAlertRun(t, `<alert kind="warning" severity="tolerable"><title>Demo warning</title></alert>`, passingClassXML)
	report := NewUnitTestReport(res, false)
	if !report.OK || report.Counts.Warnings != 1 || report.Counts.NotRun != 0 {
		t.Fatalf("%+v", report)
	}
}

func TestProgramAlertExplainsAnEmptyRun(t *testing.T) {
	res := programAlertRun(t, `<alert kind="warning" severity="tolerable"><title>Demo: nothing to run</title></alert>`, "")
	report := NewUnitTestReport(res, false)
	if report.OK || !strings.Contains(report.Note, "Demo: nothing to run") {
		t.Fatalf("the note does not carry SAP's reason: %+v", report)
	}
}
