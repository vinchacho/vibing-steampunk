package dsl

import (
	"context"
	"net/http"
	"net/http/httptest"
	"strings"
	"testing"

	"github.com/vinchacho/vibing-steampunk/pkg/adt"
)

// The tests_failed gate must trip on every way a run can fail, not only on a
// failed method: a program that did not compile, a CLASS_SETUP that raised,
// and a run that never happened all leave the failed-method count at zero.
func TestFailIfTripsWhenNoMethodFailedButTheRunDid(t *testing.T) {
	const green = `<testMethods><testMethod name="M1"/></testMethods>`
	alert := func(kind, severity string) string {
		return `<alerts><alert kind="` + kind + `" severity="` + severity + `"><title>Demo alert</title></alert></alerts>`
	}
	run := func(program, class string) string {
		return `<runResult><program name="ZCL_DEMO">` + program + `<testClasses><testClass name="LTC_A">` + class + green + `</testClass></testClasses></program></runResult>`
	}
	for name, tc := range map[string]struct {
		body string
		want string // "" = the gate stays open
	}{
		"program failure":    {run(alert("exception", "critical"), ""), "Demo alert"},
		"class failure":      {run("", alert("exception", "critical")), "Demo alert"},
		"run never happened": {`<html><body>Demo logon page</body></html>`, "Demo logon page"},
		"class refused": {`<runResult><program name="ZCL_DEMO"><testClasses><testClass name="LTC_A">` + green + `</testClass><testClass name="LTC_DB">` +
			alert("warning", "tolerable") + `</testClass></testClasses></program></runResult>`, "LTC_DB"},
		"no test class": {`<runResult/>`, ""}, // most objects of a package have none
		"warnings only": {run(alert("warning", "tolerable"), alert("warning", "tolerable")), ""},
	} {
		t.Run(name, func(t *testing.T) {
			srv := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
				w.Header().Set("X-CSRF-Token", "test-token")
				_, _ = w.Write([]byte(tc.body))
			}))
			defer srv.Close()
			summary, err := RunTestsForClass(context.Background(), adt.NewClient(srv.URL, "TESTUSER", "x"), "ZCL_DEMO")
			if err != nil {
				t.Fatal(err)
			}
			engine := NewWorkflowEngine(nil)
			engine.RegisterHandler("mock_test", func(*ExecutionContext, map[string]interface{}) (interface{}, error) { return summary, nil })
			result, err := engine.Execute(context.Background(), &Workflow{Name: "gate", Steps: []WorkflowStep{
				{Action: "mock_test", SaveAs: "r"},
				{Action: "fail_if", Parameters: map[string]interface{}{"condition": "tests_failed:r"}},
			}})
			if err != nil {
				t.Fatal(err)
			}
			if got := result.StepResults[1].Error; (tc.want == "") != result.Success || !strings.Contains(got, tc.want) {
				t.Fatalf("success=%v error=%q, want %q", result.Success, got, tc.want)
			}
		})
	}
}
