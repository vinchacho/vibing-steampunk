package embedded

import (
	"strings"
	"testing"
)

// The bridge used to drop an argument it could not pass and call the function
// without it. Everything is checked first now, and nothing is skipped quietly.
func TestRFCServiceChecksArgumentsBeforeTheCall(t *testing.T) {
	stmts := abapStatements(ZclVspRfcService)
	call := reportMethod(t, stmts, "handle_call")
	at := stmtIndex(call, 0, "call function lv_function")
	if at < 0 {
		t.Fatal("handle_call no longer calls the function; update this test")
	}
	step := 0
	for _, needle := range []string{"has no input parameter", "iv_kind = abap_func_exporting", "iv_kind = abap_func_changing", "iv_kind = abap_func_tables", "(the function was not called)", "return"} {
		if step = stmtIndex(call, step, needle); step < 0 || step > at {
			t.Fatalf("%q does not come, in order, before the call", needle)
		}
	}
	for _, name := range []string{"bind_inputs", "fill_value", "fill_elementary"} {
		for i, s := range reportMethod(t, stmts, name) {
			s = strings.ToLower(s)
			if strings.Contains(s, "/ui2/cl_json") {
				t.Errorf("%s uses /ui2/cl_json, which skips what it cannot convert", name)
			}
			if strings.HasPrefix(strings.TrimSpace(s), "catch") && stmtIndex(reportMethod(t, stmts, name), i, "rv_error =") != i+1 {
				t.Errorf("%s catches an exception without reporting it", name)
			}
		}
	}
}

// Bound with an initial value, a parameter nobody gave overrides the default.
func TestRFCServiceLeavesOutOptionalParameters(t *testing.T) {
	stmts := abapStatements(ZclVspRfcService)
	bind := reportMethod(t, stmts, "bind_inputs")
	optional := stmtIndex(bind, 0, "if ls_param-optional = abap_true")
	skip := stmtIndex(bind, 0, "continue")
	insert := stmtIndex(bind, 0, "insert value #(", "into table ct_ptab")
	if optional < 0 || skip != optional+1 || insert < skip {
		t.Fatalf("optional at %d, CONTINUE at %d, bound at %d", optional, skip, insert)
	}
	if stmtIndex(reportMethod(t, stmts, "get_func_interface"), 0, "ls_i-default is not initial") < 0 {
		t.Error("a parameter with a default no longer counts as optional")
	}
}
