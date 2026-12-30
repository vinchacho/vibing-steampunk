package adt

import (
	"encoding/json"
	"reflect"
	"strings"
	"testing"
)

func TestRFCCallParamsWritesValuesAsABAPReadsThem(t *testing.T) {
	table := []any{map[string]any{"FIELD": 1}}
	got, err := rfcCallParams("Z_DEMO", map[string]any{
		"iv_text": "a", "IV_EMPTY": "", "IV_YES": true, "IV_NO": false, "IV_COUNT": float64(1000000),
		"IV_FRACTION": 0.25, "IV_INT": 7, "IV_LONG": json.Number("12345678901234567890"), "IV_EXP": json.Number("1e6"),
		"IT_ROWS": table, "IV_LEFT_OUT": nil,
	})
	if err != nil {
		t.Fatal(err)
	}
	want := map[string]any{
		"function": "Z_DEMO", "IV_TEXT": "a", "IV_EMPTY": "", "IV_YES": "X", "IV_NO": "", "IV_COUNT": "1000000",
		"IV_FRACTION": "0.25", "IV_INT": "7", "IV_LONG": "12345678901234567890", "IV_EXP": "1000000",
		"IT_ROWS": table,
	}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("got  %v\nwant %v", got, want)
	}
}

// A parameter called FUNCTION must not replace the function that is called.
func TestRFCCallParamsKeepsTheFunction(t *testing.T) {
	got, err := rfcCallParams("Z_DEMO", map[string]any{"function": "Z_OTHER"})
	if err != nil || got["function"] != "Z_DEMO" || got["FUNCTION"] != "Z_OTHER" {
		t.Fatalf("%v %v", got, err)
	}
}

func TestRFCCallParamsRefusesAmbiguousNames(t *testing.T) {
	for want, params := range map[string]map[string]any{
		"given twice": {"IV_A": "1", "iv_a": "2"},
		"no name":     {" ": "1"},
	} {
		if _, err := rfcCallParams("Z_DEMO", params); err == nil || !strings.Contains(err.Error(), want) {
			t.Errorf("%v: %v, want %q", params, err, want)
		}
	}
}
