package adt

import (
	"strings"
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
