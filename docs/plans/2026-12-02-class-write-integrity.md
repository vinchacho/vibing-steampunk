# Class Write Integrity Implementation Plan

> **For Claude:** REQUIRED SUB-SKILL: Use superpowers:executing-plans to implement this plan task-by-task.

**Goal:** Make class writes report what SAP actually did (WriteSource with `test_source`, `method=` with `test_source`, ActivateMultiple/ActivatePackage), and let one EditSource call carry several edits checked once.

**Architecture:** Two independent fork PRs. PR A adds an `EditPair` list to `EditSourceWithOptions` (the single pair becomes a one-element list) and an `edits` MCP parameter. PR B adds a new file `pkg/adt/workflows_class_tests.go` with a two-artifact syntax check and `writeClassWithTests` (check both → lock once → write test include → write main → unlock → activate once → run tests); the CLAS update branch of `WriteSource` calls it, and the two activation handlers apply `ActivationResultError`. Upstream files get only small call-outs.

**Tech Stack:** Go 1.27, `httptest` mock ADT servers, mcp-go v1.1.0, golangci-lint v2.13.2.

**Design:** [2026-12-02-class-write-integrity-design.md](2026-12-02-class-write-integrity-design.md)

---

## Ground rules for every task

- Work in a worktree per PR (`superpowers:using-git-worktrees`): `feat/editsource-multi-edit` for Tasks 1–4, `fix/class-write-integrity` for Tasks 5–12, both off `main`.
- TDD: write the test, run it, watch it fail for the stated reason, then implement.
- Run single tests with `go test ./pkg/adt -run '<Name>' -count=1`. The full gate before each PR: `go test -race -shuffle=on ./...`.
- Commit messages end with `Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`.
- Never touch `pkg/adt/package_guard.go` or weaken `checkMutation`.
- `ClassIncludeTestClasses`, `countMatches`, `replaceMatches`, `testIncludeMissing`, `classIncludePutError`, `ActivationResultError`, `includeServer`, `methodPathMock` already exist; read them before using them.

---

# PR A — `feat/editsource-multi-edit`

### Task 1: `EditPair` and `applyEdits`

**Files:**
- Create: `pkg/adt/edit_pairs.go`
- Test: `pkg/adt/edit_pairs_test.go`

**Step 1: Write the failing tests**

```go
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
		"empty":     {},
		"no old":    {{OldString: "", NewString: "x"}},
		"no-op":     {{OldString: "a", NewString: "a"}},
		"too many":  make([]EditPair, MaxEditPairs+1),
	} {
		if err := ValidateEditPairs(edits); err == nil {
			t.Errorf("%s: want an error", name)
		}
	}
	if err := ValidateEditPairs([]EditPair{{OldString: "a", NewString: "b"}}); err != nil {
		t.Errorf("valid edit refused: %v", err)
	}
}
```

**Step 2: Run to verify failure**

Run: `go test ./pkg/adt -run 'TestApplyEdits|TestValidateEditPairs' -count=1`
Expected: FAIL to compile, `undefined: applyEdits`, `undefined: EditPair`.

**Step 3: Implement `pkg/adt/edit_pairs.go`**

```go
package adt

import "fmt"

// EditPair is one old_string → new_string replacement of an EditSource call.
type EditPair struct {
	OldString  string `json:"oldString"`
	NewString  string `json:"newString"`
	ReplaceAll bool   `json:"replaceAll,omitempty"`
}

// MaxEditPairs caps the edits one EditSource call may carry.
const MaxEditPairs = 50

// ValidateEditPairs checks a caller's edits list before anything is read.
func ValidateEditPairs(edits []EditPair) error {
	if len(edits) == 0 {
		return fmt.Errorf("edits is empty")
	}
	if len(edits) > MaxEditPairs {
		return fmt.Errorf("edits has %d entries; at most %d are allowed in one call", len(edits), MaxEditPairs)
	}
	for i, e := range edits {
		if e.OldString == "" {
			return fmt.Errorf("edits[%d].old_string is empty", i)
		}
		if e.OldString == e.NewString {
			return fmt.Errorf("edits[%d]: new_string equals old_string, so the edit changes nothing", i)
		}
	}
	return nil
}

// applyEdits applies edits in order. Each old_string must match the text the
// previous edits left, exactly once unless ReplaceAll is set. method names the
// method the text was cut from ("" for the whole source); it only shapes the
// messages. On a miss it returns the message for the first edit that failed and
// the counts so far; the caller then writes nothing.
//
// A single edit keeps EditSource's historical messages word for word; with
// several, the subject is edits[i].old_string so the caller knows which one.
func applyEdits(source string, edits []EditPair, caseInsensitive bool, method string) (string, []int, string) {
	counts := make([]int, 0, len(edits))
	for i, e := range edits {
		subject := "old_string"
		if len(edits) > 1 {
			subject = fmt.Sprintf("edits[%d].old_string", i)
		}
		n := countMatches(source, e.OldString, caseInsensitive)
		counts = append(counts, n)
		if n == 0 {
			return "", counts, editNotFoundMessage(subject, method, caseInsensitive)
		}
		if !e.ReplaceAll && n > 1 {
			return "", counts, editAmbiguousMessage(subject, method, n)
		}
		source = replaceMatches(source, e.OldString, e.NewString, e.ReplaceAll, caseInsensitive)
	}
	return source, counts, ""
}

func editNotFoundMessage(subject, method string, caseInsensitive bool) string {
	switch {
	case method != "" && caseInsensitive:
		return fmt.Sprintf("%s not found in method %s (case-insensitive). Check for exact match.", subject, method)
	case method != "":
		return fmt.Sprintf("%s not found in method %s. Check for exact match.", subject, method)
	case caseInsensitive:
		return fmt.Sprintf("%s not found in source (case-insensitive). Check for exact match (including whitespace, line breaks).", subject)
	default:
		return fmt.Sprintf("%s not found in source. Check for exact match (including whitespace, line breaks, case).", subject)
	}
}

func editAmbiguousMessage(subject, method string, n int) string {
	if method != "" {
		return fmt.Sprintf("%s matches %d locations in method %s (not unique). Set replaceAll=true or include more context.", subject, n, method)
	}
	return fmt.Sprintf("%s matches %d locations (not unique). Set replaceAll=true to replace all, or include more surrounding context to make match unique.", subject, n)
}

func sumCounts(counts []int) int {
	total := 0
	for _, n := range counts {
		total += n
	}
	return total
}
```

The messages are copied verbatim from the two branches of `EditSourceWithOptions` (`pkg/adt/workflows_edit.go` ~`:312-338`); diff them against the source before committing.

**Step 4: Run to verify pass**

Run: `go test ./pkg/adt -run 'TestApplyEdits|TestValidateEditPairs' -count=1`
Expected: PASS.

**Step 5: Commit**

```bash
git add pkg/adt/edit_pairs.go pkg/adt/edit_pairs_test.go
git commit -m "feat(adt): EditPair list applied in order, with the single-edit messages unchanged"
```

---

### Task 2: `EditSourceWithOptions` takes `Edits`

**Files:**
- Modify: `pkg/adt/workflows_edit.go` (struct fields; the two match blocks ~`:255-340`)
- Test: `pkg/adt/edit_pairs_test.go` (append)

**Step 1: Write the failing tests** (append to `edit_pairs_test.go`; add imports `context`, `encoding/base64`, `io`, `net/http`, `net/http/httptest`, `regexp`, `sync`)

```go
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

func countCalls(calls []editCall, keep func(editCall) bool) int {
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
	if n := countCalls(calls, func(c editCall) bool { return strings.Contains(c.path, "checkruns") }); n != 1 {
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
	if n := countCalls(snapshot(), func(c editCall) bool { return c.method == http.MethodPut }); n != 0 {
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
	if n := countCalls(snapshot(), func(c editCall) bool { return c.action == "LOCK" || c.method == http.MethodPut || strings.Contains(c.path, "checkruns") }); n != 0 {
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
```

Also add a `method=` case: copy `TestEditSourceAddsAMethodWithOneCheck` into a class variant only if an existing method-level EditSource test fixture serves `objectstructure`; if none does, cover `method=` through `applyEdits(…, "FOO")` (Task 1 already pins its messages) and note it in the PR.

**Step 2: Run to verify failure**

Run: `go test ./pkg/adt -run 'TestEditSource(AddsAMethod|OneHalf|EditsMiss|RefusesBoth)' -count=1`
Expected: compile failure, `unknown field Edits`, `res.EditMatchCounts undefined`.

**Step 3: Implement in `pkg/adt/workflows_edit.go`**

a) In `EditSourceResult` after `MatchCount`:

```go
	EditMatchCounts    []int             `json:"editMatchCounts,omitempty"` // per edit, when Edits was used
```

b) In `EditSourceOptions` after `ExpectedSourceHash`:

```go
	// Edits replaces the single oldString/newString pair: applied in order,
	// syntax-checked and written once. Give one form, not both.
	Edits []EditPair
```

c) At the top of `EditSourceWithOptions`, right after the `opts == nil` default and before `withExpectedSourceHash` (so a refused call sends nothing):

```go
	edits := opts.Edits
	if len(edits) > 0 {
		if oldString != "" || newString != "" {
			return nil, fmt.Errorf("EditSource: give either edits or old_string/new_string, not both")
		}
		if err := ValidateEditPairs(edits); err != nil {
			return nil, fmt.Errorf("EditSource: %w", err)
		}
	} else {
		edits = []EditPair{{OldString: oldString, NewString: newString, ReplaceAll: opts.ReplaceAll}}
	}
```

d) In the method branch, replace everything from `// Count matches in method source only` to `newMethodSource := replaceMatches(...)` with:

```go
		newMethodSource, counts, miss := applyEdits(methodSource, edits, opts.CaseInsensitive, opts.Method)
		result.MatchCount = sumCounts(counts)
		if len(opts.Edits) > 0 {
			result.EditMatchCounts = counts
		}
		if miss != "" {
			result.Message = miss
			return result, nil
		}
```

e) Replace the whole `else { // Non-method edit … }` body with:

```go
	} else {
		newText, counts, miss := applyEdits(source, edits, opts.CaseInsensitive, "")
		result.MatchCount = sumCounts(counts)
		if len(opts.Edits) > 0 {
			result.EditMatchCounts = counts
		}
		if miss != "" {
			result.Message = miss
			return result, nil
		}
		source = newText
	}
```

Nothing after the match step changes: one syntax check, one lock, one write, one activation, and `expected_source_hash` is still verified once through the write's context.

**Step 4: Run to verify pass, then the package**

Run: `go test ./pkg/adt -run 'TestEditSource|TestApplyEdits' -count=1` → PASS
Run: `go test ./pkg/adt -count=1` → PASS (the existing single-pair tests prove the messages did not change).

**Step 5: Commit**

```bash
git add pkg/adt/workflows_edit.go pkg/adt/edit_pairs_test.go
git commit -m "feat(adt): EditSource applies a list of edits and checks the result once"
```

---

### Task 3: MCP `edits` parameter

**Files:**
- Modify: `internal/mcp/tools_edit.go:181-191` (schema)
- Modify: `internal/mcp/handlers_fileio.go:223-285` (`editSource`)
- Modify: `internal/mcp/help/edit.txt` (surgical-edit section)
- Test: `internal/mcp/handlers_fileio_editsource_test.go` (append)
- Regenerate: `internal/mcp/testdata/tools_golden/*`, help golden

**Step 1: Write the failing tests** (append; add imports `strings`, `sync/atomic`)

```go
func TestHandleEditSource_EditsRefusals(t *testing.T) {
	var requests atomic.Int32
	sap := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		requests.Add(1)
	}))
	defer sap.Close()
	s := NewServer(&Config{BaseURL: sap.URL, Username: "TESTUSER", Client: "001", Mode: "expert"})

	edit := map[string]any{"old_string": "a", "new_string": "b"}
	for name, tc := range map[string]struct {
		args map[string]any
		want string
	}{
		"both forms": {map[string]any{"object_url": "/sap/bc/adt/programs/programs/ZDEMO", "old_string": "x", "new_string": "y", "edits": []any{edit}}, "not both"},
		"no-op edit": {map[string]any{"object_url": "/sap/bc/adt/programs/programs/ZDEMO", "edits": []any{map[string]any{"old_string": "a", "new_string": "a"}}}, "changes nothing"},
		"not a list": {map[string]any{"object_url": "/sap/bc/adt/programs/programs/ZDEMO", "edits": "a->b"}, "must be an array"},
		"neither":    {map[string]any{"object_url": "/sap/bc/adt/programs/programs/ZDEMO"}, "old_string is required"},
	} {
		t.Run(name, func(t *testing.T) {
			res, err := s.handleEditSource(t.Context(), newRequest(tc.args))
			if err != nil {
				t.Fatalf("handleEditSource: %v", err)
			}
			if !res.IsError || !strings.Contains(toolResultText(t, res), tc.want) {
				t.Fatalf("want an error containing %q, got %q", tc.want, toolResultText(t, res))
			}
		})
	}
	if n := requests.Load(); n != 0 {
		t.Fatalf("refused calls sent %d requests to SAP", n)
	}
}
```

**Step 2: Run to verify failure**

Run: `go test ./internal/mcp -run TestHandleEditSource_EditsRefusals -count=1`
Expected: FAIL — "both forms" and "no-op edit" are not refused (`edits` is ignored), "not a list" likewise.

**Step 3: Implement**

a) `internal/mcp/handlers_fileio.go`, replace the `old_string`/`new_string` reads in `editSource` with:

```go
	args := request.GetArguments()
	edits, err := parseEditPairs(args["edits"])
	if err != nil {
		return newToolResultError(err.Error()), nil
	}
	oldString, _ := args["old_string"].(string)
	newString, hasNew := args["new_string"].(string)
	switch {
	case len(edits) > 0 && (oldString != "" || hasNew):
		return newToolResultError("give either edits or old_string/new_string, not both"), nil
	case len(edits) == 0 && oldString == "":
		return newToolResultError("old_string is required"), nil
	case len(edits) == 0 && !hasNew:
		return newToolResultError("new_string is required"), nil
	}
```

and add `Edits: edits,` to the `adt.EditSourceOptions` literal. Add below the function:

```go
// parseEditPairs reads EditSource's edits argument: [{old_string, new_string,
// replace_all}]. Absent or empty means the single-pair form.
func parseEditPairs(raw any) ([]adt.EditPair, error) {
	if raw == nil {
		return nil, nil
	}
	items, ok := raw.([]any)
	if !ok {
		return nil, fmt.Errorf("edits must be an array of {old_string, new_string, replace_all}")
	}
	if len(items) == 0 {
		return nil, nil
	}
	pairs := make([]adt.EditPair, 0, len(items))
	for i, item := range items {
		m, ok := item.(map[string]any)
		if !ok {
			return nil, fmt.Errorf("edits[%d] must be an object with old_string and new_string", i)
		}
		oldS, _ := m["old_string"].(string)
		newS, ok := m["new_string"].(string)
		if !ok {
			return nil, fmt.Errorf("edits[%d].new_string is required", i)
		}
		all, _ := m["replace_all"].(bool)
		pairs = append(pairs, adt.EditPair{OldString: oldS, NewString: newS, ReplaceAll: all})
	}
	if err := adt.ValidateEditPairs(pairs); err != nil {
		return nil, err
	}
	return pairs, nil
}
```

b) `internal/mcp/tools_edit.go`: drop `mcp.Required()` from `old_string` and `new_string`, append " Required unless edits is given." to both descriptions, and add after `new_string`:

```go
			mcp.WithArray("edits",
				mcp.Description(`Several replacements applied in order and syntax-checked once, e.g. a method's declaration and its implementation: [{"old_string":"...","new_string":"...","replace_all":false}]. Each old_string must match the source as the earlier edits left it. All or nothing: if one does not match, nothing is saved. Use instead of old_string/new_string, not with them; at most 50.`),
				mcp.Items(map[string]any{
					"type": "object",
					"properties": map[string]any{
						"old_string":  map[string]any{"type": "string", "description": "Exact text to find"},
						"new_string":  map[string]any{"type": "string", "description": "Replacement text"},
						"replace_all": map[string]any{"type": "boolean", "description": "Replace every occurrence instead of requiring exactly one"},
					},
					"required": []string{"old_string", "new_string"},
				}),
			),
```

c) `internal/mcp/help/edit.txt`, under "Surgical edit (find and replace in source):", add:

```
  Several edits checked once (e.g. add a method: declaration + implementation):
  SAP(action="edit", target="EDITSOURCE", params={"object_url": "/sap/bc/adt/oo/classes/zcl_test", "edits": [{"old_string": "METHODS a.", "new_string": "METHODS a.\n    METHODS b."}, {"old_string": "ENDCLASS.", "new_string": "  METHOD b.\n  ENDMETHOD.\nENDCLASS.", "replace_all": false}]})
  All or nothing; each old_string must match the source as the earlier edits left it.
```

**Step 4: Regenerate goldens and run**

Run: `go test ./internal/mcp -run 'TestToolRegistryGolden|TestHelpGolden' -update-tools-golden -update-help-golden -count=1`
Then: `go test ./internal/mcp -count=1` → PASS. Inspect `git diff internal/mcp/testdata`: only EditSource's schema and the edit help change. If a test pins `old_string` as required (e.g. a sweep or classification test), update that pin to the new contract and say so in the commit message.

**Step 5: Commit**

```bash
git add internal/mcp
git commit -m "feat(mcp): EditSource edits[] for changes that only compile together"
```

---

### Task 4: PR A gate and pull request

**Step 1:** `go vet ./... && go test -race -shuffle=on ./...` → all PASS.
**Step 2:** `PATH=<golangci dir>:$PATH ./.github/ci/lint.sh gate upstream/main` → 0 new issues (CLAUDE.md "Lint locally on macOS" shows how to build v2.13.2).
**Step 3:** `go test ./internal/mcp -run 'TestDocsParity|TestToolsParity' -count=1` → PASS (no tool added, counts unchanged).
**Step 4:** Push and open the PR on the fork only (`--repo vinchacho/vibing-steampunk --base main`), body ending with `🤖 Generated with [Claude Code](https://claude.com/claude-code)`. Ask the user before pushing.

---

# PR B — `fix/class-write-integrity`

### Task 5: Two-artifact syntax check

**Files:**
- Modify: `pkg/adt/devtools.go:42-75` (`postCheckRun` becomes a wrapper)
- Create: `pkg/adt/workflows_class_tests.go`
- Test: `pkg/adt/workflows_class_tests_test.go`

**Step 1: Write the failing test**

```go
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
```

**Step 2:** Run `go test ./pkg/adt -run TestSyntaxCheckClassSet -count=1` → FAIL, `c.syntaxCheckClassSet undefined`.

**Step 3: Implement**

In `pkg/adt/devtools.go`, split `postCheckRun` without changing its behaviour:

```go
// checkArtifact is one source sent to a check run: where it lives and the
// text to check in its place. Nothing is saved.
type checkArtifact struct {
	URI     string
	Content string
}

func (c *Client) postCheckRun(ctx context.Context, objectURL string, content string) ([]byte, error) {
	// (keep the existing comment block and the checkObjectURI / artifactURI logic)
	return c.postCheckRunArtifacts(ctx, checkObjectURI, []checkArtifact{{URI: artifactURI, Content: content}})
}

// postCheckRunArtifacts checks several sources of one object in one run, so
// each is checked against the others' new text rather than the saved one.
func (c *Client) postCheckRunArtifacts(ctx context.Context, checkObjectURI string, artifacts []checkArtifact) ([]byte, error) {
	var parts strings.Builder
	for _, a := range artifacts {
		fmt.Fprintf(&parts, `
      <chkrun:artifact chkrun:contentType="text/plain; charset=utf-8" chkrun:uri="%s">
        <chkrun:content>%s</chkrun:content>
      </chkrun:artifact>`, a.URI, base64.StdEncoding.EncodeToString([]byte(a.Content)))
	}
	body := fmt.Sprintf(`<?xml version="1.0" encoding="UTF-8"?>
<chkrun:checkObjectList xmlns:chkrun="http://www.sap.com/adt/checkrun" xmlns:adtcore="http://www.sap.com/adt/core">
  <chkrun:checkObject adtcore:uri="%s" chkrun:version="active">
    <chkrun:artifacts>%s
    </chkrun:artifacts>
  </chkrun:checkObject>
</chkrun:checkObjectList>`, checkObjectURI, parts.String())
	// (move the existing c.transport.Request(...) call and its error handling here unchanged)
}
```

Keep the request exactly as it is today (URL, method, content type, Accept). The single-artifact body must stay byte-identical apart from whitespace inside `<chkrun:artifacts>`; `go test ./pkg/adt -run 'Syntax|Check' -count=1` must still pass.

Create `pkg/adt/workflows_class_tests.go`:

```go
package adt

import "context"

// This file holds the fork's class + test-include write (design:
// docs/plans/2026-12-02-class-write-integrity-design.md). It lives apart from
// workflows_source.go so an upstream sync conflicts only on the call-outs.

// syntaxCheckClassSet checks a class's main source and test include as one
// set: SAP sees both new texts, so tests that use a new main method pass.
func (c *Client) syntaxCheckClassSet(ctx context.Context, classURL, mainSource, testSource string) ([]SyntaxCheckResult, error) {
	body, err := c.postCheckRunArtifacts(ctx, classURL, []checkArtifact{
		{URI: classURL + "/source/main", Content: mainSource},
		{URI: classURL + "/includes/" + string(ClassIncludeTestClasses), Content: testSource},
	})
	if err != nil {
		return nil, err
	}
	return parseSyntaxCheckResults(body)
}
```

**Step 4:** Run `go test ./pkg/adt -run 'TestSyntaxCheck|TestEditSource|TestWriteSource' -count=1` → PASS.

**Step 5: Commit**

```bash
git add pkg/adt/devtools.go pkg/adt/workflows_class_tests.go pkg/adt/workflows_class_tests_test.go
git commit -m "feat(adt): check a class's main source and test include in one check run"
```

---

### Task 6: `writeClassWithTests`

**Files:**
- Modify: `pkg/adt/workflows_class_tests.go`
- Modify: `pkg/adt/class_include_write_test.go` (fixture: two new `includeServer` fields)
- Test: `pkg/adt/workflows_class_tests_test.go`

**Step 1: Extend the fixture.** In `includeServer` add:

```go
	checkBody string // the check-run response; empty means no messages
	unitBody  string // the ABAP Unit run response; empty means a run with no classes
```

In `start`, replace the `/checkruns` case body and add a test-run case before the PUT/GET cases:

```go
		case strings.Contains(r.URL.Path, "/checkruns"):
			w.Header().Set("Content-Type", "application/xml")
			if cfg.checkBody != "" {
				_, _ = io.WriteString(w, cfg.checkBody)
				return
			}
			_, _ = io.WriteString(w, `<?xml version="1.0" encoding="UTF-8"?><chkrun:checkRunReports xmlns:chkrun="http://www.sap.com/adt/checkrun"/>`)
		case strings.Contains(r.URL.Path, "/abapunit/testruns"):
			w.Header().Set("Content-Type", "application/xml")
			if cfg.unitBody != "" {
				_, _ = io.WriteString(w, cfg.unitBody)
				return
			}
			_, _ = io.WriteString(w, `<?xml version="1.0" encoding="UTF-8"?><aunit:runResult xmlns:aunit="http://www.sap.com/adt/aunit"/>`)
```

Run `go test ./pkg/adt -run TestWriteSourceClassInclude -count=1` → still PASS.

**Step 2: Write the failing tests** (append to `workflows_class_tests_test.go`; add `net/http`)

```go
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
```

**Step 3:** Run `go test ./pkg/adt -run TestWriteClassWithTests -count=1` → FAIL: the current block issues two LOCK-free paths and reports success on a failed check; the check-failure test sees PUTs.

**Step 4: Implement** (append to `workflows_class_tests.go`; imports `errors`, `fmt`, `strings`)

```go
// writeClassWithTests updates a class's main source and its test include as
// one change: one check of both, one lock, both writes, one activation of the
// class, then the tests. Success means both parts are active.
//
// result arrives pre-filled by WriteSource (ObjectType, ObjectName, Mode,
// Impact); it is completed and returned.
func (c *Client) writeClassWithTests(ctx context.Context, name, mainSource, testSource, transport string, result *WriteSourceResult) (*WriteSourceResult, error) {
	name = strings.ToUpper(unescapeObjectName(name))
	objectURL := GetObjectURL(ObjectTypeClass, name, "")
	result.ObjectURL = objectURL

	// The full gate runs above the lock, so nothing inside the lock window
	// repeats the stateless package lookup (#91). WriteSource has already
	// stashed the impact marker for this class, so the include and main
	// writes below are judged once, not once each.
	ctx, err := c.gateAndMark(ctx, MutationContext{Op: OpUpdate, OpName: "WriteSource", ObjectURL: objectURL, Transport: transport})
	if err != nil {
		return nil, err
	}

	checks, err := c.syntaxCheckClassSet(ctx, objectURL, mainSource, testSource)
	if err != nil {
		result.Message = fmt.Sprintf("Syntax check failed: %v", err)
		return result, nil
	}
	result.SyntaxErrors = checks
	if msg := classSetErrors(checks); msg != "" {
		result.Message = msg
		return result, nil
	}

	trPlan := c.planTransport(ctx, transport, objectURL, "")
	lock, err := c.LockObject(ctx, objectURL, "MODIFY", trPlan.lockCorrNr(transport))
	if err != nil {
		result.Message = fmt.Sprintf("Failed to lock class %s: %v", name, err)
		return result, nil
	}
	held := c.holdLock(objectURL, lock.LockHandle)
	defer held.releaseOnReturn(ctx, &result.Message)

	tr, trNote, err := c.resolveWriteTransportFor(trPlan, transport, lock.CorrNr, "WriteSource(testclasses)")
	if err != nil {
		result.Message = fmt.Sprintf("Transportable-edit check failed: %v", err)
		return result, nil
	}
	result.Transport, result.TransportNote = tr, trNote

	created, err := c.putTestIncludeCreatingIfMissing(ctx, name, testSource, lock.LockHandle, tr)
	note := ""
	if created {
		note = " (the testclasses include did not exist and was created)"
	}
	if err != nil {
		result.Message = fmt.Sprintf("Failed to write the test include of %s: %v%s", name, err, note)
		return result, nil
	}
	if err := c.UpdateSource(ctx, objectURL+"/source/main", mainSource, lock.LockHandle, tr); err != nil {
		result.Message = fmt.Sprintf("The test include was written, the main source was not: %v%s. Both stay inactive until the class is written again.", err, note)
		return result, nil
	}
	if err := held.unlock(ctx); err != nil {
		result.Message = fmt.Sprintf("Both sources were written, but unlocking %s failed: %v%s", name, err, note)
		return result, nil
	}

	activation, err := c.Activate(ctx, objectURL, name)
	result.Activation = activation
	if err != nil {
		result.Message = fmt.Sprintf("Both sources were written but the class was not activated: %v%s", err, note)
		return result, nil
	}
	if actErr := ActivationResultError(activation); actErr != nil {
		result.Message = fmt.Sprintf("Both sources were written, but %v%s", actErr, note)
		return result, nil
	}

	result.Success = true
	result.Message = fmt.Sprintf("Class %s and its test include were written and activated%s", name, note)
	flags := DefaultUnitTestFlags()
	tests, err := c.RunUnitTests(ctx, objectURL, &flags)
	switch {
	case err != nil:
		result.Message += fmt.Sprintf("; the tests could not be run: %v", err)
	case tests == nil || len(tests.Classes) == 0:
		result.TestResults = tests
		result.Message += "; the test run found no test classes (check the test include's FOR TESTING classes and the client's ABAP Unit setup)"
	default:
		result.TestResults = tests
	}
	return result, nil
}

// classSetErrors is the refusal for a class set with E, A or X messages, or ""
// when it may be written. Each message is named by the include it is in.
func classSetErrors(checks []SyntaxCheckResult) string {
	var lines []string
	for _, ch := range checks {
		if !strings.ContainsAny(ch.Severity, activationErrorTypes) {
			continue
		}
		part := "main"
		if strings.Contains(strings.ToLower(ch.URI), "/includes/") {
			part = ch.URI[strings.LastIndex(ch.URI, "/")+1:]
		}
		lines = append(lines, fmt.Sprintf("%s line %d: %s", part, ch.Line, ch.Text))
	}
	if len(lines) == 0 {
		return ""
	}
	return fmt.Sprintf("Syntax errors in the class or its test include, nothing was saved: %s", strings.Join(lines, "; "))
}

// putTestIncludeCreatingIfMissing writes the testclasses include and creates
// it first when the PUT says it does not exist. It mirrors the create rule of
// writeClassIncludeUpdate (class_include_write.go) and is kept separate so
// that upstream file stays untouched.
func (c *Client) putTestIncludeCreatingIfMissing(ctx context.Context, name, source, lockHandle, transport string) (bool, error) {
	err := c.UpdateClassInclude(ctx, name, ClassIncludeTestClasses, source, lockHandle, transport)
	var putErr *classIncludePutError
	if err == nil || !errors.As(err, &putErr) || !testIncludeMissing(putErr.err, name) {
		return false, err
	}
	if createErr := c.CreateTestInclude(ctx, name, lockHandle, transport); createErr != nil {
		return false, fmt.Errorf("%w; creating the testclasses include also failed: %v", err, createErr)
	}
	return true, c.UpdateClassInclude(ctx, name, ClassIncludeTestClasses, source, lockHandle, transport)
}
```

Check before wiring: `held.releaseOnReturn` and `held.unlock` are the helpers `writeClassMethodUpdate` uses (`workflows_source.go:1458-1483`); after a successful `held.unlock` the deferred release must not unlock again — read `holdLock` in `lock_window.go` (or wherever it lives) to confirm, and copy `writeClassMethodUpdate`'s pattern exactly if it differs.

Wire it in `pkg/adt/workflows_source.go`, CLAS update branch (`:1050` onwards). Directly after `case "CLAS":` and before the method branch, insert:

```go
		// Main and tests as one change (fork: workflows_class_tests.go).
		if opts.TestSource != "" && opts.Method == "" {
			return c.writeClassWithTests(ctx, name, source, opts.TestSource, opts.Transport, result)
		}
```

then delete the old `if opts.TestSource != "" { … }` block (`:1077-1153`). The remaining code after `WriteClass` just returns `result`.

**Step 5:** Run `go test ./pkg/adt -run 'TestWriteClassWithTests|TestWriteSource' -count=1` → PASS, then `go test ./pkg/adt -count=1` → PASS.

**Step 6: Commit**

```bash
git add pkg/adt
git commit -m "fix(adt): WriteSource with test_source checks both, writes both, activates once and tells the truth"
```

---

### Task 7: Block mode judges the two writes once

**Files:**
- Test: `pkg/adt/workflows_class_tests_test.go`

**Step 1: Write the test** (uses `methodPathMock`, `newImpactWorkflowClient`, `highImpactUsageXML`, `impactEmptyE071XML`, `impactCleanSyntaxXML`, `syntheticLocalLockXML`, `isPutCall`, `callIndex` from `impact_gate_test.go` and its helpers; add `errors`)

```go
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
```

Check `methodPathMock`'s route matching before running: if it takes the first match in order, the route list above is ordered so `/checkruns`, `/abapunit/testruns` and `/activation` match before the class path. If `newImpactWorkflowClient` serves the class probe from a different route, copy `writeSourceBlockMockRoutes` and adapt.

**Step 2:** Run `go test ./pkg/adt -run TestWriteClassWithTestsOneConfirm -count=1`. Expected: PASS straight away if the marker carries through (it is a regression pin). If the confirmed call is blocked a second time, the include write recomputed impact inside the lock window: fix by making sure `writeClassWithTests` receives the `ctx` WriteSource marked (it does when called as in Task 6), and do not add a second `withImpactComputed`.

**Step 3: Commit**

```bash
git add pkg/adt/workflows_class_tests_test.go
git commit -m "test(adt): one impact confirmation covers a class and its test include"
```

---

### Task 8: `method=` with `test_source`, and the splice guard

**Files:**
- Modify: `pkg/adt/workflows_class_tests.go` (add `spliceClassMethod`, `methodBlockMatches`)
- Modify: `pkg/adt/workflows_source.go` (`writeClassMethodUpdate` uses the splice; the CLAS branch routes method + tests)
- Test: `pkg/adt/workflows_class_tests_test.go`

**Step 1: Write the failing tests** (add `regexp` only if used)

```go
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
}
```

**Step 2:** Run `go test ./pkg/adt -run 'TestSplice|TestWriteSourceMethodWithTests' -count=1` → FAIL: `spliceClassMethod` undefined.

**Step 3: Implement** (append to `workflows_class_tests.go`)

```go
// spliceClassMethod returns the class's main source with methodName's
// METHOD … ENDMETHOD block replaced by methodSource. The block's lines come
// from the object structure; they are only trusted when they still point at
// that method's METHOD and ENDMETHOD lines (stale line numbers: gap G6).
func (c *Client) spliceClassMethod(ctx context.Context, className, methodName, methodSource string) (string, error) {
	className = strings.ToUpper(className)
	methodName = strings.ToUpper(methodName)
	methods, err := c.GetClassMethods(ctx, className)
	if err != nil {
		return "", fmt.Errorf("failed to get class methods: %w", err)
	}
	var found *MethodInfo
	for i := range methods {
		if methods[i].Name == methodName {
			found = &methods[i]
			break
		}
	}
	if found == nil {
		return "", fmt.Errorf("method %s not found in class %s", methodName, className)
	}
	if found.ImplementationStart == 0 || found.ImplementationEnd == 0 {
		return "", fmt.Errorf("method %s has no implementation lines (abstract method?)", methodName)
	}
	current, err := c.GetClassSource(ctx, className)
	if err != nil {
		return "", fmt.Errorf("failed to get current class source: %w", err)
	}
	lines := strings.Split(current, "\n")
	start, end := found.ImplementationStart, found.ImplementationEnd
	if end > len(lines) || start > end {
		return "", fmt.Errorf("method line range (%d-%d) exceeds source lines (%d)", start, end, len(lines))
	}
	if err := methodBlockMatches(lines[start-1], lines[end-1], methodName); err != nil {
		return "", err
	}
	out := append([]string{}, lines[:start-1]...)
	out = append(out, strings.Split(methodSource, "\n")...)
	out = append(out, lines[end:]...)
	return strings.Join(out, "\n"), nil
}

// methodBlockMatches checks that first and last are the METHOD <name> and
// ENDMETHOD lines of one block.
func methodBlockMatches(first, last, methodName string) error {
	head := strings.Fields(strings.ToUpper(first))
	if len(head) < 2 || head[0] != "METHOD" || strings.TrimSuffix(head[1], ".") != methodName {
		return fmt.Errorf("line range of method %s does not start with METHOD %s (found %q); the class structure is stale, read the class again and retry", methodName, methodName, strings.TrimSpace(first))
	}
	if !strings.HasPrefix(strings.ToUpper(strings.TrimSpace(last)), "ENDMETHOD") {
		return fmt.Errorf("line range of method %s does not end with ENDMETHOD (found %q); the class structure is stale, read the class again and retry", methodName, strings.TrimSpace(last))
	}
	return nil
}
```

In `pkg/adt/workflows_source.go`:

a) In `writeClassMethodUpdate`, replace the block from `// Get method boundaries` through `newSource := strings.Join(newSourceLines, "\n")` with:

```go
	newSource, err := c.spliceClassMethod(ctx, className, methodName, methodSource)
	if err != nil {
		result.Message = err.Error()
		return result, nil
	}
```

Keep the messages' wording as close as the old ones are pinned by tests: run `grep -rn 'not found in class\|no implementation lines\|exceeds source lines' pkg/adt/*_test.go internal/mcp/*_test.go` first and keep those substrings (they are, apart from the capital first letter — if a test matches "Method %s not found", capitalise the error text in `spliceClassMethod` to match).

b) In the CLAS branch, extend the call-out from Task 6:

```go
		// Main and tests as one change (fork: workflows_class_tests.go).
		if opts.TestSource != "" {
			mainSource := source
			if opts.Method != "" {
				spliced, err := c.spliceClassMethod(ctx, name, opts.Method, source)
				if err != nil {
					result.Message = err.Error()
					return result, nil
				}
				mainSource = spliced
				result.Method = strings.ToUpper(opts.Method)
			}
			return c.writeClassWithTests(ctx, name, mainSource, opts.TestSource, opts.Transport, result)
		}
```

**Step 4:** Run `go test ./pkg/adt -count=1` → PASS.

**Step 5: Commit**

```bash
git add pkg/adt
git commit -m "fix(adt): method= with test_source keeps the tests; refuse a splice on stale method lines"
```

---

### Task 9: ActivateMultiple and ActivatePackage return an MCP error on failure

**Files:**
- Modify: `internal/mcp/handlers_devtools.go:198-205` and `:224-230`
- Test: `internal/mcp/handlers_devtools_activate_test.go` (new)

**Step 1: Write the failing test**

```go
package mcp

import (
	"net/http"
	"net/http/httptest"
	"strings"
	"testing"
)

const failedActivationXML = `<?xml version="1.0" encoding="utf-8"?><chkl:messages xmlns:chkl="http://www.sap.com/abapxml/checklist"><msg objDescr="Class ZCL_PROBE" type="E" line="1"><shortText><txt>LTCL is unknown</txt></shortText></msg><chkl:properties checkExecuted="true" activationExecuted="false" generationExecuted="false"/></chkl:messages>`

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
```

Add `TestActivatePackageFailureIsAnError` the same way if a package fixture is cheap: `ActivatePackage` lists the package first (`nodestructure`/search); read `pkg/adt/devtools.go:602-700` and serve those requests from the same server so one object fails. If that needs more than ~30 lines of fixture, pin the decision function instead:

```go
func TestActivatePackageResultErrorNamesFailures(t *testing.T) {
	err := activatePackageResultError(&adt.ActivatePackageResult{Failed: []adt.ActivationFailed{{Name: "ZCL_PROBE", Type: "CLAS/OC", Reason: "LTCL is unknown"}}})
	if err == nil || !strings.Contains(err.Error(), "ZCL_PROBE") {
		t.Fatalf("err = %v", err)
	}
	if activatePackageResultError(&adt.ActivatePackageResult{}) != nil {
		t.Fatal("no failures must mean no error")
	}
}
```

**Step 2:** Run `go test ./internal/mcp -run 'TestActivate(Multiple|Package)' -count=1` → FAIL (`IsError` false; helper undefined).

**Step 3: Implement** in `handlers_devtools.go`

In `activateMultiple`, after the `err != nil` check:

```go
	if actErr := adt.ActivationResultError(result); actErr != nil {
		// As handleActivate: the messages are the diagnosis, so the error
		// carries the whole result.
		payload, _ := json.MarshalIndent(result, "", "  ")
		return newToolResultError(fmt.Sprintf("%v\n\n%s", actErr, payload)), nil
	}
```

In `activatePackage`, after the `err != nil` check:

```go
	if actErr := activatePackageResultError(result); actErr != nil {
		payload, _ := json.MarshalIndent(result, "", "  ")
		return newToolResultError(fmt.Sprintf("%v\n\n%s", actErr, payload)), nil
	}
```

and add:

```go
// activatePackageResultError says which objects of a package activation stayed
// inactive, or nil when none did.
func activatePackageResultError(result *adt.ActivatePackageResult) error {
	if result == nil || len(result.Failed) == 0 {
		return nil
	}
	names := make([]string, 0, len(result.Failed))
	for _, f := range result.Failed {
		names = append(names, fmt.Sprintf("%s %s: %s", f.Type, f.Name, f.Reason))
	}
	return fmt.Errorf("activation failed for %d object(s): %s", len(result.Failed), strings.Join(names, "; "))
}
```

(`strings` may need importing.)

**Step 4:** Run `go test ./internal/mcp -count=1` → PASS. If a hyperfocused route test (`route_eleven_test.go`, `sweep_test.go`) expected a non-error result for a failing `ACTIVATE_MULTI`, update it: the new contract is deliberate.

**Step 5: Commit**

```bash
git add internal/mcp
git commit -m "fix(mcp): ActivateMultiple and ActivatePackage return an error when objects stay inactive"
```

---

### Task 10: Integration test for the two-artifact check

**Files:**
- Modify: `pkg/adt/integration_test.go` (append; file already has `//go:build integration`)

**Step 1: Write the test**

```go
// The design rests on SAP accepting two artifacts in one check run. This
// proves it on a real system: tests that call a method only the new main has
// must pass the combined check.
func TestIntegration_SyntaxCheckClassSet(t *testing.T) {
	client := getIntegrationClient(t)
	ctx := context.Background()
	name := fmt.Sprintf("ZCL_VSP_00_CHK%05d", time.Now().Unix()%100000)
	objectURL := "/sap/bc/adt/oo/classes/" + strings.ToLower(name)

	res, err := client.WriteSource(ctx, "CLAS", name,
		fmt.Sprintf("CLASS %s DEFINITION PUBLIC CREATE PUBLIC.\n  PUBLIC SECTION.\nENDCLASS.\nCLASS %s IMPLEMENTATION.\nENDCLASS.", strings.ToLower(name), strings.ToLower(name)),
		&WriteSourceOptions{Mode: WriteModeCreate, Package: integrationPackage(), Description: "vsp class-set check fixture"})
	if err != nil || !res.Success {
		t.Fatalf("create fixture: %v %+v", err, res)
	}
	defer func() {
		lock, _ := client.LockObject(ctx, objectURL, "MODIFY")
		if lock != nil {
			client.DeleteObject(ctx, objectURL, lock.LockHandle, "")
		}
	}()

	lower := strings.ToLower(name)
	main := fmt.Sprintf("CLASS %s DEFINITION PUBLIC CREATE PUBLIC.\n  PUBLIC SECTION.\n    METHODS b RETURNING VALUE(r) TYPE i.\nENDCLASS.\nCLASS %s IMPLEMENTATION.\n  METHOD b.\n    r = 1.\n  ENDMETHOD.\nENDCLASS.", lower, lower)
	tests := fmt.Sprintf("CLASS ltcl DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.\n  PRIVATE SECTION.\n    METHODS t FOR TESTING.\nENDCLASS.\nCLASS ltcl IMPLEMENTATION.\n  METHOD t.\n    cl_abap_unit_assert=>assert_equals( act = NEW %s( )->b( ) exp = 1 ).\n  ENDMETHOD.\nENDCLASS.", lower)

	checks, err := client.syntaxCheckClassSet(ctx, objectURL, main, tests)
	if err != nil {
		t.Fatalf("two-artifact check refused: %v — switch to the fallback order in the design (§1)", err)
	}
	if msg := classSetErrors(checks); msg != "" {
		t.Fatalf("coordinated main + tests reported errors: %s", msg)
	}

	// And the negative: tests calling a method no source declares must fail.
	checks, err = client.syntaxCheckClassSet(ctx, objectURL, main, strings.ReplaceAll(tests, "->b( )", "->c( )"))
	if err != nil {
		t.Fatalf("check: %v", err)
	}
	if classSetErrors(checks) == "" {
		t.Fatal("tests calling an undeclared method passed the combined check — SAP did not check the test artifact")
	}
}
```

Before committing, confirm `WriteModeCreate`, `WriteSourceOptions.Package` and `.Description` are the field names (`grep -n 'type WriteSourceOptions' -A20 pkg/adt/workflows_source.go`) and that `DeleteObject`'s signature matches the existing cleanup at `integration_test.go:1277`.

**Step 2:** `go vet -tags=integration ./pkg/adt` → no errors. (Running it needs the sandbox; Task 12.)

**Step 3: Commit**

```bash
git add pkg/adt/integration_test.go
git commit -m "test(integration): SAP accepts and uses a two-artifact class check run"
```

---

### Task 11: Docs and the sync checklist

**Files:**
- Modify: `CLAUDE.md` ("After an upstream merge", step 3)
- Modify: `docs/vsp-tool-gaps.md` (family B rows → "Closed on current main")
- Modify: `internal/mcp/help/edit.txt` (only if Task 3's text needs a note that main + tests are checked together)

**Step 1:** In CLAUDE.md step 3 of *After an upstream merge*, append: "Re-check the fork's class-write hooks: the CLAS update branch of `WriteSource` must still call `writeClassWithTests` (`pkg/adt/workflows_class_tests.go`) for `test_source`, and `EditSourceWithOptions` must still apply `opts.Edits` through `applyEdits`."

**Step 2:** Move the family B rows of `docs/vsp-tool-gaps.md` to the closed table with the PR numbers once known.

**Step 3:** `go test ./internal/mcp -run TestDocsParity -count=1` → PASS. Run the identifier scan from CLAUDE.md on the staged diff.

**Step 4: Commit**

```bash
git add CLAUDE.md docs/vsp-tool-gaps.md
git commit -m "docs: class-write hooks on the sync checklist; family B closed in the gap backlog"
```

---

### Task 12: PR B gate, sandbox, pull request

**Step 1:** `go vet ./... && go vet -tags=integration ./... && go test -race -shuffle=on ./...` → PASS.
**Step 2:** Lint gate against `upstream/main` → 0 new issues. Fork regression tests (CLAUDE.md *After an upstream merge* step 1) → PASS.
**Step 3: Sandbox run — needs the user** (credentials, a sandbox, their go-ahead). From an empty scratch directory, `vsp config show` to confirm the test user, then with `SAP_EXPECT=<SID>.<CLIENT>/<USER>` and `VSP_TEST_PACKAGE='$ZVSP_CWI'`:
   - `go test -tags=integration -run 'TestIntegration_SyntaxCheckClassSet|TestIntegration_EditSource' -v ./pkg/adt/`
   - If `TestIntegration_SyntaxCheckClassSet` fails on the two-artifact request itself, stop: implement the fallback order from the design (§1) before the PR.
   - Prove nothing is left: search `ZCL_VSP_00_CHK*` and `ZMCPE_*` (none), no ENQUEUE locks for the test user.
**Step 4:** Push and open the PR on the fork (`--repo vinchacho/vibing-steampunk --base main`), listing the sandbox evidence; ask the user before pushing.

---

## Notes for the executor

- `WriteClass` (`pkg/adt/workflows.go:219`) is no longer called for CLAS updates with `test_source`; it still serves updates without tests. Do not change it.
- Do not refactor `writeClassIncludeUpdate`; `putTestIncludeCreatingIfMissing` duplicates its eight-line create rule on purpose, so the upstream file stays untouched.
- If a step's expected failure does not happen (a test passes before the implementation), stop and find out why before going on.
