# Class write integrity: WriteSource with tests, ActivateMultiple errors, multi-edit EditSource

**Date:** 2026-12-02
**Status:** Design approved section by section; implementation not started
**Subject:** Make class writes report what SAP actually did, and let one call carry a change that needs several edits
**Related Documents:** [docs/vsp-tool-gaps.md](../vsp-tool-gaps.md) (gaps G19, G22, G42; the `method=` + `test_source` and EditSource add-a-method entries), the v2.62.1 sync (fork PR #44), [impact-gated writes design](2026-08-15-impact-gated-writes-design.md)

---

## Context

`docs/vsp-tool-gaps.md` records about 55 problems met while operating SAP through an older vsp build. After the v2.62.1 sync, a read-only check of current `main` found about half of them fixed upstream. The open half falls into five families:

| Family | Problem | Status |
|---|---|---|
| A | Namespaced names encoded zero or two times (CLI, `GetClass`, `CreateTable`, lock URLs) | Open |
| **B** | **Class writes report success while SAP left the class inactive** | **This design** |
| C | Diagnostics that look like empty successes (coverage, ATC parameters, unit-test alerts) | Open |
| D | CLI gaps (`--include` on write/edit, positional SQL, `source read TABL`) | Open |
| E | `GrepPackages` runs without progress or budget | Open |

Family B comes first because it corrupts the caller's picture of the system. A test run after a "successful" write can silently exercise the previous test include. Four problems remain:

1. **`WriteSource` (CLAS, update) with `test_source`** writes and activates the main source, writes the test include without a syntax check, activates it separately, discards that activation result, and reports success (G19, G42). A change in which the new tests use new main components fails without messages, and the broken test include stays saved and inactive (G22).
2. **`WriteSource` with `method=` and `test_source`** returns from the method branch before reaching the test code, so the tests are dropped without notice.
3. **`ActivateMultiple`** returns a failed activation as a normal tool result. The JSON says `success: false`, but `isError` is false, so an agent that reads only the error flag moves on.
4. **`EditSource`** takes one `old_string`/`new_string` pair and syntax-checks the result. Adding a method needs a definition edit and an implementation edit; each fails the check alone, so the change cannot be made in one call.

The create path (`CreateClassWithTests`, `pkg/adt/workflows.go`) already activates the class once and honours the result. It stays as it is.

## §1 WriteSource: update a class together with its tests

A new function, `writeClassWithTests`, replaces the test-source block of the CLAS update branch (`pkg/adt/workflows_source.go:1077-1153`). It runs these steps:

1. **Gate.** Call `gateAndMark` once on the class URL, before any lock, as the current code does.
2. **Check both sources together.** Generalise `postCheckRun` (`pkg/adt/devtools.go:42`) to take a list of artifacts. Its request body already wraps content in `<chkrun:artifacts>`. Send one check run for the class with two artifacts: the main source and the `testclasses` include. If any message has type E, A or X, return `success: false` with every message, each tagged with its include. **Nothing is written.**
3. **Lock** the class once, resolving the transport with `planTransport` and `resolveWriteTransportFor`, as today.
4. **Write the test include:** update it; when it does not exist, create it and update again.
5. **Write the main source** under the same lock.
6. **Unlock**, keeping the existing retry and stranded-lock advice.
7. **Activate the class once.** `ActivationResultError` decides `Success`. The activation parser already fails the result when any object stays inactive.
8. **Run the unit tests.** When a test include was written but the run reports no test classes, the result says so instead of returning an empty list beside `success: true`.

After this change, `success: true` means both parts are active. A failed check returns the compiler's messages and changes nothing in SAP. A coordinated change passes, because the check sees both new sources at once.

**Unproven assumption.** Eclipse sends several artifacts in one check run, but no one has yet confirmed it against the target release. One sandbox run settles it before merge. If SAP rejects two artifacts, fall back to this order: write the test include, then the main (whose check covers the saved include), then one class activation, keeping the honest result. That fallback can leave an inactive test include behind on a failed main check, and the result must say so.

## §2 `method=` with `test_source`, and failed batch activations

**Method plus tests.** Extract the splice step of `writeClassMethodUpdate` (`pkg/adt/workflows_source.go:1356`) into `spliceClassMethod(ctx, class, method, methodSource)`, which returns the new main source. With `test_source`, pass the spliced main and the tests to `writeClassWithTests`. Without `test_source`, the method path stays unchanged.

**Splice guard.** The splice finds the method by line numbers from the object structure, the weak point behind gap G6. Before replacing, the splice checks that the start line begins with `METHOD <name>` and the end line with `ENDMETHOD`. On a mismatch it refuses with an error instead of corrupting the class. Locating methods by parsing the source, the full G6 fix, belongs to family C.

**ActivateMultiple and ActivatePackage.** Apply `ActivationResultError` in the `ActivateMultiple` handler (`internal/mcp/handlers_devtools.go:198`) and in `activatePackage` (`:212`), as `handleActivate` already does (`:145`). A failed activation then returns an MCP error that carries the full result JSON, so the messages and the inactive objects stay visible. The universal `ACTIVATE_MULTI` route uses the same handler.

## §3 EditSource: several edits, one check

Add an optional `edits` parameter as an alternative to the single pair:

```json
"edits": [
  {"old_string": "...", "new_string": "...", "replace_all": false},
  {"old_string": "...", "new_string": "..."}
]
```

- Edits apply in order to one in-memory copy of the source. Each `old_string` must match the source as the previous edits left it, uniquely unless `replace_all` is set.
- The call is all-or-nothing. If any edit misses or matches more than once, nothing is sent, and the error names the edit's index and match count.
- After all edits: one syntax check under the existing `ignore_warnings` rules, one lock-write-unlock, one activation. The result lists each edit's match count.
- `method=` confines every edit to that method, as it confines the single pair today. `expected_source_hash` is checked once, against the source read before the first edit.
- Validation: at most 50 edits; every `old_string` non-empty; an edit whose `new_string` equals its `old_string` is refused; giving both `edits` and the single pair is refused.

The single pair becomes a one-element list, so both forms share one code path in `pkg/adt/workflows_edit.go` (the search-and-replace around `:312`–`:364`). The parameter goes into `internal/mcp/tools_edit.go`; the universal `EDITSOURCE` route already forwards all parameters. The CLI `vsp source edit` is unchanged for now.

## §4 Delivery, safety and upstream sync

**Two fork PRs**, each on its own branch off `main`:

1. `fix/class-write-integrity`: §1 and §2.
2. `feat/editsource-multi-edit`: §3. It is independent and smaller, so it may land first.

**Safety gates.** The new flow calls `gateAndMark` once before the lock, which runs read-only mode, the package allowlist, the transport checks and the fork's impact gate (`checkMutation` step 4). The marker names the class URL, and the impact gate maps class-include writes to their parent class, so block mode judges the two writes once. Nothing is written before the gate passes.

**Upstream sync.** These files belong to upstream, so each change risks a conflict on the next sync. To keep conflicts small, the new flow lives in its own file, `pkg/adt/workflows_class_tests.go`; `workflows_source.go` keeps only the call into it; the edits loop replaces one function body. CLAUDE.md's *After an upstream merge* checklist gains a line to re-check both hooks.

## Tests

Mock-transport unit tests:

- A failing two-artifact check sends no PUT and returns every message.
- A test include that stays inactive after activation gives `success: false`.
- A written test include with no test classes in the run is reported.
- `method=` with `test_source` goes through the combined check.
- The splice guard refuses when the start or end line does not match.
- `ActivateMultiple` and `ActivatePackage` return `isError` on a failed activation.
- In block mode, one confirm token authorises both class writes.
- `edits[]`: adding a method (definition plus implementation) passes one check; a miss or an ambiguous match sends nothing and names the edit; a later edit can match text an earlier edit inserted; edits stay inside `method=`; giving both forms is refused.

One integration test (`-tags integration`) sends a two-artifact check run. The tool golden is regenerated for the new `edits` parameter.

## Sandbox verification

Following CLAUDE.md's *Working against a live SAP system*: pin the target with `--expect`, work in a `$ZVSP_*` scratch package, and end by proving nothing is left (search by prefix, read each object back for a 404, confirm no ENQUEUE locks).

- SAP accepts a check run with two artifacts. Otherwise switch to the fallback order in §1.
- A coordinated change, with new tests that call a new main method, succeeds in one `WriteSource` call.
- A broken test include is refused with nothing written: `GetInactiveObjects` is empty and `REPOSRC.R3STATE` is unchanged.
- `edits[]` adds a method in one `EditSource` call.

## Out of scope

Families A, C, D and E, the backlog's opportunities (O3 local-file diff and O7 local-file check are the cheapest next), and a CLI form of multi-edit.
