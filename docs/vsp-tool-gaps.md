# vsp tool gaps (backlog)

**Date:** 2026-12-02 (triaged against `main` after the v2.62.1 sync, fork PR #44)
**Subject:** Defects and missing features met while operating SAP through vsp, grouped by the code change that fixes them
**Related Documents:** [class write integrity design](plans/2026-12-02-class-write-integrity-design.md) (family B)

The entries were recorded between 2026-10 and 2026-12 against an older vsp build. A read-only check of current `main` closed about half of them (see [Closed on current main](#closed-on-current-main)). What remains is grouped into five families; each family is one fix point and one fork PR. Locations are `main` at `caece19`. Nothing here was re-run on a live system; the "verify" notes say where a sandbox run must confirm the triage.

Names are synthetic: `/NS/CL_FOO`, `ZCL_DEMO_*`, `devsys`, `TR-EXAMPLE`.

## A. Name normalisation

Namespaced names (`/NS/…`) are encoded zero times on some paths and twice on others, so each command needs a different spelling and the wrong one gives a 404. **Fix:** one helper that decodes once and encodes once, used by every CLI and ADT URL builder.

| Gap | Symptom | Location on `main` |
|---|---|---|
| G3, G9, G13, G31 | CLI `source edit`, `atc`, `test`, `health` build `//ns/cl_foo` (404, `uriMappingError`) or need the pre-encoded name, while `source read` needs the plain one | `cmd/vsp/devops.go:9` `buildObjectURL` (lowercases, no `PathEscape`); callers `devops_source.go:173`, `devops_atc.go:42`, `devops_unittest.go:65`, `devops_health.go:222,289` |
| G55 | `vsp test --package /NS/PKG` prints "No test classes found"; the encoded form works | `cmd/vsp/devops_unittest.go:56` |
| G32 | `source read CLAS %2FNS%2FCL_FOO` double-encodes (`%252F`, 404) | `pkg/adt/objects_read.go:73-78` `GetClass` escapes without unescaping first |
| G12, G41 | `CreateTable` on `/NS/ZDEMO_TAB` creates the shell, then the lock 404s at `/ddic/tables//ns/zdemo_tab`; an empty inactive table remains | `pkg/adt/table_create.go:150` (no `PathEscape`) |
| Lock key case | `LockObject` on the upper-case-encoded URL gives a handle that `UpdateClassInclude` rejects (423); the lower-case form works | `pkg/adt/lock.go:84` |
| Include URL form | `EditSource` on `…/includes/testclasses/source/main` misreads the include | `pkg/adt/workflows_edit.go:252` |

**Workaround until fixed:** plain `/NS/…` for `source read|write`, encoded `%2FNS%2F…` for `atc`, `test`, `source edit`; check a 404 URL for `%252F` (twice) or `//ns/` (never).

## B. Class write integrity

Writes that report success while SAP left the class inactive, so a later test run uses the previous test include. **Design:** [2026-12-02-class-write-integrity-design.md](plans/2026-12-02-class-write-integrity-design.md).

**Status (2026-12-03):** every row has a fix in an open fork PR: [#46](https://github.com/vinchacho/vibing-steampunk/pull/46) (`EditSource` `edits[]`) and draft [#47](https://github.com/vinchacho/vibing-steampunk/pull/47) (the rest; draft until a sandbox run proves SAP checks both artifacts of one check run). Move the rows to [Closed on current main](#closed-on-current-main) when they merge.

| Gap | Symptom | Location on `main` | Fix |
|---|---|---|---|
| G19, G42 | `WriteSource` (CLAS, update) with `test_source`: the test include is written unchecked, activated separately, the result discarded; `success: true` while the include stays inactive | `pkg/adt/workflows_source.go:1077-1153` | #47: one check of main + tests, one lock, one activation of the class, `ActivationResultError` decides |
| G22 | A main + test change in which the tests use new main components fails without messages; the test include stays saved inactive | same block (main checked alone, `pkg/adt/workflows.go:243`) | #47: both sources in one check run; errors name their include, nothing is saved |
| `method=` + tests | `WriteSource(method=…, test_source=…)` drops the tests without notice | `pkg/adt/workflows_source.go:1050-1062` | #47: the method is spliced, then the whole class takes the combined path |
| ActivateMultiple | A failed batch activation comes back as a normal result (`isError` false) | `internal/mcp/handlers_devtools.go:198` | #47: MCP error with messages; `ActivatePackage` too |
| EditSource add-a-method | One `old_string`/`new_string` per call, each checked alone; a definition edit and an implementation edit each fail without the other | `pkg/adt/workflows_edit.go` (~`:312-364`) | #46: `edits[]`, applied in order, checked and written once |

**Workaround until merged:** after every class write, `GetInactiveObjects` and compare the test-method list of `RunUnitTests` with the include; to add a method, write the whole class with `WriteSource`.

## C. Honest diagnostics

Results that look like an empty success when the tool did not get an answer. **Fix:** report "no data returned" or the parse error instead of zeros, nulls or blank rows.

| Gap | Symptom | Location on `main` |
|---|---|---|
| G18, G43 | `GetCodeCoverage` returns all-zero totals for a class whose tests pass | `pkg/adt/testing.go` `parseCoverageResult` swallows unmarshal errors; the coverage measurement is probably a separate request (unverified) |
| G21 | `RunATCCheck` drops finding parameters (`p_param_1` reason text); `max_results` does not truncate | `pkg/adt/devtools.go:1123` |
| G17 | `RunUnitTests` returns `classes: []` with no reason when the client runs no tests (program-level alerts not parsed) | `pkg/adt/devtools.go:973-980` |
| G8 | `GetInactiveObjects` lists rows with no name or URI (transport nodes parsed as objects) | `pkg/adt/devtools.go:485-508` |
| SyntaxCheck null | `SyntaxCheck` prints `null` for a selection-screen layout error that only ATC reports | `pkg/adt/devtools.go:113` (nil slice, not `[]`) |
| G6 | `GetSource(method=…)` returns the wrong range after the class was edited (stale structure line numbers) | `pkg/adt/objects_read.go:186`; fix: locate `METHOD <name>.` … `ENDMETHOD.` in the source. The write side is guarded in #47 (a splice on stale lines is refused); the read is still open |

## D. CLI ergonomics

| Gap | Symptom | Location on `main` |
|---|---|---|
| G10, G50 | `source write` / `source edit` have no `--include`, so a test include can be written only through MCP with the whole text | `cmd/vsp/devops_source.go`; the ADT layer already supports `WriteSourceOptions.Include` (`pkg/adt/workflows_source.go:205`) |
| G4 | `source edit` has no `--no-syntax-check` | `cmd/vsp/devops_source.go:187` |
| G7 | `vsp query "SELECT …"` treats the statement as a table name (`Cannot find 'SELECT'`) | `cmd/vsp/cli_extra.go:26,37,394` |
| G27 | An empty result prints "No results after skip" even with `--skip 0` | `cmd/vsp/cli_extra.go:416-419` |
| G35 | A value that holds a tab shifts the rest of the row one column right | `cmd/vsp/cli_extra.go:443-445` (tab-joined output, no escaping); the XML is already read per column |
| G11 | `source read TABL` / `STRU` is unsupported (MCP `GetTable` works) | `pkg/adt/workflows_source.go:44` |
| G14 | `ImportFromFile` invents a description from a source comment; the handler reads `description`, but the schema does not declare it | `pkg/adt/fileparser.go:308`, `internal/mcp/handlers_source.go:438-457` |
| G15 | `WriteSource(mode=update, description=…)` ignores the description (`SetDescription` exists since `a0ebb75`, but WriteSource does not call it) | `internal/mcp/handlers_source.go:339` |
| G16 | `ImportFromFile` of a `.clas.testclasses.abap` file still demands `package_name` | `internal/mcp/handlers_fileio.go:49-50` |
| G39 | `grep --package` reports "No matches" when the package listing itself failed | `cmd/vsp/cli_extra.go:476` |
| Package test timeout | `vsp test --package` on a large package ends with "context deadline exceeded"; proposed: run class by class and aggregate | not traced; verify on `main` |

## E. GrepPackages budget

| Gap | Symptom | Location on `main` |
|---|---|---|
| G33 | `GrepPackages` with `include_subpackages=true` on a large tree runs for 40+ minutes with no progress until the client aborts; `max_results` caps matches, not objects scanned | `pkg/adt/workflows_grep.go:298-347`; fix: progress notifications, a time/object budget with a partial result, early stop at `max_results` |

## Closed on current main

Fixed upstream before or in v2.62.1, confirmed by reading the code. Entries marked *verify* should be confirmed by one sandbox run before they are forgotten.

| Gaps | Problem | Evidence |
|---|---|---|
| G1, G20, G51, EditSource include entries | `EditSource` double-encoded namespaced class includes and the `method=` structure lookup | `pkg/adt/workflows_edit.go`; include writes go to the include URL (`608dfe2`) |
| G2, G54, 406 entries | Deploy/import existence probe sent `Accept: text/plain` to the XML metadata URL | `pkg/adt/workflows_deploy.go` |
| G5, G45, G52, silent-inactive entries | `Activate` / `ActivateMultiple` / `EditSource` reported success for a failed activation | `584ce45`, `6e19ac9`; `ActivationResultError` (`pkg/adt/activation_failure.go`). `ActivateMultiple`'s MCP error flag: family B, #47 |
| G23, G47, G49, G53, stale-handle entries | Lock handles not valid across MCP calls, or broken by a parallel unlock or read | `f217820` (one-call lock/write/unlock), `b196928` (lock window). *Verify* raw `LockObject` → `UpdateClassInclude` on a sandbox |
| G24, G44 | `source read` had no `--include` | `addSourceReadFlags` (`cmd/vsp/cli.go:731`), applied to `source read` at `cmd/vsp/devops_source.go:314` |
| G25 | `GetClassInfo` failed without the object-explorer endpoint | `pkg/adt/object_explorer.go` fallback |
| G26, G34 | SQL statements longer than 255 characters were cut by the data preview | `79c0f56` (`wrapSQL`, `pkg/adt/query_sql.go:471`), `9c40d6b` (hint) |
| G28 | No CLI command for short dumps | `vsp dumps` |
| G29, G46, G56, ExecuteABAP entries | "completion marker was not returned" with no diagnostic; temporary program left inactive | `124dfb3`, `pkg/adt/workflows_execute.go`. *Verify* on the system where trivial snippets failed: the cause is now reported, not yet known |
| G30 | `query --top 0` capped at 100 rows | `8a61d02` |
| G36 | `source read FUNC` could not take the function group | `--parent` from the same `addSourceReadFlags` |
| G40 | `CreateTable` added a second client key when the field list held `MANDT` | `d26518e` |
| Verbose unit-test output | `RunUnitTests` returned one block per test method | `124dfb3` (lean output, `only_failures`) |

**Not vsp defects:** G48 (the auto-mode permission classifier refused `DeployFromFile`); `SetTextElements` failing without ZADT_VSP (the tool needs the bridge). G37, G38 and the collector entry concern skill scripts outside this repo and were dropped.

## Operational notes

- `.vsp.json` profiles hold no passwords, and vsp does not read `.env`. Use `set -a; . ./.env; set +a`; the variables are `VSP_<PROFILE>_PASSWORD`.
- A wrong password gives a 401 that looks like an account lock. Stop after one failure (see CLAUDE.md, *Working against a live SAP system*).
- Without a version parameter, ADT source reads return the owner's inactive version when one exists.
