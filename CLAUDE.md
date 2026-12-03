# CLAUDE.md

**vsp** — Go-native MCP server and CLI for SAP ABAP Development Tools (ADT).

> **Doc intent:** CLAUDE.md = dev context. README.md = user onboarding. [`docs/dev-notes.md`](docs/dev-notes.md) = background and history by area (upstream). reports/ = research/history. contexts/ = session handoff. agenda/ = upstream's open/decided board (`agenda/AGENDA.md`).

---

## Project Status

| Metric | Value |
|--------|-------|
| **Latest version** | v2.62.1 (upstream sync baseline, merged 2026-12-02; fork unreleased — no tags published on the fork) |
| **Modes** | `hyperfocused` (1 universal tool, **default**) · `focused` (98 tools) · `expert` (148 tools); pinned in `internal/mcp/tools_parity_test.go` and enforced against the docs by `docs_parity_test.go` |
| **Tests** | 2,410 `func Test` functions across 26 packages (incl. 59 integration tests behind the `integration` build tag) — `go test ./...` green as of 2026-12-02 |
| **Platforms** | 6 release targets (`make build-all-all`; `build-all` builds 3) |
| **Reports** | 193 in `reports/` (182 dated `YYYY-MM-DD-NNN-title.md` + 11 reference) |
| **Sync** | 0 commits behind upstream `oisee/vibing-steampunk` (merged `c10a25c` / v2.62.1 on 2026-12-02) |

> Counts are code-derived (see "Reconciling counts" below). If a number here disagrees with the code, the code wins — re-measure, don't copy forward.

## Current Priorities

Roadmap and rationale: [reports/2026-07-11-001-improvement-plan-and-landscape.md](reports/2026-07-11-001-improvement-plan-and-landscape.md). Upstream's own board: `agenda/AGENDA.md`.

### 1. Impact gate: live-SAP canary on the v2.62 structure
The impact gate was re-ported onto upstream's per-domain layout on 2026-12-02 (mock-tested). Two things still need a sandbox run:
- **Lock-window requests.** In block mode, markerless routes (expert `UpdateSource`/`UpdateClassInclude`, DeployZip phase 2) compute the blast radius at the primitive, between LOCK and PUT. Upstream has since shown (#91, #292) that a stateless request in that window can retire the lock's session (423). Verify on SAP; if it bites, send the impact legs stateful with the lock handle, as `package_guard.go` does for its lookup.
- **New create-fill paths.** Upstream's DDIC structure, table, ENHO and function-module creates are exempted with `withImpactCreateFill`; confirm none of them also updates pre-existing objects.
Design: [docs/plans/2026-08-15-impact-gated-writes-design.md](docs/plans/2026-08-15-impact-gated-writes-design.md)

### 2. Quality foundation
- Safe-by-default decision: `internal/mcp/server.go` still defaults to `adt.UnrestrictedSafetyConfig()` (the fork's stderr warning ships; flipping is a breaking change)
- Upstream now covers universal routing (`route_eleven_test.go`, `sweep_test.go`, `readonly_classes_test.go`); re-assess which fork-specific routing tests are still missing

### 3. Graph Engine (`pkg/graph/`)
Upstream advanced it (`pkg/graph/adtsource/`, D010INC load graph, cross-reference sections). Re-check the old pending list (`builder_adt.go`; unifying `cmd/vsp/cli_deps.go` and `pkg/ctxcomp/analyzer.go`) against current code before planning. Design: [002](reports/2026-04-05-002-graph-engine-design.md), [003](reports/2026-04-05-003-graph-engine-alignment-for-claude.md)

### 4. GUI Debugger (Issue #2)
Delivered upstream: debugger over plain ADT (v2.42, no Z code), a local debugger UI (v2.55), and `vsp dap` for DAP editors (v2.60). Evaluate it; don't rebuild it.

---

## Build & Test

```bash
go build -o vsp ./cmd/vsp               # Build
go test ./...                            # Unit tests
make build-all-all                       # Release build, all 6 platforms (build-all builds only 3)

# Integration tests (needs a SAP system or the OSD emulator)
SAP_URL=http://host:port SAP_USER=user SAP_PASSWORD=pass SAP_CLIENT=001 \
  go test -tags=integration -v ./pkg/adt/
```

Key flags: `--mode focused|expert|hyperfocused`, `--read-only`, `--allowed-packages "Z*"`, `--block-free-sql`, `--disabled-groups 5THD`, `--expect SID.CLIENT/USER`

**CI (inherited from upstream):**
- **Blocking:** build, vet, tests (`-race`, shuffled), the correctness lint on new code (`.github/ci/lint.sh gate`), and the leak scan.
- **Advisory:** full lint, complexity and token drift (`make metrics`), fuzz, and an integration run against the OSD SAP emulator (`.github/workflows/osd-integration.yml`).
- **Hooks:** opt-in, enabled with `git config core.hooksPath .githooks`. The pre-push hook runs the lint gate and the leak scan.
- **Fork-only workflows:** `sync-upstream.yml` (daily upstream check), `claude.yml`.
- **Lint locally on macOS:** `install-golangci-lint.sh` fetches the linux-amd64 binary only. Build the pinned version instead: `GOBIN=<dir> go install github.com/golangci/golangci-lint/v2/cmd/golangci-lint@<GOLANGCI_LINT_VERSION from ci.yml>`, then `PATH=<dir>:$PATH ./.github/ci/lint.sh gate <base>`. `lint.sh` refuses any other version. Build and run it on the toolchain `go.mod` pins (`export GOTOOLCHAIN=go1.26.8`, as CI does). With a newer Go on `PATH` (Homebrew's 1.27), a linter built with 1.26 panics with "file requires newer Go version", and one built with 1.27 fails the canary because v2.13.2 cannot read 1.27's export data.

### Reconciling counts

When updating the Project Status table, derive — never copy:

```bash
grep -nE 'want(Hyperfocused|Focused|Expert)Tools\s*=' internal/mcp/tools_parity_test.go   # pinned mode counts (tested against the registry)
git grep -cE '^func Test' -- '*_test.go' | awk -F: '{s+=$2} END {print s}'                 # test functions (tracked files only)
go list -f '{{if or .TestGoFiles .XTestGoFiles}}{{.ImportPath}}{{end}}' ./... | grep -c .   # packages with tests
ls reports/ | wc -l                                                                          # reports
```

Tool registration lives in `internal/mcp/tools_<domain>.go` (one `register*Tools` per domain), so grepping `tools_register.go` alone undercounts. When a tool is added or removed, update the pins in `tools_parity_test.go` and every published copy: `docs_parity_test.go` fails on any doc (README.md, CLAUDE.md, docs/cli-agents/*.md) that disagrees.

---

## Configuration

```bash
# Using environment variables
SAP_URL=http://host:50000 SAP_USER=user SAP_PASSWORD=pass ./vsp

# Using cookie authentication
./vsp --url http://host:50000 --cookie-string "sap-usercontext=abc; SAP_SESSIONID=xyz"
./vsp --url http://host:50000 --cookie-file cookies.txt
```

| Variable / Flag | Description |
|-----------------|-------------|
| `SAP_URL` / `--url` | SAP system URL (e.g., `http://host:50000`) |
| `SAP_USER` / `--user` | SAP username |
| `SAP_PASSWORD` / `--password` | SAP password |
| `SAP_CLIENT` / `--client` | SAP client number (default: 001) |
| `SAP_LANGUAGE` / `--language` | SAP language (default: EN) |
| `SAP_INSECURE` / `--insecure` | Skip TLS verification (default: false) |
| `SAP_COOKIE_FILE` / `--cookie-file` | Path to Netscape-format cookie file |
| `SAP_COOKIE_STRING` / `--cookie-string` | Cookie string (key1=val1; key2=val2) |
| `SAP_MODE` / `--mode` | Tool mode: `hyperfocused` (default since `880aa68`) · `focused` · `expert` — tool counts in Project Status |
| `SAP_DISABLED_GROUPS` / `--disabled-groups` | Disable tool groups: `5`/`U`=UI5, `T`=Tests, `H`=HANA, `D`=Debug, `C`=CTS, `G`=Git, `GC`=gCTS, `R`=Reports, `I`=Install, `N`=i18n, `X`=Experimental |
| `SAP_VERBOSE` / `--verbose` | Enable verbose logging to stderr |
| `SAP_EXPECT` / `--expect` | Pin the connection to `SID[.CLIENT][/USER]`; refuse to log on or work against anything else |
| `VSP_CACHE` / `VSP_CACHE_TTL` / `VSP_CACHE_PATH` | Response cache for GETs (in memory, or SQLite with a path); emptied on any write |
| **Safety Configuration** | |
| `SAP_READ_ONLY` / `--read-only` | Block all write operations (default: false) |
| `SAP_BLOCK_FREE_SQL` / `--block-free-sql` | Block RunQuery execution (default: false) |
| `SAP_ALLOWED_OPS` / `--allowed-ops` | Whitelist operation types (e.g., "RSQ") |
| `SAP_DISALLOWED_OPS` / `--disallowed-ops` | Blacklist operation types (e.g., "CDUA") |
| `SAP_ALLOWED_PACKAGES` / `--allowed-packages` | Restrict to packages (supports wildcards: "Z*") |
| `SAP_ENABLE_TRANSPORTS` / `--enable-transports` | Enable transport management operations (default: false) |
| `SAP_TRANSPORT_READ_ONLY` / `--transport-read-only` | Only allow read operations on transports (list, get) |
| `SAP_ALLOWED_TRANSPORTS` / `--allowed-transports` | Restrict transport operations to specific transports (comma-separated, supports wildcards: "A4HK*") |
| `SAP_ALLOW_TRANSPORTABLE_EDITS` / `--allow-transportable-edits` | Allow editing objects in transportable packages (default: false) |
| `SAP_IMPACT_GATE` / `--impact-gate` | Blast-radius gate on writes: `off` (default) · `advise` (attach impact summary to write results) · `block` (additionally refuse high-impact writes until confirmed with the `confirm` token) |
| `SAP_IMPACT_THRESHOLD` / `--impact-threshold` | Risk tier at which `--impact-gate=block` refuses: `high` (default) · `medium` (also gates unknown risk) |
| **Feature Configuration (Safety Network)** | |
| `SAP_FEATURE_HANA` / `--feature-hana` | HANA database detection: auto, on, off (default: auto) |
| `SAP_FEATURE_ABAPGIT` / `--feature-abapgit` | abapGit integration: auto, on, off (default: auto) |
| `SAP_FEATURE_RAP` / `--feature-rap` | RAP/OData development: auto, on, off (default: auto) |
| `SAP_FEATURE_AMDP` / `--feature-amdp` | AMDP/HANA debugger: auto, on, off (default: auto) |
| `SAP_FEATURE_UI5` / `--feature-ui5` | UI5/Fiori BSP management: auto, on, off (default: auto) |
| `SAP_FEATURE_TRANSPORT` / `--feature-transport` | CTS transport management: auto, on, off (default: auto) |

⚠️ With no safety flags the server runs fully unrestricted (and warns on stderr). For anything beyond a sandbox, start from `--read-only` or `--allowed-packages`.

## Codebase

```
cmd/vsp/              CLI entry + commands (devops_*.go per command family)
internal/mcp/
  handlers_*.go       Domain handlers (read, edit, debug, graph, ...)
  tools_register.go   Mode logic (shouldRegister) + registration order
  tools_<domain>.go   register*Tools per domain
  tools_focused.go    Focused mode whitelist
  handlers_universal.go  Hyperfocused single tool (SAP)
  help/*.txt          Help topics (embedded)
  readonly_classes_test.go  READ/MUTATE/EXECUTE classification of every tool and action
pkg/
  adt/                ADT client (HTTP, CSRF, sessions, all SAP ops), one file per domain:
    client.go           Client, NewClient*, keep-alive, cookies, Language, Safety
    package_guard.go    package allowlist (safety gate, used by checkMutation)
    search.go  objects_read.go  package_read.go  ddic_read.go  query_sql.go  system_info.go
    lock.go  create.go  delete.go  object_urls.go  table_create.go  ...
    debugger.go         ADT debugger requests and parsers (no ZADT_VSP needed). The held stateful session lives in internal/mcp/handlers_debug_session.go; the standalone client methods use the ordinary transport
    git_import.go       abapGit zip import / conditional delete (via ZADT_VSP)
  graph/              Dependency graph engine
    adtsource/          What the graph is read from on SAP; shared by cmd/vsp and internal/mcp
  datacluster/        EXPORT data cluster parser (BALDAT, INDX, STXL)
  sapcompress/        SAP LZH and LZC decoders
  temse/  itf/        TemSe spool → lines; SAPscript ITF → Markdown
  ctxcomp/            Context compression (dep resolution for read)
  abaplint/           ABAP lexer + parser + lint rules
  dsl/  cache/  scripting/   Fluent API and YAML workflows; caches; Lua
  (the ABAP transpilers, ex-`vsp compile`, moved to github.com/oisee/abapiti)
src/ + embedded/abap/ ZADT_VSP ABAP sources (embedded/ is generated from src/; CI fails on drift)
```

| Task | Files |
|------|-------|
| Add MCP tool | `tools_<domain>.go` + `handlers_*.go` + `tools_focused.go` (see below) |
| Add ADT operation | the domain file in `pkg/adt/`; `package_guard.go` when mutating |
| Change help text | `internal/mcp/help/<topic>.txt`, then regenerate the help golden |
| Touch SSO auth | `pkg/adt/sso*.go`, `cmd/vsp-sso/`, `cmd/vsp/sso.go` |
| Add graph feature | `pkg/graph/`, `pkg/graph/adtsource/` |
| Add lint rule | `pkg/abaplint/rules.go` |
| Add integration test | `pkg/adt/integration_test.go` (honour `VSP_TEST_PACKAGE` / `VSP_TEST_TIMEOUT`) |
| Change ZADT_VSP | `src/`, then regenerate `embedded/abap/`; keep the guard tests in `embedded/abap/*_test.go` pinning every refusal |

---

## Adding a New MCP Tool

1. Handler in `handlers_*.go`:
```go
func (s *Server) handleX(ctx context.Context, req mcp.CallToolRequest) (*mcp.CallToolResult, error) {
    name, _ := req.GetArguments()["name"].(string)
    result, err := s.adtClient.Method(ctx, name)
    if err != nil { return newToolResultError(err.Error()), nil }
    return mcp.NewToolResultText(format(result)), nil
}
```
2. Register it in the matching `tools_<domain>.go` with `shouldRegister("X")`. A new domain also needs a call in `tools_register.go`.
3. Route it in `handlers_analysis.go` (or the appropriate router).
4. Add it to `tools_focused.go` if it is needed in focused mode.
5. Classify it in `internal/mcp/readonly_classes_test.go` as READ, MUTATE or EXECUTE. The read-only invariant test fails with "classify me" otherwise.
6. Run `go test ./internal/mcp -run 'TestToolRegistryGolden|TestHelpGolden' -update-tools-golden -update-help-golden` and commit the golden diff.

**Safety gates come before any write.** Read-only, operation filters and free SQL are refused before anything is sent. With `--allowed-packages`, `checkMutation` may first send a read to resolve an existing object's package. It never writes before the gate has passed.

---

## Working against a live SAP system

- **Use only the dedicated test user, and print it first.** A `.vsp.json` in the working directory beats environment variables. Run live CLI checks from an empty scratch directory and confirm the user with `vsp config show` before the first request.
- **Pin the target with `--expect SID.CLIENT/USER`** (or `SAP_EXPECT`). A wrong user is then refused before any logon, and a wrong system or client before anything else is sent.
- **Stop at the first 401. Don't retry.** A wrong password for a real user counts against `login/fails_to_user_lock`, and one sweep locks the account for a day. After that, even the correct password returns 401.
- **To provoke a failure, use these in order:**
  1. a client-side refusal (`--block-free-sql`, `--disallowed-ops`);
  2. an `httptest` server that returns 403;
  3. an object that doesn't exist;
  4. an unresolvable hostname;
  5. a user that doesn't exist, for a few requests only.

  Never a real user with a wrong password.
- **Throwaway objects go in `$TMP` or a `$ZVSP_*` scratch package.** End every live run with proof that nothing is left: search by prefix, read each object back (404), and confirm no ENQUEUE locks remain.
- **After testing a branch's ZADT_VSP, reinstall main's.**
- **vsp never runs a transport import.** Adding a request to the import queue is allowed. The import stays a human step in STMS.

## Common Issues

1. **CSRF errors** are auto-refreshed in `http.go`.
2. **Locks and sessions:** a lock handle lives in a stateful session, and any stateless request between LOCK and the write can kill it (423). See [`docs/dev-notes.md`](docs/dev-notes.md#lock-handles-and-sessions-91-family). Check stateful vs stateless before changing transport or auth logic.
3. **Auth:** use basic auth OR cookies, never both. `HasBasicAuth()` disables `ReauthFunc`, so a stray `SAP_USER`/`SAP_PASSWORD` alongside SSO silently kills auto-refresh.
4. **Expired SSO sessions don't return 401.** ICF forwards to the IdP, and a logon page arrives under a 200. Detection is by origin and by a missing CSRF token (`http.go`).
5. **ZADT_VSP** (the APC/WebSocket bridge) is required for the WebSocket-based MCP features: RFC and RunReport over the bridge, abapGit zip import and delete, and transport upload. Classic RFC (`vsp rfc call`, `vsp rfc run`) and ADT debugging don't need it.
6. **Response cache** (`VSP_CACHE`, `pkg/adt/response_cache.go`):
   - It keeps GET answers and data-preview queries on the tables in `stableTables`.
   - It is emptied on any write through the client.
   - A change made by someone else inside the TTL is invisible to it.

## Security

Never commit `.env`, `cookies.txt`, `.mcp.json`, or local agent/MCP config files (all in `.gitignore`). Tracked examples (`.env.example`, `.mcp.json.example`) must contain placeholder values only.

### Sanitize policy for tracked docs, tests, and examples

The public repo must not contain concrete identifiers that tie code or
docs to a live SAP system, a real user, or a customer's ABAP namespace.
Anything that does belongs under `.local/` (gitignored) and never in
`contexts/`, `reports/`, `docs/`, or any tracked test fixture.

**Never in tracked files:**
- Real SAP usernames — use `TESTUSER`
- Real hostnames or IPs — use `dev.example.local`, `prodsys-a.example`, `trialsys.example`
- System aliases that name a live box — use `devsys`, `devsys-adt`, `prodsys-a`, `prodsys-b`
- Live transport numbers (`DEVK[0-9]+`, `R[0-9]{2}K[0-9]+`, `D[0-9]{2}K[0-9]+`) — use `TR-EXAMPLE`
- Live change request IDs — use `CR-EXAMPLE`
- Customer ABAP namespaces from real projects — use synthetic `ZDEMO_*`, `ZCL_DEMO_*`, `ZIF_DEMO_*`, `$ZDEMO`
- Customer transport attribute names — use `Z_CR_ATTR`
- Real passwords, API keys, bearer tokens (obvious, but stated)
- Real person names tied to private systems (OSS attribution for upstream libraries is fine — "user X on private host Y" is not)

**Always OK in tracked files:**
- `$ZHIRTEST*`, `ZCL_HIRT*`, `ZCUSTOM_DEVELOPMENT` — pre-agreed synthetic fixtures
- Public GitHub handles that are already in the Go module path
- Upstream OSS attribution for library authors

**Operational scratch goes under `.local/`** — session notes, live CR
dumps, bug repros with real identifiers, debugging transcripts. The
`.local/` dir is gitignored. If you need to reference it from a
tracked doc, redact first.

**Before every commit that touches `reports/`, `contexts/`, `docs/`,
or test fixtures:** scan the staged diff for the identifier families
above. The detection signature (concrete literal list of past-leaked
strings) lives at `.local/scripts/check-identifiers.sh` and is
gitignored on purpose — the signature itself would otherwise be the
leak it is trying to prevent. Structural patterns safe to commit:

```bash
git diff --cached | grep -nE \
  '\b[0-9]{1,3}\.[0-9]{1,3}\.[0-9]{1,3}\.[0-9]{1,3}\b|' \
  '\b[A-Z][0-9]{2}K[0-9]{6}\b|' \
  '\bDEVK[0-9]{6,}\b'
```

That catches IPv4 literals and SAP transport IDs without hardcoding
a specific customer's values. Pair it with the private signature
file for the names-based families (usernames, hostnames, ABAP object
prefixes). If either matches, move the content under `.local/` and
replace the tracked version with a synthetic placeholder. Rule of
thumb: "would a stranger reading this file be able to identify the
customer, the system, or a live account?" If yes, redact.

**The leak scan (inherited from upstream CI) enforces this** in CI and at pre-push, in full only where the identifier list is available. Fork PRs (no secret) and a pre-push run without `.local/leak-identifiers.txt` check generic patterns only, so treat those as partial. It reads text, hex, base64 and UTF-16, checks every added line and commit message, and takes its identifier list from the `VSP_LEAK_IDENTIFIERS` secret or `.local/leak-identifiers.txt`. Exceptions go in `.github/ci/leakscan-allow.txt`, each with a reason, in a PR of their own. The rule of thumb: could a stranger reading this file identify the customer, the system or a live account? If yes, redact. On this fork, set the `VSP_LEAK_IDENTIFIERS` repo secret, or the CI scan stays partial.

## Conventions

**SAP object names:** the kind prefix, then the domain token `VSP`, then the name. There is never an underscore straight after `Z`.

| Kind | Form | Ours |
|------|------|------|
| Class | `ZCL_<domain>_<name>` | `ZCL_VSP_GIT_SERVICE` |
| Interface | `ZIF_<domain>_<name>` | `ZIF_VSP_SERVICE` |
| Program / function group / FM / message class | `Z<domain>_<name>` | `ZVSP_GIT_IMPORT` |
| Package | `$ZADT_VSP` | |

A numeric bucket (`ZCL_VSP_00_AMDP_TEST`) is used only for test fixtures. Older `ZADT_CL_*` / `ZCL_ADT_*` names have `ZCL_VSP_*` successors; don't add more.

### Debugging via Unit Tests
To trigger breakpoints programmatically (without SAP GUI):
1. Create a class with test methods (`lcl_test` pattern)
2. Set external breakpoint on the test code
3. Run `RunUnitTests` to trigger the breakpoint
4. Use `DebuggerListen` → `DebuggerAttach` to catch and debug

This allows AI-driven debugging without manual SAP GUI interaction.

## Reports and Documentation

### Report Naming Convention

**Format:** `./reports/{YYYY-MM-DD-<number>-<title>}.md` — sequential numbers starting from 001 each day, lowercase hyphen-separated titles. Date range so far: 2025-12-02 through 2026-10-02. Browse `reports/` for the full listing; the 11 reference documents (ADT discovery/internals/capability guides, cookie-auth guide, focused-mode proposal, Go-port assessment, rename analysis) are non-numbered.

### Creating New Reports

1. **Determine the date:** ISO format `YYYY-MM-DD` (creation date)
2. **Assign next number:** Continue sequence from last report that day
3. **Use the format:** `reports/{YYYY-MM-DD-<number>-<title>}.md`
4. **Include metadata** at the top:

```markdown
# Report Title

**Date:** 2026-07-11
**Report ID:** 001
**Subject:** Brief description
**Related Documents:** Links to related reports
```

---

## Areas Requiring Care

| Area | Notes |
|------|-------|
| `pkg/adt/package_guard.go`, `checkMutation` | Safety gate. Move it in its own commit; never weaken it in a refactor |
| `internal/mcp/readonly_*_test.go` | Judges what goes on the wire, not the label: a write labelled READ that goes over WebSocket or RFC isn't caught |
| `pkg/adt/git_import.go` + `src/zcl_vsp_git_service.clas.abap` | Conditional delete: version read under the lock; sha256 decides over the stamp; dependent objects first |
| `handlers_amdp.go` | Experimental: session works, breakpoints unreliable |
| `pkg/adt/ui5.go` | Writes through the ADT filestore (upload, delete, create app) and is MCP-reachable. With `--allowed-packages` set, every UI5 mutation is refused, because app→package resolution is unimplemented |
| `pkg/datacluster/` | Reverse-engineered format. A marker or type code not seen in `testdata/` fails loudly: add the fixture first, then the code |
| `pkg/adt/sso*.go` | Under WSL the browser step must be a Windows process (PRT/WAM); needs `vsp-sso.exe` from `make sso-helper` |
| ABAP transpilers (ex-`vsp compile`) | Moved to [ABAPiti](https://github.com/oisee/abapiti); fix them there, not here |
| `docs/cli-agents/*` | Config drift: Codex TOML differs from the Claude/Gemini JSON docs |
| `pkg/adt/impact*.go`, `mutation_gate.go` step 4 (fork) | Impact gate. Enforced at the primitive (`UpdateSource`, `UpdateClassInclude`, delete gates), not only at handlers. Every new create-then-fill workflow upstream adds needs `withImpactCreateFill` after its create marker, or block mode can strand a half-created object |
| `vsp update` (`cmd/vsp/update.go`) | Fetches from `defaultReleaseRepo = "oisee/vibing-steampunk"` unless the binary carries a `ReleaseRepo` stamp (only `.github/ci/release.sh` sets it; `make build` does not). A locally built fork binary therefore self-updates to upstream's release and loses the fork's features. Use `--repo vinchacho/vibing-steampunk` once the fork publishes releases |
| Local listeners (`internal/mcp/server.go` HTTP transport, `cmd/vsp/debug_ui.go`) | HTTP MCP: DNS-rebinding protection comes from mcp-go's `rejectDNSRebinding` inside `StreamableHTTPServer.ServeHTTP`, not from `validateOrigin` (which only compares Origin with Host). Never set `WithDisableLocalhostProtection` or switch to mcp-go's `Handle` entry point. `vsp debug ui` (upstream code) checks no token, Origin or Host on `/api/*`: don't run it while browsing untrusted pages |
| `effectiveLockTransport` (fork, `lock_window.go`) | A raw write under a lock SAP bound to a request is judged and sent with that request. Upstream does this only in the workflows (`resolveWriteTransport`); keep the primitive-level carry-over on every sync |

## Feature Status

| Area | Status |
|------|--------|
| Impact-gated writes | ✅ Re-ported onto v2.62.1 on 2026-12-02 (fork-only; 12 gated tools, `InstallDummyTest` was removed upstream; `.vsp.json` `impact_gate`/`impact_threshold` per system) — blast-radius summary on update/edit/delete/rename (impact block: callers, packages, transport recency, risk tier, agent advice), opt-in block gate with confirm tokens; SAP_IMPACT_GATE/SAP_IMPACT_THRESHOLD (see flags table); integration coverage in pkg/adt/integration_impact_test.go; design: [docs/plans/2026-08-15-impact-gated-writes-design.md](docs/plans/2026-08-15-impact-gated-writes-design.md) |
| ActivateMultiple | ✅ Batch activation in one ADT request with mutual-dependency resolution (Eclipse parity); `ActivatePackage` rewired to use it; hyperfocused route `ACTIVATE_MULTI` (upstream PR #150; now via the v2.62.1 sync) |
| Write-safety & session hardening | ✅ The 2026-08-15 audit fixes (PR #156 era) are now mostly upstream's own: Augusto42's fail-closed, copy, install and Lua fixes landed upstream on 2026-09-02, alongside upstream's CSRF-session, CLI read-only and ExecuteABAP work. The fork adds two fixes upstream lacks: lock-correlated transport carry-over at the write primitives, and rename writing to the new object's `/source/main`. Regression tests: `pkg/adt/write_safety_regression_test.go`. Audit: [reports/2026-08-15-002-upstream-vsp-bug-audit.md](reports/2026-08-15-002-upstream-vsp-bug-audit.md) |
| Claude Code plugin (`plugin/`) | ✅ `vsp-abap-developer` — 21 skills (incl. `bootstrap-system-context` system-profile probe), trigger/scope description formula, Codex manifest; `scripts/validate-skills.py` lints manifests in CI; skills tracked + sanitized as of 2026-08-15 |
| Transport Changelog (v2.39.0) | ✅ `vsp changelog` / `vsp changes` — E070/E070A/E07T-driven package & CR-level change correlation |
| `cr-config-audit` | ✅ v2a.1 — value-level literal match, L2 SQLite cache, 1-hop transitive reach, DDIC delivery-class filter |
| RecoverFailedCreate | ✅ MCP primitive + `vsp recover-failed-create` CLI; reconciles partial-create on 5xx |
| Boundary crossing analysis | ✅ `vsp boundaries`, `tr-boundaries`, `cr-boundaries` with `--details` and HTML reports |
| Graph exports | ✅ DOT, PlantUML, GraphML, Mermaid (with package subgraphs, edge coloring) |
| Side-effects + LUW (Phase 1) | ✅ Extracts `CALL TRANSACTION`, `CALL TRANSFORMATION`, `LEAVE TO TRANSACTION` |
| SAML SSO | ✅ `pkg/adt/saml_auth.go` — S/4HANA Public Cloud (PR #97) |
| Package allowlist on mutations | ✅ `SAP_ALLOWED_PACKAGES` enforced on existing-object writes (PR #101) |
| `AnalyzeABAPCode` tool | ✅ abaplint-based static analysis (PR #89) |
| Slim V2 dead-code | ✅ Method-level with `--level` flag, TDEVC hierarchy resolution |
| Package health MVP | ✅ `vsp health <package>` — `--details`, `--format md/html`, `--report` file output |
| Browser auth | ✅ `pkg/adt/browser_auth.go` (chromedp-based interactive login) |
| ABAP LSP server | ✅ `internal/lsp/` — online diagnostics, go-to-definition |
| MCP handler domains | ✅ `cds`, `codeanalysis`, `gcts`, `graph`, `health`, `i18n`, `revisions`, `testing`, `transport_analysis` |
| `pkg/graph/` engine | 🚧 See Current Priorities |
| AMDP Debugger | ⚠️ Experimental — upstream v2.44–2.46 added AMDP debugging over plain ADT (breakpoints fire, SQLScript variables, statement traces); table-variable values still unreliable |
| UI5/BSP Mgmt | ⚠️ Partial — Read ops work; Create needs alternate API |

## DSL & Workflow Usage

```bash
# Run unit tests for a package
vsp workflow test "$TMP"
vsp workflow test "$ZRAY*" --parallel 4 --json

# Run YAML workflow
vsp workflow run examples/workflows/ci-pipeline.yaml --var PACKAGE=\$TMP
```

```go
// Go fluent API - Search & Test
objects, _ := dsl.Search(client).Query("ZCL_*").Classes().InPackage("$TMP").Execute(ctx)
summary, _ := dsl.Test(client).Objects(objects...).IncludeDangerous().Parallel(4).Run(ctx)

// Batch Import (abapGit-compatible; RAPOrder = DDLS → BDEF → Classes → SRVD)
result, _ := dsl.Import(client).FromDirectory("./src/").ToPackage("$ZRAY").RAPOrder().Execute(ctx)

// Batch Export (with all class includes)
result, _ := dsl.Export(client).Classes("ZCL_TRAVEL").ToDirectory("./backup/").Execute(ctx)

// RAP Deployment Pipeline
pipeline := dsl.RAPPipeline(client, "./src/", "$ZRAY", "ZTRAVEL_SB")
```

---

## Upstream Sync Automation

This fork automatically syncs with upstream `oisee/vibing-steampunk`. See [scripts/README.md](scripts/README.md) for details. **Upstream is pull-only — never push to or open PRs against `oisee/vibing-steampunk`.**

### Quick Sync

```bash
# Manual sync (recommended first time)
./scripts/sync-upstream.sh

# Auto-merge and push
./scripts/sync-upstream.sh --auto-merge --push

# Or trigger GitHub Action
gh workflow run sync-upstream.yml
```

### What's Automated

- ✅ Daily checks for upstream changes (2 AM UTC)
- ✅ Auto-merge when no conflicts
- ✅ Fix import paths (`oisee` → `vinchacho`) — Go imports only; see "After an upstream merge" for goldens and CI configs
- ✅ Update dependencies (`go mod tidy`)
- ✅ Build & test verification
- ✅ Create PR for review
- ⚠️ CLAUDE.md updates (template provided, manual review needed)
- ⚠️ Markdown URL fixes (`oisee` → `vinchacho` in `docs/` only, NOT `articles/`)
- ⚠️ CLAUDE.md/README.md conflict resolution (script only handles `cmd/vsp/main.go`)

### After an upstream merge

Taking upstream's side of a conflict can silently drop a fork fix that upstream never took (the v2.62.1 sync lost two). Before opening the PR:

1. **Run the fork's own regression tests** — `pkg/adt/write_safety_regression_test.go`, `pkg/adt/impact*_test.go`, `cmd/vsp/devops_impact_test.go`, `cmd/vsp/cli_systems_test.go`. A failure names a lost fork fix.
2. **Rewrite the module path everywhere**, not only in Go imports: `internal/mcp/testdata/tools_golden/`, `.github/ci/golangci-full.yml`, `.github/ci/release.sh`. Then run `gofmt` on the files whose imports moved.
3. **Re-wire fork features onto new upstream code paths:** a new create-then-fill workflow needs `withImpactCreateFill`; a new gated write tool needs `confirmParam()` (`internal/mcp/tools_impact.go`) and `applyImpactConfirm` in its handler. The CLAS update branch of `WriteSource` must still hand `test_source` (with or without `method=`) to `writeClassWithTests` (`pkg/adt/workflows_class_tests.go`); an upstream rewrite of that branch silently brings back the old two-lock path. `EditSourceWithOptions` must still apply its edits through `applyEdits` (`pkg/adt/edit_pairs.go`), in both the method and the whole-source branch; an upstream rewrite that reinstates the single old_string match silently drops `edits[]`. Then regenerate the tool and help goldens.
4. **Judge CI against upstream, not against fork `main`.** On a sync PR, the leak scan reads the base's allow-file, and the lint gate counts upstream's existing findings as new, so both go red. Check them locally with `lint.sh gate upstream/main` and `leakscan -root . -diff upstream/main` (built from `.github/ci/leakscan`). Only what those report is the fork's.
5. **Merge with a merge commit — never squash or rebase.** The upstream tip has to stay an ancestor of `main`, or the next sync replays every upstream commit.
6. **Expect a one-time red leak scan on the push to `main`.** The push scan reads every commit the merge brings in. Upstream's history has private-IP lines from before upstream had a leak scan (e.g. `6cc9b3d`), and they can't be removed downstream. Later pushes scan only their own commits.

The local clone's `upstream` remote has its push URL set to `no-push-upstream-is-pull-only` (`git remote set-url --push upstream ...`), so a stray `git push upstream` fails.

### Conflict Resolution Strategy

When resolving fork-vs-upstream conflicts:
- **CLAUDE.md data sections** (test counts, feature lists, codebase structure): keep fork (HEAD) — it has richer, more accurate content
- **CLAUDE.md new content** (new sections from upstream): merge in
- **README.md URLs**: keep `vinchacho` URLs, incorporate new upstream content (links, badges)
- **`docs/` markdown**: fix `oisee` → `vinchacho` in all repo URLs
- **`articles/`**: do NOT change `oisee` references — these are published upstream author content referencing their own repos (`oisee/zork-abap`, `oisee/vivid-vibes`)
