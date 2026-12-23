# Phase 0: upstream sync, security updates, sync workflow

**Date:** 2026-12-23
**Subject:** Catch up with upstream `ef90a07` (180 commits after v2.62.1), patch reachable vulnerabilities, make the daily sync report conflicts
**Related Documents:** [tool gaps](../vsp-tool-gaps.md)

## Why
Later work (open gaps, the full audit) should target the code we will keep, not code 180 commits old.

## Approaches
- **A. Three PRs: merge, security updates, sync workflow (chosen).** Each can be reviewed and reverted alone.
- B. One PR. Fewer steps, but a regression could come from upstream or from our updates.
- C. Cherry-pick selected commits. Smaller now, harder at every later sync.

## Design
1. **Merge** the upstream tip with a merge commit. Keep the impact gate, `edits[]`, lock-correlated transport carry-over and the rename source fix; the fork's regression tests must pass. Check `WriteClassIncludeLocked` against the impact gate. Accept upstream's removal of the native lint (`vsp lint`, `AnalyzeABAPCode`) and point plugin skills at SAP's syntax check and ATC.
2. **Security updates:** Go 1.26.12, `golang.org/x/net` 0.64.0, `github.com/gobwas/ws` 1.5.0, and a `govulncheck` CI job.
3. **Sync workflow:** it fails because it opens an issue and issues are disabled on the fork. Report conflicts in the run summary, fail with a clear message, and re-enable the schedule.

## Non-goals
New features, and merging upstream PRs that are still open.

## Checks per PR
Build, vet (also with the `integration` tag), `go test -race -shuffle=on ./...`, lint gate against `upstream/main`, leak scan. No live SAP run.
