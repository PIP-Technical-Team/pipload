---
date: 2026-10-23
depth: full
type: standard
plan: .cg-docs/plans/2026-10-20-m2-pipload-stamp-adapter.md
findings:
  P2.1: fixed
  P2.2: fixed
  P3.1: fixed
---

# Phase 2 Automatic Review

**Review mode:** full; installation and synthetic-fixture risk, with architecture/API and data-quality emphasis.
**Scope:** complete adapter working-tree and untracked test changes, five manuals, execution records and relevant runtime/provenance. No staging.
**Findings:** 3 (P0: 0, P1: 0, P2: 2, P3: 1).
**Disposition:** all fixed, none skipped or remaining. Phase 2 review closed.

## Findings And Fixes

- **[P2.1]** `R/load_aux_data.R`, PPP default-filter block - Explicit PPP suffixes bypassed filtering because the condition compared the full name only to `ppp`. Reported by cg-performance as M2-API-02, `safe_auto`.
  **Fix:** derive a logical measure name solely for the comparison, preserving the literal loaded path. Apply the artifact's existing `ppp_default_by_year` flag with class-neutral row selection, so both fst data.frames and qs2 data.tables work. Do not introduce a hard-coded year policy. FALSE retains all rows; missing default flag fails clearly.
  **Verification:** real-storage regression covers bare, suffixed and extensionless literal PPP names, both formats, exact pins, TRUE/FALSE/NA flags and the disabled filter. The first draft lacked the real flag and was corrected; red2-4 then demonstrated actual suffix bypass and FST filtering defects. phase2-3 passed after the fix, followed by current final gates.

- **[P2.2]** `R/pip_inv_enrich.R`, matching-record validation block - Character NA/empty content hashes were accepted and reached exact payload reads, contradicting the invalid-record/unknown policy. Reported by cg-testing as M2-P2-01, `manual`.
  **Fix:** reject missing, empty and whitespace-only content hashes before loading, without computing or validating a producer hash algorithm. Preserve legitimate missing code hashes. The owning session applied this scoped manual correction under the user's blanket necessary-fix authorization; no permission question was asked.
  **Verification:** added three real saved-catalog corruption variants with byte restoration; red2-5 demonstrated bad payload reads before the fix. Current gates verify zero bad-payload reads, aggregate errors when none are readable, partial success with warning/NA otherwise, and a positive public save with code hashing disabled.

- **[P3.1]** Execution report, final-gate wording - Two phrases implied a package-wide suite despite the explicit three-file scope. Reported by cg-documentation as M2-DOC-01, `safe_auto`.
  **Fix:** use `complete approved three-file test subset`, retaining the formal-comparison harness failure and successful retry chronology. No evidence was altered.

## Agent Coverage

| Agent | Usable Result |
|---|---|
| cg-code-quality | No issues found |
| cg-testing | Missing-content-hash validation finding, fixed |
| cg-documentation | Coverage wording finding, fixed |
| cg-version-control | No issues found; prior portability/lifecycle fixes confirmed |
| cg-reproducibility | No issues found |
| cg-performance | PPP suffix/default-filter finding, fixed |
| cg-architecture | No issues found |
| cg-data-quality | No issues found |
| cg-learnings-researcher | No issues found; vector-field and caller-column lessons checked |
| cg-adversarial | No new P0-P2 finding reported |

All ten results were usable. Reviews were static and did not independently execute the supplied runtime evidence. No model override or automatic reviewer retry occurred. Root applied the fixes, preserved their red baselines and reran the approved gates.

## Final Evidence

Canonical runtime root R is `E:/PovcalNet/01.personal/wb384996/PIP/pipload-m2-stamp-adapter-runtime`.

- Fresh E-drive export verified all 100 producer files against immutable stamp commit `5d1ddebdc926dad9c6ec99c08a65e74baee0da92`, with explicit raw-byte/Git-clean newline bindings and archive digest.
- Pinned scratch installation exited 0; installed identity and actual namespace are bound to `R/library/retry-1/stamp`. The global installation is not used as stamp.
- `R/evidence/preflight-1.json`: 52/52 explicit provenance, real-storage and genuine-receipt assertions passed.
- `R/evidence/final-1.json`: 78 tests / 1,047 expectations passed, zero failures/errors/test warnings/skips, plus unchanged public positional/default checks. Installed/source manifests and child outputs are retained under R/evidence.
- `R/evidence/docs-1.json`: all five allowed manuals parse/check successfully; worktree man content matches the complete generated output. DESCRIPTION, NAMESPACE and roadmap remain unchanged.
- Earlier C-drive functional final gates and every failed attempt remain read-only historical evidence, not silently replaced. Latest positive code-hash compatibility and invalid-content-hash cases passed before the complete E-drive rerun.

## Gaps

Only the approved three-file subset ran, not the eight excluded test files, examples, vignettes or R CMD check. Known exact data.table patch-build startup warning is recorded separately; all functional/other unexpected warnings still fail. Windows/R 4.5.2 was exercised; practical isolation is not an OS filesystem/network sandbox.

Earlier runtime writes incorrectly used C despite the global E-only storage rule. This was corrected prospectively: existing C evidence is preserved read-only and the final export/install/preflight/tests/documentation were freshly rerun on E. The correction does not erase the earlier storage-rule violation. No engine V6 or whole-M2 completion is claimed.

## Model Advisory

A strong follow-up option is an independent critical API/storage reviewer at high reasoning effort; a bounded static reviewer at medium effort is an economical option for documentation-only follow-up. These are capability suggestions, not selections; availability varies and no model or effort was switched.

Parsed 3 canonical finding IDs, matching the total and findings map.
