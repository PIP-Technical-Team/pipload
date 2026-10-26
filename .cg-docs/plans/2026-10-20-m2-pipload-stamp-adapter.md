---
date: 2026-10-20
title: "M2 Pipload Stamp Adapter: Forwarding, Receipts, and Pinned Access"
status: completed
completed-date: 2026-10-23
scope: "Standard"
brainstorm: "E:/PovcalNet/01.personal/wb384996/PIP/pipsystem/.cg-docs/brainstorms/2026-10-13-m2-stamp-contracts.md"
language: "R"
estimated-effort: "medium"
deviation-policy: "ask"
artifact-schema-version: 1
artifact-html: false
phases: 2
execution-report: ".cg-docs/work-reports/2026-10-23-m2-pipload-stamp-adapter.md"
current-phase: 2
completed-phases: [1, 2]
tags: [m2, pipload, stamp, adapter, historical-pins, receipts, test-safety]
---

# Plan: M2 Pipload Stamp Adapter

## Objective

Define the minimal pipload-local adapter work for task `m2-pipload-adapter-plan-2026-10-20`, milestone `m2-walking-skeleton`, feature `create-engine-skeleton` (pipload adapter sub-work set). Preserve stamp as the authority for versions, hashes, parents, and currentness while forwarding approved producer contracts and providing exact-pin data/metadata access with fst/qs2 compatibility.

**Execution copy completed: both phases, their full automatic reviews and the final light verification passed.** Direct user approval `PIPLOAD-M2-PRESTART-20261023`, followed by the `2026-10-23T14:47:29Z` necessary-fix authorization, superseded the historical capture-only restrictions for this execution. The original Plan at `E:/PovcalNet/01.personal/wb384996/PIP/pipload/.cg-docs/plans/2026-10-20-m2-pipload-stamp-adapter.md` remains historical input, not the progress target. Canonical final evidence is on E: 78 tests / 1,047 expectations, five validated manuals and two no-issues verification results. The execution report preserves all limitations, failed attempts and the earlier C-write storage violation. This is adapter completion, not engine V6 or whole-M2 completion.

## Context

### Authority and Permissions

The execution root is W = `E:/PovcalNet/01.personal/wb384996/PIP/pipload-m2-stamp-adapter`, branch `feat/m2-stamp-adapter`, base `ff9a81e386a09fb2531c154f63fd2b91521313c6`. The native worktree was created by the parent under the approved package; this documentation worker does not create a worktree/session or change Git refs. The original root `E:/PovcalNet/01.personal/wb384996/PIP/pipload` and its Plan/lifecycle remain unchanged. The charter's objective is PIP loading and inventory management; its current focus is compatibility with the new pipeline. This adapter scope aligns with that charter. Local configuration selects R, package development, data.table-collapse syntax, and standard review depth.

Historical capture authority: approval originally permitted creation only of `.cg-docs/plans/2026-10-20-m2-pipload-stamp-adapter.md` in the original root. Its target was absent at initial and pre-save inspection. Historical ACL inspection reported owner `WB\wb384996`, that account FullControl, and other existing access entries; this was not exclusive-worker or sandbox proof. Current direct approval assigns sole execution ownership to session `ses_e9983837affe88AGhO1Qydyc3j` under `WB\wb384996`. Other worker liveness is not independently certified. Unexpected different content or unowned existing outputs stop work without overwrite; the expected tracked, identical W charter is retained unchanged.

Historical review authority: on 2026-10-21 the user requested `/cg-plan-review` and correction of this Plan without starting `/cg-work`. That approval was restricted to review and Plan revision. Its capture/prohibition clauses are historical, not current execution authority. Original pin observations and capture outcomes remain historical evidence rather than fresh runtime facts.

Historical 2026-10-22 authority: the user approved `adapter-plan-revision`, replacing the mandatory historical clean-at-execution tested-commit prerequisite with an immutable source pin and prospective consumer verification. That amendment alone authorized no verification or implementation. Current approval fixes producer commit `5d1ddebdc926dad9c6ec99c08a65e74baee0da92`, tree `12ea22c4b2eaa0b2e1d93ea79d1cd20ca60cb4cb`; it is not relabeled a historical clean tested commit. Earlier review/history conclusions remain dated; current R1, Pre-Start Gate and V1 govern acceptance.

### Approved Execution Write Set

Approval/specification: `PIPLOAD-M2-PRESTART-20261023`, direct user `2026-10-23T10:42:25Z`, followed by direct `2026-10-23T14:47:29Z` authorization for necessary bounded corrections without further authorization requests. The initial named exceptions remain recorded; subsequent runtime recovery, test portability and review fixes are authorized by that later instruction. The global E-only storage rule remains mandatory. No unrelated destructive operation, original-checkout modification or roadmap completion is authorized.

- W source: `R/pip_read-write.R`, `R/load_aux_data.R`, `R/load_pip_data.R`, `R/pip_inv_enrich.R` only.
- W tests: `tests/testthat/test-pip_read-write.R`, `tests/testthat/test-pip_inv_enrich.R`, new `tests/testthat/test-m2-adapter-contracts.R` only.
- W generated documentation: `man/pip_read.Rd`, `man/pip_write.Rd`, `man/load_aux_data.Rd`, `man/load_pip_data.Rd`, `man/pip_inv_enrich.Rd` only.
- W documentary setup/lifecycle: retain identical tracked `compound-gpid.md`; copy `compound-gpid.local.md` and this Plan; after successful Plan validation create `.cg-docs/work-reports/2026-10-23-m2-pipload-stamp-adapter.md` and `.cg-docs/active-state/current.json`. The owning session may update the approved progress fields `status`, `completed-date`, `failing-steps`, `completed-phases`, `current-phase`, and `execution-report` only as actual evidence warrants. No phase-completion field is written during setup. No roadmap changes at any stage.
- Canonical runtime root is now `E:/PovcalNet/01.personal/wb384996/PIP/pipload-m2-stamp-adapter-runtime`, with subtrees `archives`, `source`, `docs`, `library`, `runner`, `tmp`, `home`, `cache`, `stores`, `evidence`. Final producer export, installation, preflight, full approved three-file subset and five-manual validation passed there. Earlier C-drive runtime writes violated the E-only rule; those artifacts are preserved read-only as historical evidence and must not be used for further output. This prospective correction is recorded in the execution report, not presented as retroactive compliance.
- This documentation subagent owns only the named W documentation/configuration/lifecycle outputs. It owns no package files, runtime resources, Git refs, stamp or pipsystem paths. Sole owning execution session remains the one named above; no session is created here.

Read-only design inputs are `pipsystem/SYSTEM_DESIGN.md`, `pipsystem/.cg-docs/plans/2026-10-10-m2-walking-skeleton.md`, and `pipsystem/.cg-docs/brainstorms/2026-10-13-m2-stamp-contracts.md`. They are not execution targets or runtime dependencies. Do not modify stamp or pipsystem. Design section 4 requires historical metadata from the same artifact version; sections 6 and 10 reserve rebuild authority to stamp and assign access to pipload. The umbrella's Step 3 separates pipload work under the engine feature and requires tested producer evidence. The brainstorm's adapter unit and test-safety sections are historical proposals, not current execution permissions.

### Historical Repository and Pin Evidence

The table records capture-time observations, not the current worktree inventory. Current documentary setup checks and their limits belong in the execution report.

| Evidence | Observed value | Limits |
|---|---|---|
| Pipload root and origin | Root above; `https://github.com/PIP-Technical-Team/pipload.git` | Organizational remote identity, not assignment of all local work |
| Current branch, HEAD, proposed base | `PROD`; `ff9a81e386a09fb2531c154f63fd2b91521313c6` | Starting/pre-save observed baseline, not an executed adapter commit |
| Default branch | `git symbolic-ref refs/remotes/origin/HEAD --short` returned `origin/PROD` | No assumption of main/master and no network freshness check |
| Local remote-tracking base | `refs/remotes/origin/PROD` resolves to the same pipload SHA | No fetch or remote/API access performed |
| Existing changes | Modified `.gitignore`; untracked `.compound-gpid/`, `.github/skills/`, `sessionInfoLog` | Preserve without reading runtime/session content or modifying these paths |
| Inspected pipload source identity | `git diff --exit-code HEAD -- R tests man NAMESPACE DESCRIPTION` exited 0 | These inspected package files match the observed SHA; runtime behavior untested |
| Registered pipload worktrees | One checkout, on `PROD` | Does not establish other processes/workers are absent |
| Proposed branch | `feat/m2-stamp-adapter`; exact local ref lookup failed because absent | Not created; recheck collisions before future use |
| Stamp inspected source | Root `E:/PovcalNet/01.personal/wb384996/Rpackages/stamp`; branch `ready_cran`; HEAD `235a18a58eabe15d5c98e7e4ee0e582eac60b4f5` | Current source observation only, NOT the tested producer pin |
| Stamp dirty-source limits | Modified `.gitignore`, `compound-gpid.local.md`; untracked `.compound-gpid/` | No stamp writes; package execution not performed |
| Immutable candidate producer-source pin | `5d1ddebdc926dad9c6ec99c08a65e74baee0da92` | Candidate content for separately approved prospective consumer verification; no branch, latest HEAD, package version, installed package or CRAN substitution |
| Historical clean-at-execution tested stamp commit | **UNKNOWN** | Historical gap preserved, not satisfied or relabeled; no longer a mandatory prospective prerequisite under the 2026-10-22 amendment |
| Pipdata dependency evidence | Root `E:/PovcalNet/01.personal/wb384996/PIP/pipdata`; `PROD`; `84442e979c98d33fa5565ab9e56d3179cc7d5278`; clean short status; DESCRIPTION diff against HEAD exited 0 | Inspected dependency direction only; no pipdata execution |
| Dependencies actually tested here | NONE | R, installed package paths/versions, package hooks and loaded producer identity not probed |

### Historical Producer Evidence and Prospective Source Binding

No exact producer close-out handoff or tested commit was attached to the invocation. A discovered document, `E:/PovcalNet/01.personal/wb384996/Rpackages/stamp/.cg-docs/work-reports/2026-10-15-m2-stamp-generic-gaps.md:313-327`, reports final installed tests PASS1873/FAIL0/WARN9/SKIP7, plus two deliberately excluded-vignette check warnings. Those are document-reported producer results, not tests rerun or independently certified here.

Crucially, report line 319 binds tests to an **uncommitted working-copy manifest**, not its base commit `ad9a483b6261166a6feefc64baea5d602198977b` alone. It records source-manifest MD5 `302c32dc5945df7875c192f7ae6aa9c2` and tarball MD5 `5643aa2026c3ef9dc80340304b9b7549`. These are historical local artifact identifiers, not a commit binding or cryptographic certification. Subsequent observed Git history includes further persistence/audit fixes and a merge; neither history nor current HEAD proves which commit passed the required producer close-out gates. Do not promote that manifest, report, base, or current HEAD into the missing exact tested commit.

The 2026-10-22 reconciliation documented candidate content `5d1ddebdc926dad9c6ec99c08a65e74baee0da92` and qualified inherited producer/archive evidence in `E:/PovcalNet/01.personal/wb384996/PIP/pipsystem/.cg-docs/orchestration/outputs/pipload/producer-pin-prerequisite-check/20261022T172056Z-pipload-reconciliation/handoff.md` and `evidence.md`. Those records and their historical gaps are not rewritten. Under the directly approved amendment, historical clean-at-execution proof is no longer mandatory; the immutable candidate source pin replaces that prerequisite, not the need for actual consumer verification.

Before adapter behavior changes, the approved prospective consumer-specific gate must establish that the loaded producer matches the fixed commit/tree above. Record producer source/content SHA, archive path/digest, source/install identity and commands, actual loaded library path/content binding, runtime/OS/dependency versions, exact commands/results/native exits and warnings/skips/exclusions, plus consumer HEAD and dirty working-content/test identity. Retain source-to-archive-to-install-to-loaded-library evidence rather than assuming a version string proves identity. V1 has NOT run. Missing/mismatched binding blocks behavior changes; do not choose another producer or substitute historical results.

The explicit installation exception permits ONLY pinned stamp into `S/library`, from a local `git archive` allowlist of `DESCRIPTION`, `NAMESPACE`, `LICENSE`, `R`, `man`. No network fetch, other dependency installation, global installation or producer full build/check is authorized or claimed. Missing other dependencies stops the future runtime stage. Every R child, including `R CMD INSTALL`, must receive controlled startup/profile, environment roots and library settings before process launch. Set `pipfun.log.auto = FALSE` before package load; block on unexpected warnings. Source inspection of project hooks plus controlled startup and bounded runtime inspection replaces the historical demand for a complete prior hook audit of installed lazy-load dependencies. This is practical isolation, explicitly NOT OS filesystem/network containment; residual access risks remain and must not be certified away.

### Existing Patterns and Minimal Changes

| Observed source | Finding | Planning consequence |
|---|---|---|
| `R/pip_read-write.R:48-107,151-187` | Read forwards version and alias; write forwards metadata/code/format/pk plus `...` and returns stamp's result invisibly | Verify parents, modern request/semantic schema and receipt preservation through existing forwarding first; no duplicate argument/store framework |
| `R/load_aux_data.R:37,61-66` | Artifact uses caller format in its path, but the nested `pip_read()` omits format | Propose passing `format = format`; test fst and qs2 explicitly |
| `R/load_pip_data.R:83-85,89-105,139-145,375-389` | Loader forwards format/version, but direct-ID checking removes any original extension before rewriting to qs2; inventory-derived IDs bypass that helper | Check original extension/format agreement before normalization on both paths; preserve existing extensions for format NULL and identity/default compatibility; no module identity migration |
| `R/pip_inv_enrich.R:219-282` | Constructs `versions/<id>/artifact` and calls qs2 directly; missing/read failures warn and yield NA, with an all-unreadable layout error | Replace private layout access with pinned public artifact loading; preserve legacy warning/NA behavior explicitly, never treat it as successful required-pin verification |
| `tests/testthat/test-pip_inv_enrich.R:1-14` | Builds imitation storage paths rather than actual stamp artifacts | Convert affected fixtures to real isolated stamp saves/pins before claiming integration |
| `DESCRIPTION:17-47`; `R/load_pip_deflated_data.R:146-172`; pipdata `DESCRIPTION:12-34` | Pipload imports stamp, fst, qs2 and pipfun; pipdata imports pipload; pipload's reverse convenience dependency on pipdata is only Suggests | Do not promote pipdata to Imports or route M2 I/O through deflation convenience calls |
| Inspected stamp `R/IO_core.R:588-626`, `R/format_registry.R:443-498` | Current source has versioned data and exact-version data-free sidecar access | Candidate public surfaces only until verified against the immutable pinned source and prospectively in the approved consumer gate |

Pipload's DESCRIPTION says stamp >= 0.0.10, not an exact tested dependency. A package version floor does not prove the modern producer contract. No DESCRIPTION, NAMESPACE, lockfile, or dependency change is proposed under this bounded work set; if a shipping dependency-floor policy is necessary, pause for exact approval rather than ship unsupported assumptions.

### Prior Work and Learnings

No existing M2 adapter Plan matches the target filename/topic. Existing recent plan titles concern verbosity, deflation convenience, or bulk metadata enrichment, not this feature. The completed `2026-05-28-pip-inv-enrich-fast-bulk-v3.md` is historical context, not a plan to overwrite. The relevant local brainstorm, `.cg-docs/brainstorms/2026-05-28-pip-inv-enrich-fast-bulk-loading.md`, selected private-layout reads for speed. Its reported 18x speedup is not measured here. Replacing that path may cost performance; do not promise equivalence or introduce a batch framework to recover it without evidence and approval.

No local `.cg-docs/BRAIN.md` appeared in the knowledge-file inventory, so the Brain-query protocol stopped at its existence check. Directly inspected solutions support preserving the soft dependency direction (`solutions/environment-issues/2026-05-14-soft-dep-circular-dependency-suggests.md`) and distinguishing mocked unit checks from real dependency evidence (`solutions/testing-patterns/2026-05-14-mocking-suggests-packages-local-mocked-bindings.md`). Mocking an unavailable package namespace is not assumed runnable; genuine adapter acceptance must use actual stamp storage.

## Requirements

| ID | Requirement | Source |
|----|-------------|--------|
| R1 | Fix an explicit immutable producer-source pin and require separately approved prospective consumer proof that the loaded producer matches it before adapter behavior changes; retain ownership/API/safe-gate prerequisites | Direct 2026-10-22 amendment; original ownership/API/safety boundaries |
| R2 | Forward explicit artifact versions, parent pins, calculation/helper fingerprints and metadata without duplicate authority | Invocation; design sections 6/10 |
| R3 | Preserve approved save and unchanged results without inventing success/execution proof | Invocation; discovered producer report D5-A/D5-D, subject to prospective pinned-source consumer verification |
| R4 | Preserve fst/qs2 compatibility through wrappers and PIP/aux loaders | Invocation; design section 11 |
| R5 | Read historical data and sidecar metadata from the same exact artifact pin; keep separate metadata artifacts distinct | Invocation; design section 4 |
| R6 | Report missing/invalid/unavailable pins without silently selecting latest | Invocation; design historical safeguards |
| R7 | Preserve dependency direction and stamp-only version/hash/parent/currentness authority | Invocation; package dependency declarations |
| R8 | Provide real adapter-local regression evidence and approved test-gate results, not complete V6/M2 claims | Invocation; umbrella Step 3 and brainstorm local-evidence boundary |
| R9 | Preserve original historical Plan/root; validate the amended execution copy before W lifecycle/progress writes; preserve pending evidence and full handoff | Direct PIPLOAD-M2-PRESTART-20261023 approval |

## Approved Producer/Consumer Contracts

These contracts and the targeted compatibility changes below are approved by `PIPLOAD-M2-PRESTART-20261023`; they still require prospective runtime evidence. Producer commit/tree are fixed above. Historical clean tested-commit identity remains UNKNOWN without being an acceptance substitute or a mandatory historical prerequisite. Documentation setup does not execute these contracts.

| Boundary | Proposed behavior | Compatibility and failure policy |
|---|---|---|
| `pip_write()` -> `stamp::st_save()` | Existing formals unchanged. Forward `parents`, `request`, `semantic_schema` by exact names through existing `...`; metadata/code/format/alias/pk stay explicit | Caller supplies producer-approved structures. Stamp validates/computes proof. No hashing/currentness logic in pipload |
| Save result -> caller | Return the actual producer result invisibly, including retained `version_id` and `skipped` when approved | Raw unchanged save does not certify a successful builder receipt. Do not create a receipt, map missing pins to latest, or silently turn errors into success |
| Execution receipt -> caller | Preserve producer IDs/results already supplied; use public `stamp::st_execution_info()` directly where data-free proof is needed in acceptance tests | Do not add a pipload receipt store or wrapper solely for symmetry. Unknown/invalid explicit receipt must not resolve to another receipt |
| Existing `pip_read()` data path | Preserve `id, format, version, alias, verbose` positions/defaults and exact version forwarding | NULL/latest, relative selectors and available-version listing remain legacy behaviors; an explicit immutable read uses a nonempty character version ID, not a relative selector |
| Loader identity and physical format | For direct and inventory-derived IDs, check a present extension against non-NULL `format` before stripping/replacement; mismatch aborts with zero reads. Append a requested extension only if none exists | Keep default `format = "qs2"`. With `format = NULL`, preserve the literal path and existing extension; no sibling search. Pinned persisted format or the producer's documented legacy default qs2 is allowed; an unresolved literal path fails. Historical ambiguous/unambiguous resolution wording is superseded: no producer ambiguity-detector promise |
| Approved sidecar access | Append `metadata_only = FALSE` after existing `verbose` in `pip_read()`; when TRUE, require exact nonempty scalar character `version`, validate file/format consistently, delegate to public `stamp::st_read_sidecar(..., version_id = version)` | NULL, NA, empty, vectors, available/interactive/relative selectors reject. Return metadata list; no artifact data load or current-sidecar fallback. Signature is explicitly approved; runtime proof remains pending |
| Same-pin pairing | Caller supplies the same `(artifact identity, alias, exact version ID)` to data read and metadata-only read | Do not resolve latest twice or infer a metadata version from time. No new paired release object/API |
| Separate inventory metadata artifact | `path_metadata` identifies its own artifact; `version_id_metadata` must be a nonmissing nonempty scalar character exact ID per row, without coercion. For valid pins query public `stamp::st_versions()` and use public exact-pin loading only after exactly one valid matching catalog row | Reject numeric 0/-1/positive, logical, empty, vector/list and reserved latest/relative/interactive/listing directives before readers or mutable resolution. Apply the catalog matrix below. Metadata-artifact pins are independent of survey-data pins |
| Enrichment absence/failure | Apply the approved catalog-based matrix below, replacing the historical physical-existence rule; preserve warning classes where specified | Warning/NA is not successful required-pin evidence. No production private-layout inspection or error-message parsing; unknown catalog state is not clean absence |

Modern request structure, if confirmed at the producer pin: schema `1L`; explicit root flag; parent records with exact path/version ID; declared required component IDs and matching hash/algorithm/schema records; registered physical format; typed semantic schema/values; audit source commits separate from calculation equality. Caller fingerprints are not regenerated from whole-package SHAs. Deferred graph parent pins, failure classification, scheduling, and retained-output currentness remain stamp/engine responsibilities, not new adapter mechanisms.

Orchestration remains in pipdata and rebuild authority remains in stamp. Direct stamp planning/rebuild calls in acceptance fixtures do not authorize a pipload scheduler, engine or second rebuild/currentness authority.

### Historical Access and Approved Catalog Failure Matrix

This approved matrix REPLACES the historical physical-existence/missing-versus-extant compatibility requirement. Historically an absent payload alone did not count as extant layout corruption; now a catalogued pin with missing payload is catalog-present-unreadable and can cause the aggregate abort. Public catalog absence is not physical absence: a missing catalog may yield an empty result and cannot prove there is no orphaned snapshot. Runtime contract verification is still required. No production private-layout reconstruction or message parsing is permitted.

| Case | Required legacy enrichment behavior | Strict sidecar/proof or required-M2 behavior |
|---|---|---|
| Metadata-version column absent or a documented unsaved row has NA | Preserve existing `pip_inv_enrich_no_version_col` warning for absent column and `pip_inv_enrich_missing_meta` summary as applicable; fields remain NA, no read | Required member/pin unavailable; do not certify success or select latest |
| Malformed supplied pin (numeric 0/-1/positive, logical, empty, vector/list, directive string) | `pip_inv_enrich_read_error` warning for affected row, NA result and existing missing-meta summary where applicable; zero artifact reads/mutable resolution for that row | Reject exact-pin request; no fallback |
| Clean warning-free `st_versions()` result with no exact matching row | Catalog-absent: warn `pip_inv_enrich_read_error`, NA, zero artifact reads; do not infer physical absence | Required pin unavailable; no latest fallback |
| Exactly one valid matching catalog row | Public exact-pin load; successful readable rows enrich, preserving naming/expansion/cardinality/no-overwrite behavior | A genuine exact read is required; catalog membership alone is not proof |
| Exact load fails after a valid matching catalog row | Catalog-present-unreadable: warn `pip_inv_enrich_read_error`, NA; includes a catalogued missing payload | Required failed member unavailable |
| Catalog query errors, warns, or returns invalid/duplicate matching rows | Unknown: warn `pip_inv_enrich_read_error`, NA, zero artifact reads; do not downgrade to absence | Unknown availability is not successful pin proof |
| At least one readable row, with any catalog-present-unreadable or unknown rows | Enrich readable successes; failed/unknown rows warn and remain NA; preserve applicable missing-meta summary and row count | Each failed required member remains unavailable |
| No readable row and at least one catalog-present-unreadable or unknown row | After row warnings abort `pip_inv_enrich_layout_error`, even alongside absent/unsaved/invalid rows | Required access fails; no NA-as-success workaround |
| Only clean catalog-absent, unsaved or malformed rows | Warnings/NA as applicable; these alone do not trigger aggregate layout abort | No successful required-pin proof |
| Legacy artifact data readable but its stamp sidecar missing/corrupt | Where the verified producer documents legacy data recovery, permit the data load, including a separately saved metadata artifact's payload; preserve documented producer diagnostics without treating that as verified modern proof | Exact metadata-only/modern proof read fails on missing/corrupt required sidecar; successful legacy data recovery does not certify same-pin semantic proof |
| Exact historical sidecar unavailable while current sidecar exists | No substitution of current metadata for historical access | Strict metadata-only access fails before data loading; current sidecar is not a fallback |

Step 1 verifies the approved public catalog/exact-load mapping, not the superseded physical-existence distinction. A materially different producer contract stops for approval; do not use private paths or messages to repair it. Malformed pins must make zero artifact-reader or mutable-resolver calls. Fixtures use real public saves, never fabricated successful saves or helper/execution receipts.

Fixture-only layout-fault exception: immediately after each public save capture `st_info()`'s `snapshot_dir` and match its saved pin. Before mutation canonicalize and reject escaping/reparse paths; allow corrupt/delete only that captured directory or its captured artifact, `sidecar.json`, `sidecar.qs2`, plus fixture-created `.stamp/catalog.qs2`, all under `S/stores`. No real/production stores, guessed snapshot paths, or fabricated success/receipt objects. This bounded fixture mutation is not permission for production private-layout classification. Runtime guards and before/after immutable-original checks remain pending.

## Implementation Steps

All four steps remain unexecuted. Documentary permissions are now supplied by the direct approval above; none of V1-V6 is satisfied by approval or this setup. R9's document validation is separate from runtime acceptance. The current documentation worker must not execute the following runtime steps.

### Pre-Start Gate: Read-Only, Before Workflow Mutation

The installed `/cg-work` creates lifecycle records before implementation. Its roadmap mutation is explicitly disabled for this task. The 2026-10-23 direct approval supplies the documentary prerequisites below; Python renderer validation of this amended W Plan MUST pass before report/active-state/progress creation. It does not pass runtime V1. The original Plan and lifecycle are not mutation targets.

- An explicit immutable producer-source pin is recorded (candidate `5d1ddebdc926dad9c6ec99c08a65e74baee0da92`), and the exact prospective consumer verification gate has separate direct approval, including commands/resources/outputs and required source/archive/build/library/runtime/dependency/consumer evidence. Verify the pin and approval references read-only; a missing/mutable pin or missing gate approval fails pre-start. Historical clean-at-execution tested-commit proof is not required; inherited results do not pass the prospective gate.
- The user has separately approved the exact worktree/branch/base and named owner/write set, local implementation/API scope, lifecycle paths/fields and safe-gate arrangement. Recheck collisions and concurrent ownership without changing state.
- The pinned-source API contract, catalog/format/sidecar policy, task-specific three-file partial gate and eight exclusions, practical isolation, stamp-only local install, scratch bounds, fixture-fault and isolated Rd generation exceptions have direct approval in `PIPLOAD-M2-PRESTART-20261023`. These replace the earlier operative requirements, not the need for runtime evidence.

Documentary approvals are supplied, not pending requests. If renderer validation fails, stop and report its exact error with no lifecycle/progress writes. If unexpected different content/unowned output or a new deviation appears, stop without overwrite. After validation, create only the named W lifecycle records and two progress fields; no roadmap writes. Step 1 later verifies runtime V1 rather than retroactively authorizing it. No scratch/runtime mutation is part of documentation setup.

## Phase 1: Preconditions and Core Adapter

### 1. Resolve Producer, Ownership, API, and Test-Gate Prerequisites

- **Requirements**: R1, R7, R8, R9
- **Files**: Read-only producer handoff/source at the fixed commit/tree; pipload `DESCRIPTION`, `NAMESPACE`, `R/zzz.R`, `tests/testthat.R`, `tests/testthat/helper.R`, selected tests; inspected project hooks and bounded dependency metadata. W lifecycle paths are approved above.
- **Details**: Reverify approved producer/ownership/API/safety decisions, including catalog mapping and literal format-NULL behavior. Before adapter behavior changes, execute the approved prospective gate and record source/archive/install/library/runtime/dependency/command/native-exit and consumer-content binding. Permit only pinned stamp installation to S/library; missing other dependencies stops. Inspect project hooks/helpers; use controlled startup plus bounded runtime inspection for installed lazy-load dependencies rather than claiming a complete prior hook audit. Control profiles/environment roots/libraries before EVERY R process, including INSTALL, and disable pipfun auto logging before load. Recheck source drift and canonical/reparse cleanup guards. Practical isolation is not OS filesystem/network containment. Unexpected warnings block. No runtime action is executed by this documentation setup.
- **Test Scenarios**: Missing source pin/gate approval, unbound source/archive/build/library chain, mismatched loaded producer, missing consumer working-content identity, unavailable format/dependency, overlapping owner, hook reaching configured data, test-scope widening.
- **Tests**: Pending provenance/runtime/practical-isolation preflight through the approved runner. Document validation is not that preflight or containment proof.
- **Acceptance criteria**: V1 prospectively evidenced before adapter behavior changes, plus explicit decisions for all four preconditions, with source pin and proposed/approved/executed gates distinguished. Missing or mismatched loaded-source/consumer evidence blocks Step 2; historical results and this amendment are not an accepted default.

### 2. Verify Forwarding, Receipts, and Exact-Pin Sidecar Access

- **Requirements**: R2, R3, R5, R6, R7
- **Files**: `R/pip_read-write.R`; `tests/testthat/test-pip_read-write.R`; new `tests/testthat/test-m2-adapter-contracts.R`; corresponding roxygen and `man/pip_read.Rd`, `man/pip_write.Rd`.
- **Details**: Add real-storage contract cases before correction. Verify existing `...` forwarding and invisible return unchanged; leave correct implementation intact. Propose only the approved metadata-only branch using public stamp APIs, with no new export. Verify raw save/unchanged version fields separately from genuine execution receipts produced by stamp rebuilds. Exercise invalid fingerprints/parents/semantic fields through stamp validation, not duplicated validators. Require exact historical pin for metadata-only mode; never catch producer pin failures to retry latest.
- **Test Scenarios**: Complete root and parented request; missing helper proof; semantic metadata and source audit; valid unchanged retained version; request-aware producer errors; genuine retained-output receipt; invalid explicit receipt; old-pin data/metadata after later save; malformed/missing historical pin or sidecar; metadata-only reader not invoking an artifact loader.
- **Tests**: Future focused execution of the two wrapper/adapter files with pinned stamp and disposable aliases, then the approved suite gate. A call spy may verify no data-reader invocation, but cannot replace real persisted round trips.
- **Acceptance criteria**: V2/V3; arguments and actual producer results preserved; exact-pin errors visible; historical metadata/data match the same pin and no data reader runs for sidecar access.

**Phase 1 boundary:** require V1, V2, V3 and V6, including an actual approved phase-boundary suite run against the current Phase 1 tree. Phase 2-only loader/enrichment cases may be added in Phase 2; do not count their absence as a passed V4. No skipped required case, missing receipt/pin proof, or unapproved filtered substitute permits `completed-phases: [1]`.

## Phase 2: Compatibility and Local Evidence

### 3. Correct Loader Format Paths and Public Pinned Enrichment

- **Requirements**: R4, R5, R6, R7
- **Files**: `R/load_aux_data.R`, `R/load_pip_data.R`, `R/pip_inv_enrich.R`; `tests/testthat/test-pip_inv_enrich.R`, `tests/testthat/test-m2-adapter-contracts.R`; `man/load_aux_data.Rd`, `man/load_pip_data.Rd`, `man/pip_inv_enrich.Rd`.
- **Details**: Pass `format = format` in the aux loader. Check extension/non-NULL format agreement on direct and inventory-derived IDs before normalization; conflict means zero reads. Append requested extension only when absent. With format NULL preserve literal path/extension, no sibling search; permit pinned persisted format/documented legacy qs2 default and fail unresolved literals, with no ambiguity-detector promise. Preserve module identity/defaults. Replace enrichment private-layout reads with strict scalar-character validation, public catalog classification and public exact-pin loading under the approved matrix. Convert imitation fixtures to real saves/pins; use only the bounded captured-path fixture-fault exception. Preserve expansion/naming/cardinality/duplicate-ID/no-overwrite semantics. Separate metadata artifacts are not data-free sidecars.
- **Test Scenarios**: Both fst/qs2 siblings coexist: mismatch has zero reads; format NULL preserves literal identity without sibling search. Cover independent historical metadata pins; malformed/directive pins make zero reader/mutable-resolver calls; clean absent catalog, catalog-present missing payload, query error/warning/invalid/duplicate matches, readable successes with failures, and no-readable plus present-failed/unknown abort. Clean absent/unsaved/invalid alone must not aggregate-abort. Test legacy data recovery versus strict sidecars, missing fields, repeated reporting levels and existing columns.
- **Tests**: Real-storage regression cases in the selected files; mock only PIP folder/alias acquisition to scratch, not stamp I/O. Do not initialize a real working release or invoke pipdata deflation. No production fixtures required.
- **Acceptance criteria**: V4; both loader ID paths meet literal-format and zero-read conflict rules; exact data/sidecar pins align. Malformed pins never reach a mutable resolver. Separate metadata artifacts use public catalog/exact-load APIs without production private-layout/message parsing. Every approved matrix row has executed evidence; materially different public behavior stops for approval, not restoration of the historical physical-existence rule. Warning/NA or legacy recovery is not modern proof.

### 4. Run the Approved Gate, Document Contracts, and Close Adapter-Local Evidence

- **Requirements**: R1, R2, R3, R4, R5, R6, R7, R8
- **Files**: The approved W source/test/five-Rd paths and named lifecycle records only. No DESCRIPTION/NAMESPACE/lockfile/config/site/README delta; the approved identical local configuration copy is documentary setup only.
- **Details**: Execute the separately approved gate in a fresh disposable process/copy with verified producer pin, record native exit, failures/warnings/skips, source/build identities and every exclusion. Run compatible API/formal/export and documentation checks. Inspect isolated roxygen deltas and transfer only the five allowed Rd paths; refuse unrelated generator changes. Record local adapter evidence and unresolved integration obligations. Do not record a pass for a skip, static assertion, or unavailable dependency.
- **Test Scenarios**: Clean fresh-process repeat; alias/options/cwd restored on error; every required adapter test actually executes; generator produces unrelated deltas; missing producer/library or unsafe resource path stops gate.
- **Tests**: The named three-file `testthat::test_local` partial gate below replaces the installed `/cg-work` full-suite gate for this task only. API/formal/export checks remain required. For documentation use `roxygen2::roxygenise(package.dir = '<S>/docs/pipload', roclets = 'rd')` in a controlled child and isolated package documentation copy; transfer only the five allowed Rd files to W. No DESCRIPTION/NAMESPACE/lock/config delta. No generator is run during documentation setup.
- **Acceptance criteria**: V5 and all required V1-V5 evidence present. Handoff says adapter-only L-authority/V6 contribution, not completed pipdata-engine V6 or whole M2.

**Phase 2/final boundary:** require V4 plus all final evidence V5, recheck V1-V3/V6 and C1-C6, and execute the approved phase-boundary gate on the complete corrected tree. Do not mark the phase or Plan complete when core adapter evidence is missing. The execution report must distinguish the Plan's local evidence ID V6 from the umbrella's authority-integration V6; identical labels do not equate their scopes.

## Testing Strategy

### Read-Only Safety Findings

`tests/testthat.R` loads testthat and pipload before `test_check()`. `helper.R:3-7` checks `PIP_ROOT_DIR/_aux` when called; it is not a containment mechanism. `R/zzz.R:1-12` changes package options on load and later initializes internal naming patterns. Dependency initialization and inherited stamp/pipfun roots require review at actual runtime source pins; they have not been certified here.

`test-pip_inventory.R:1-16` uses configured PIP_ROOT_DIR, scans COL data and invokes inventory update. `test-pip_load_aux.R:9-18` contains a hard-coded shared UNC path. `test-load_pip_deflated_data.R:195-221` can look up/setup a real release and explicitly leaves aliases in-session. Those make the normal configured full suite unsuitable for this task.

Selected wrapper tests create fixed-name temp aliases and delete their directories, with options setup at file scope (`test-pip_read-write.R:9-40,46-108`). Those names and delayed cleanup can collide/leak; use a unique process-start temp subtree and failure-safe per-test teardown. Selected enrichment fixtures use withr tempdirs but currently fabricate private storage paths. Automatic helpers still load even when tests are filtered. Dependency hooks and full failure cleanup remain unresolved safety requirements, not established by reading these files.

### Approved Task-Specific Partial Gate, NOT Executed

Approved future R expression, working directory the approved disposable package source copy; controlled launch and `pipfun.log.auto = FALSE` before package loading are mandatory:

```text
Rscript --vanilla -e "Sys.setenv(NOT_CRAN='true'); testthat::test_local('.', filter='^(pip_read-write|pip_inv_enrich|m2-adapter-contracts)$', reporter='summary', stop_on_failure=TRUE, stop_on_warning=TRUE)"
```

This is an explicitly approved **partial-suite substitute**, not a full suite or safety certification. It replaces `/cg-work`'s full-suite/filtered-run prohibition for this task's step recovery, Phase 1 and Phase 2 boundaries and final gate only. Keep `stop_on_failure = TRUE` and `stop_on_warning = TRUE`; unexpected warnings block and required cases cannot skip. Allow at most two fix attempts per step, without weakening assertions except for the exact approved interface/policy changes. Persistent failure or missing required evidence blocks phase/completion. No R command is run during this setup.

Automatic routed reviews are required after Phase 1 and Phase 2, covering the current adapter tree including unstaged and untracked allowed source/test/docs changes; no staging. Final verification uses the current adapter fixed-review report only. If none exists, record final fixed-review verification as not applicable; do NOT fall back to an unrelated historical review. Reviews, gates and any final not-applicable determination are pending, not performed here.

Selected files: `test-pip_read-write.R`, `test-pip_inv_enrich.R`, and new `test-m2-adapter-contracts.R`. Inspect project helper/hooks and use the approved controlled startup/bounded runtime inspection for dependencies. Exact eight exclusions remain:

- `test-load_pip_deflated_data.R`: convenience guard/dispatch/deflation and real release integration.
- `test-pip_class.R`: package class behavior.
- `test-pip_create_vintage.R`: legacy vintage creation.
- `test-pip_find_data.R`: legacy configured-storage lookup.
- `test-pip_inventory.R`: inventory scanning/update.
- `test-pip_load_aux.R`: legacy auxiliary loading/deprecation and shared-path cases.
- `test-pip_load_data.R`: legacy microdata loading.
- `test-verbose-arg.R`: broad verbosity behavior.

Lost coverage is all of the behavior listed above. The new selected adapter tests must still explicitly cover required current-loader fst/qs2/version/verbosity forwarding where relevant. Neither that replacement coverage nor the exclusions waive omitted compatibility debt, full-suite obligations in later approved work, engine V6, or core M2 T1-T12.

Approved scratch S and its ten subtrees are enumerated in the write set. Verify parent/canonical/reparse guards and fixed allowlists before future creation/mutation/cleanup. Set temp/home/profile/environment roots and exact library controls before every R child, including INSTALL; prevent fallback to another stamp and disable pipfun auto logging before load. Do not copy repository/test `.stamp`, runtime logs, profiles, credentials or production data into fixtures. Only the pinned stamp install exception applies; no other dependency installation or network fetch. Scratch is not created by this documentation task.

**Practical isolation is explicitly approved, NOT OS filesystem/network containment.** Filtering, `--vanilla`, environment controls and disposable paths do not enforce resource access denial. Inspected project hooks, controlled startup and bounded runtime inspection replace the complete prior installed-lazy-load-dependency hook audit requirement; residual risks are accepted as this approach's limits, not proof of safety. No full-suite safety claim, test or runtime preflight has run here.

## Documentation Checklist

- Preserve existing positional arguments/defaults and document the separately approved metadata-only signature/return/error behavior.
- Explain exact immutable pin versus legacy latest/relative selectors; document no fallback on a requested historical pin.
- Distinguish artifact sidecars, separately saved metadata artifacts, raw unchanged saves and stamp-owned execution receipts.
- Correct the misplaced `code` documentation sentence in `R/pip_read-write.R:124-125` without changing behavior.
- Update enrichment docs to public exact-pin loading, accepted pin types, failure-matrix warning/NA/abort semantics and legacy-data-versus-strict-sidecar distinction; remove unverified private-layout timing claims.
- Generate/review only `man/pip_read.Rd`, `man/pip_write.Rd`, `man/load_aux_data.Rd`, `man/load_pip_data.Rd`, `man/pip_inv_enrich.Rd` after exact runtime/write approval. No NAMESPACE delta is expected.

## Risks & Mitigations

| Risk | Impact | Mitigation |
|---|---|---|
| Immutable source/loaded-producer binding absent or APIs differ | Wrong adapter contract or false tested dependency | Require the explicit source pin and approved prospective consumer source/archive/build/library evidence before behavior changes; preserve historical gaps without treating content as a historical clean tested commit |
| Shared dirty PROD checkout and concurrent work | Disturbance of production/concurrent work | Use approved W/owner only, leave original unchanged, stop on conflicting unexpected output; no branch/ref operations |
| Test helpers/hooks/configuration escape scratch | Shared-data reads, writes, or cleanup | Approved practical isolation: inspected project hooks, controlled startup and bounded inspection; no OS containment or complete prior lazy-load hook-audit claim |
| Public pinned enrichment is slower than private path | Bulk inventory latency regression | Document tradeoff; keep simple public access first; assess bounded fixtures later without promising historical speedups |
| Confusion between sidecar and separate metadata artifact | Historical data paired with wrong metadata | Explicit artifact/pin tuples and independent metadata-artifact fixture tests |
| Raw unchanged save mistaken for builder success | False currentness or missing provenance | Preserve results verbatim; obtain genuine proof from stamp, never create adapter authority |
| API/dependency-floor compatibility unsettled | Callers break or old stamp appears supported | Preserve defaults, approve exact API, verify tested runtime; stop for any required dependency-scope expansion |

## Out of Scope

No stamp/pipsystem repository writes; no engine, manifest reconciliation, Force/failure scheduling, fingerprint discovery, R1 row selectivity, survey selection, mean/deflation implementation, release registration, API ingestion, retention policy, SMB/multiwriter guarantees, production equivalence, publication, Git staging/commit/push/merge/ref changes, pipelines/API calls or shipping configuration changes. No dependency installation except the future pinned-stamp-only S/library exception; no network fetch. Roadmap changes and derived HTML remain prohibited. Historical capture-only lifecycle prohibitions are superseded by the exact W report/state/two-field approval; original Plan/lifecycle remain untouched. This worker executes documentation setup only, not `/cg-work`'s runtime loop.

## Approved Worktree and Lifecycle Setup

Historical proposal, retained for provenance only: the parent has now created this native worktree under the direct 2026-10-23 approval. Do not rerun this command or change original PROD/ref state:

```powershell
git worktree add -b feat/m2-stamp-adapter "E:/PovcalNet/01.personal/wb384996/PIP/pipload-m2-stamp-adapter" ff9a81e386a09fb2531c154f63fd2b91521313c6
```

Verify W branch/base and preserve unexpected content without overwrite. A linked worktree shares Git administration and is not complete resource isolation. No stashing, switching, cleanup, ref changes or new managed session is authorized in setup. This Plan copy and local configuration copy are explicitly approved; retain the identical tracked charter without rewriting. Do not change ignore rules.

After renderer validation passes, create W-relative `.cg-docs/work-reports/2026-10-23-m2-pipload-stamp-adapter.md`, following the original `.kilo/shared/goal-execution.contract.md` report sections. Create no earlier-date report or suffix substitute. Unexpected existing unowned output stops without overwrite. On an authorized later resume preserve history.

Then add only W-relative `execution-report` and `current-phase: 1` to this Plan. Create W `.cg-docs/active-state/current.json` using `compound-gpid-active-state-v1`, workflow `/cg-work`, status `active`, branch/Plan/report references, currentPhase 1, V1-V6 pending evidence and the exact PowerShell next command `& 'C:/Users/wb384996/AppData/Local/Temp/2/kilo/m2-pipload-stamp-adapter/runner/run.ps1' -Stage preflight`. The runner is not yet created; do not claim it ran. Required parents for these named files are approved. No `completed-phases`, completed date or completed status is set. No roadmap registration/status update: this sub-work cannot complete the parent feature; skip installed roadmap mutation steps entirely.

## Completion Contract

### Outcome

Pipload forwards approved stamp requests and receipts without owning versions, hashes, parents, or currentness. Historical reads use the requested exact pins, preserve fst/qs2 compatibility, and report invalid or unavailable pins without latest-version fallback.

### Verification Surface

| ID | Phase | Evidence Required | Command/Artifact | Required |
|----|-------|-------------------|------------------|----------|
| V1 | 1 | Pre-Start Gate approvals, immutable producer-source pin and prospective consumer proof that the loaded producer matches it before adapter behavior changes, with compatible runtime and approved safety preflight | Source/archive/build/library binding, runtime/dependency and consumer-content identities, exact commands/results/native exits in separately approved prospective gate output | yes |
| V2 | 1 | Existing forwarding preserves parents, requested fingerprints, semantic metadata, save/unchanged results and genuine receipt references | Real-storage `test-m2-adapter-contracts.R` cases | yes |
| V3 | 1 | Old-pin data/sidecar agree; invalid/unavailable pins fail without fallback; metadata-only access invokes no artifact reader | Exact-pin integration and reader-invocation assertions | yes |
| V4 | 2 | fst/qs2 loaders and separately pinned metadata-artifact enrichment remain compatible | Wrapper/enrichment tests and new adapter regressions | yes |
| V5 | final | Approved three-file partial gate on complete adapter tree passes with actual exits/skips/eight exclusions; API/docs/dependency direction, phase reviews and earlier evidence remain valid | Runtime output, isolated five-Rd checks, Phase 2 auto review including unstaged/untracked, local report; final fixed-review verification only if a current adapter report exists, otherwise not applicable with no unrelated fallback | yes |
| V6 | 1 | Approved three-file Phase 1 partial gate executes required then-existing wrapper/sidecar cases without required skips; Phase 1 auto review includes unstaged/untracked adapter content | Fresh-process output, exact exclusions/lost coverage, review and evidence inventory | yes |

Phase integers bind evidence to the installed phase-completion gate; `final` binds whole-Plan completion. Recheck all required rows before final completion even if a phase was previously recorded. V6 here is solely a local phase-boundary gate, not the umbrella's engine authority V6. No local phase depends on a future engine/mean/release implementation. Planning document validation is separate from V1-V6 and cannot mark them passed.

### Constraints

| ID | Constraint | Check |
|----|------------|-------|
| C1 | Stamp alone owns version/hash/parent/currentness decisions | Source/API review plus argument/result preservation assertions |
| C2 | Original historical snapshot data, metadata and parents stay immutable; only approved disposable fixture fault targets may mutate | Real before/after original-pin comparisons; captured st_info pin/path and canonical/reparse guards for S/stores fixture exceptions |
| C3 | No hard dependency cycle or new scheduler | DESCRIPTION/NAMESPACE and call-path inspection |
| C4 | Tests do not use normal/shared data | Approved resource/hook/helper/cleanup preflight before tests |
| C5 | Legacy defaults preserved; raw saves do not invent execution proof | Compatibility and receipt assertions |
| C6 | Local adapter evidence is not complete engine V6 or whole M2 | Explicit evidence scope in local and downstream handoffs |

### Boundaries

- Approved execution scope: only the exact W source/test/five-Rd paths, bounded S subtrees and named W lifecycle fields/paths above; runtime action must first satisfy the approved preflight/V1 order.
- Current documentation worker: retain charter, copy local config/Plan, make targeted authorized amendments, validate with Python only, then create report/state and two Plan pointers. No runtime operation or phase completion.
- Out of scope: original-root/Plan/lifecycle, roadmap and cross-repository writes, staging/ref changes, all production operations and expansions listed above. No R/tests/install/generator in this setup.

### Iteration Policy

1. Use the supplied 2026-10-23 documentary approvals and fixed pin/owner/API/safety scope; validate the amended W Plan before named W lifecycle/progress writes. Historical capture-only clauses are superseded in this copy. Step 1 runtime V1 remains mandatory before adapter behavior changes.
2. Test existing forwarding first and preserve correct code; implement only corrections justified by regression evidence.
3. Keep real storage/pinned metadata acceptance distinct from mocked lookup/argument checks.
4. Under `ask`, pause before changing any API, dependency, write set, lifecycle scope, test substitute, safety approach or producer contract.
5. Record actual exits/results and exclusions. Missing required local evidence blocks completion; no static inspection or whole-M2 promise substitutes for it.
6. At most two fix attempts per step; keep required tests unskipped and failure/warning stops enabled. Run the approved partial gate and automatic current-tree review at each phase boundary, including unstaged/untracked changes without staging. Final fixed-review verification is not applicable if no current adapter fixed-review report exists; never use an unrelated fallback.

### Blocked-Stop Conditions

- Immutable producer-source pin, prospective consumer-gate approval, ownership, API, lifecycle or safe-gate approval is unavailable: stop at the Pre-Start Gate before lifecycle/progress/roadmap/scratch mutation.
- Prospective V1 evidence is missing, fails or cannot bind the actually loaded producer/source/archive/build/library/runtime/dependencies and consumer content: stop before adapter behavior changes; do not substitute historical results or another producer.
- Producer contracts differ materially from the approved local Plan, or inspected source drifts/conflicts with another writer.
- Safe test access, cleanup or dependency-hook behavior is unresolved; private/shared/production access would be needed.
- Required evidence fails or skips; a proposed substitute has not been explicitly approved.
- Completion requires an unapproved write/output, dependency installation beyond pinned stamp in S/library, shipping configuration change or protected boundary crossing.
- Future execution cannot durably record its separately authorized report, or a required deviation lacks approval under `ask`.

## Gaps

- Historical gap retained: exact clean-at-execution tested stamp commit remains UNKNOWN; earlier uncommitted-manifest/historical result limitations are not closed or relabeled. Under the direct 2026-10-22 amendment this is not itself a mandatory prospective prerequisite. Candidate immutable source is `5d1ddebdc926dad9c6ec99c08a65e74baee0da92`, not latest HEAD/package version/CRAN or a retroactively clean tested commit.
- **Runtime-blocking before behavior changes:** V1 source/archive/install/library/runtime/dependency/native-exit and consumer-content binding is approved but not executed. Pin/approval alone satisfies no runtime gate.
- Documentary owner, W branch/base, lifecycle scope, API changes, partial gate/exclusions, practical-isolation and bounded install/docs/fixture exceptions are supplied by direct approval, not outstanding permission requests. Runtime source drift, actual worker conflicts and guard effectiveness are not certified by setup.
- Approved metadata-only, literal format-NULL and catalog-classification contracts still need prospective tests. Historical physical-existence and ambiguity-detector requirements are superseded, not new blockers to restore. A material difference from the approved public contract still stops work.
- No safe full suite is claimed. The approved three-file partial substitute loses the eight listed areas of coverage. Practical isolation does not enforce OS filesystem/network containment; runtime startup/dependency and bounded-cleanup evidence remains pending.
- Dependencies actually tested in this session: NONE. All R/package tests, runtime probes, install/build/check/docs generation, pipelines/API calls, numerical equivalence, storage safety, SMB/multiwriter and full M2 integration were not run.
- Installed R and dependency versions/locations, actual producer-loaded SHA binding, complete release/member schemas and bulk performance impact are UNKNOWN.
- The existing stamp floor in DESCRIPTION does not establish modern API support; shipping dependency-policy changes, if needed, require exact additional approval.
- Adapter-local evidence will cover only a contribution to L-authority/V6. Pipdata authority integration and complete M2 T1-T12 remain later work and are not waived by exclusions or local checks.

## Historical Planning Validation and Handoff

The following dated capture/review record is historical only, including its permission prohibitions, unresolved-approval statements, root/session inventory and recommended next actions. It does not override the 2026-10-23 execution approval or authorize writes to the original. Final execution evidence and outcomes are recorded in the W report/state; the historical pending statements below are not current status.

### Plan Review Revision: 2026-10-21

The user requested `/cg-plan-review`, correction of all findings in this Plan and no `/cg-work` start. All findings were selected for correction by that direct request; none was accepted as risk or deferred. The read-only `cg-plan-critic` read the complete original 312-line Plan and checked relevant pipload/stamp source/test assumptions. The parent separately audited installed workflow/lifecycle contracts. The critic then read the complete corrected 348-line Plan and rechecked all five corrections, returning no residual/new significant P1, P2 or P3 issues. This closing review log and handoff synchronization were added afterward; no implementation contract changed in that synchronization.

| Finding | Severity | Status | Plan correction confirmed by re-review |
|---|---|---|---|
| P1.1 | P1 | Closed | Read-only Pre-Start Gate precedes every workflow mutation; exact future lifecycle paths/date/collisions/ownership/permissions and parent-feature roadmap boundary are explicit |
| P2.1 | P2 | Closed | Validate original extension/format agreement on direct and inventory-derived ID paths; explicit NULL behavior and zero-read mismatch acceptance |
| P2.2 | P2 | Closed | Exact scalar character enrichment pins without coercion; reject numeric/logical/list/directive inputs before readers/mutable resolvers |
| P2.3 | P2 | Closed | Explicit legacy failure matrix/condition mapping, real regression cases and strict-sidecar versus legacy-data distinction; block on an unrepresentable public compatibility contract |
| P2.4 | P2 | Closed | Required evidence assigned to Phase 1, Phase 2 and final completion, with actual approved phase-boundary gates |

**Review outcome:** 1 P1 / 4 P2 / 0 P3 findings, all five closed in the Plan; zero accepted or deferred. Structural review readiness is not implementation authorization/readiness. Exact tested producer commit remains UNKNOWN, and all ownership/API/compatibility/safe-gate/lifecycle prerequisites remain unsatisfied until their specified evidence and separate approvals exist. Document validation/readback and final changed-file results must be reported from actual operations in the response. No separate review report, test, execution report, active-state record, roadmap write or implementation phase was created or started by this review.

Historical capture validation instructions prohibited reports at that time. Current documentary gate: after targeted amendments, read back this W copy and run `C:/Users/wb384996/.compound-gpid/bin/cg-render-artifact.cmd --validate-only <absolute-W-Plan> --root <W>` with `PYTHONDONTWRITEBYTECODE=1`. The wrapper routes to Python `scripts/render_artifact.py`; validate-only returns before publication. No HTML or validation helper files. If validation fails, preserve the Plan, report exact error/native exit and create no lifecycle/progress. If it passes, the exact approved W report/state/two-field setup may proceed, without claiming V1-V6 passes.

Expected but unauthorized derived-view path is `.cg-docs/views/plans/2026-10-20-m2-pipload-stamp-adapter.html`. No view is required or to be created for this capture. Recovery within current permission is the same `--validate-only` command; explicit `cg-render-artifact <source>` would publish a derived output and therefore needs additional approval. Actual post-save validation/readback results belong in the response, not a subsequent unauthorized Plan progress update.

| Standard worker-handoff field | Record |
|---|---|
| Feature/task ID | `m2-pipload-adapter-plan-2026-10-20`; `create-engine-skeleton`, pipload adapter sub-work set; milestone `m2-walking-skeleton` |
| Repository, worktree, session ID | pipload; active root above; existing checkout; native session UNKNOWN/optional; proposed worktree not created |
| Branch, base SHA, current SHA | `PROD`; starting/proposed base and pre-save HEAD `ff9a81e386a09fb2531c154f63fd2b91521313c6`; final refresh in response |
| Approved scope, Plan, completed phase | Original capture/review plus direct 2026-10-22 bounded producer acceptance-rule amendment and assigned central reports; no verification run or implementation phase approved/executed |
| Worker status | All five Plan review findings closed and rechecked; structurally ready conditional work plan, implementation BLOCKED by producer/ownership/API/safe-gate gaps; actual document result in response |
| Changed files | This Plan only by this worker; preserve pre-existing `.gitignore`, `.compound-gpid/`, `.github/skills/`, `sessionInfoLog` |
| Executed checks and evidence paths | Read-only Git root/default branch/HEAD/status/worktree/ref/history/source-diff checks; target directory and ACL inspection; source/design/test/helper/renderer reads. Actual save/readback/validation results in response |
| Dependency versions/SHAs actually tested | NONE; historical clean tested commit UNKNOWN; candidate immutable source 5d1ddebdc926dad9c6ec99c08a65e74baee0da92 is not prospective loaded/tested evidence |
| Checks not run | All R/package/runtime/storage-safety/build/check/generation/pipeline/API/production/integration tests; no remote freshness or worker-liveness certification |
| Remaining blockers/required decisions | Full Gaps section; separately approved prospective pinned-source consumer verification; local ownership/worktree/lifecycle; API and safe-gate decisions |
| Commit and PR | None; no staging/commit/push/merge/branch/worktree operation |
| Recommended next action | Owner resolves exact Pre-Start Gate approvals and separately authorizes the prospective pinned-source consumer gate before adapter behavior changes; this amendment does not start `/cg-work` |
| Inventory limits | Authorized source/document inspection and local Git/ACL observations only; no private session/configuration, runtime catalog, production data or complete concurrency inventory |
