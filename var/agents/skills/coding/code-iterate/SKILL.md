---
name: code-iterate
description: Iteratively find and fix issues until no new actionable findings remain. Use when asked to run repeated review-and-fix passes on a diff or target scope.
---

Run a convergent fix loop: find issues, fix them, verify, and repeat until clean.

## Mode Selection

- **Default** (no skill specified): Perform review and cleanup iterations using the lenses from `code-review` and `code-cleanup`.
- **Specific**: If a skill or instruction is specified, follow that target instead.

## Process

### Step 1 - Identify Scope

- Inspect changed files with `jj diff -s`, or restrict scope with `jj diff -- path`.
- Focus on any user-specified paths.
- Create a fresh empty commit with `jj new` as the safety baseline so iteration edits stay easy to inspect or discard.
- Read the `code-check` skill, detect test/lint commands, and run a baseline check so pre-existing failures are not mistaken for new regressions.

### Step 2 - Iteration Loop

Run passes continuously without pausing between iterations to ask whether to continue, because the user already requested a convergent loop. Stop early only on a convergence condition, a guardrail limit, a destructive or security-sensitive action, or an ambiguous product/API decision.

#### 1. Find issues

- If a specific skill is provided, apply its lenses; otherwise read and apply the `code-review` and `code-cleanup` lenses.

#### 2. Filter findings

- **Verify**: Double-check each finding against the surrounding code, callers, and real invariants before classifying it; drop speculative or invented problems that cannot occur in practice so the loop never churns on false positives.
- **Deduplicate**: Drop issues already addressed or deferred in a prior iteration.
- **Classify**: critical/high (must fix), medium (should fix), low/speculative (defer).
- **Partition report-only findings**: Defer cross-boundary implicit state machines (changes to public types, serialized formats, or multiple modules) and non-trivial dependency replacements (transitive-only chains, broad feature-flag changes, or lockfile updates needing network access) directly to Remaining Items with a `code-plan` handoff instead of attempting them inside the loop, because multi-module redesigns break convergence and expand diffs beyond safe iteration boundaries. Fix only local private state machines and trivial offline-testable direct dependency removals in place.
- **Exit**: If no new actionable findings remain, exit the loop.

Example (fix in loop vs. defer to `code-plan`):

- Fix in iteration pass: Replace private `isOpen` and `isClosing` booleans inside one component with a local enum, or remove an in-scope direct `ms` import replaced by a 10-line helper when tests and lockfile update cleanly offline.
- Defer to Remaining Items (`code-plan`): Refactoring a persisted `Order` state machine spanning 4 modules, or replacing `tiny-retry -> 7 transitive packages` when callers span outside the target scope or lockfile resolution needs network access.

#### 3. Fix

Apply a worker lens to fix {findings list} in {files}:

- Read files before editing; keep diffs minimal, idiomatic, and behavior-preserving.
- Apply minimal targeted changes; do not refactor beyond what resolves each finding so each pass stays safe to review and does not introduce new issues.
- If a fix fails twice, stop and report because repeated failures mean the change is not safe or isolated.

#### 4. Verify

- Run the most specific applicable test/lint commands fresh after the pass's edits with bounded timeouts and read the full output and exit code before committing because unverified passes compound regressions across iterations.
- If regressions appear, resolve them before advancing to the next iteration.

#### 5. Commit

- Create an ephemeral commit named `"Iteration <n>: <desc>"` so each pass can be reviewed and squashed cleanly by the user.

### Step 3 - Production Audit

- If production readiness is requested, apply an auditor lens to audit {files} for production readiness:
  - Correctness, security, data loss, migration hazards, rollback safety, and contract compatibility.
  - Flag only material risk because this is a final gate, not an iterative style review.

### Step 4 - Verification

- Run comprehensive project checks (test, lint, format) fresh after the final pass and read their full output because narrow per-pass checks can miss cross-file regressions or formatting drift.
- Confirm the diff against the safety baseline is coherent with no unintended changes.

### Step 5 - Report

- **Scope**: Target files and mode of operation.
- **Iterations**: Total iterations run, with a brief findings summary (found, fixed, deferred) per pass.
- **Final Verification**: Exact commands run and observed results.
- **Convergence Status**: Reason the loop stopped (clean run, max iterations, or progress stalled).
- **Auditor Findings**: Production audit results (if requested).
- **Remaining Items**: Deferred findings needing manual review, product decisions, or a `code-plan` handoff (including any cross-boundary implicit state machines and replaceable direct or transitive dependency chains surfaced by `code-cleanup` or `code-review`).

## Convergence Rules

Stop the iteration loop when:

- **No actionable findings**: All remaining issues are deferred or speculative.
- **No changes**: An iteration pass makes no modifications to the code.
- **Limit reached**: The maximum iteration count is reached (default is 5, unless overridden by the user).
- **Divergence**: The list of findings grows rather than shrinks, indicating that fixes are introducing new issues.

## Guardrails

- Preserve public behavior, API signatures, and test outcomes because iterative cleanup must stay safe to review and squash.
- Each iteration must yield fewer or equal new findings than the previous pass because growing findings signal the loop is diverging instead of converging.
- Apply strictly targeted fixes; no broad refactoring and no edits outside the defined target scope so diffs stay reviewable and free of unrelated regressions.
- Do not chain-invoke other skills as black boxes; read `code-review` and `code-cleanup` and apply their lenses so the loop keeps direct control over convergence and commits. Only `code-check` may be read for command detection.
