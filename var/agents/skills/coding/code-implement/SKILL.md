---
name: code-implement
description: Execute a multi-step implementation plan step by step with Jujutsu change isolation, right-sized subagents, fresh per-step verification, and interface/edge-case compliance checks. Use after `code-plan` or whenever implementing a concrete multi-step plan.
---

Execute an implementation plan cleanly from start to finish: validate assumptions upfront, deliver one verified step at a time, keep changes isolated per step, and verify the integrated result fresh before finishing.

## Prerequisites

- Read `jujutsu` when `jj root` succeeds so each step is isolated in clean local commits without triggering unsafe history rewrites.
- Read `code-check` to detect exact project test, lint, and format commands.
- When delegating steps to subagents on a harness that supports choosing models or reasoning effort, read `model-selection` once at the start of the session to right-size models for each step type.

## Process

### Step 1 - Validate the Plan Against the Codebase

Read the entire plan before editing any file because stale paths or mismatched interfaces waste work across downstream steps:

- Inspect `jj status` (or `git status --short`) so you do not clobber uncommitted changes. Record the starting base revision (`jj log -r @- --no-graph -T change_id` or `git rev-parse HEAD`) for final diff review.
- Verify that files, symbols, signatures, and `Interfaces` (`Consumes` / `Produces`) named in the plan exist and match the current codebase.
- If a plan assumption is contradicted by the live codebase, or a requirement is ambiguous, stop and clarify with the user before writing code rather than improvising silently because silent improvisation invalidates the approved plan and compounds drift.

### Step 2 - Establish Baseline and Execution Waves

- Run the relevant baseline checks from `code-check` so pre-existing failures are distinguished from regressions introduced during implementation.
- Partition plan steps into execution waves:
  - Keep dependent steps strictly sequential so each step builds on verified outputs from the previous step.
  - Fan out independent steps in parallel only when their file/directory ownership is strictly disjoint so parallel workers never overwrite each other.
- When spawning subagents with model selection available, right-size each dispatch via `model-selection` so cost and latency match step difficulty without underpowering hard judgment calls: fast Pareto fit for mechanical edits or check triage, balanced fit for bounded step implementation, and top capability for tricky cross-module steps or final unbiased review.

### Step 3 - Execute Step by Step

For each step (or disjoint parallel wave):

1. **Brief tightly (when delegating)**: Pass the exact step text, target file paths, `Interfaces` contract (`Consumes`/`Produces`), pinned `Review Focus` edge cases for that step, and exact verification command so subagents stay grounded without drifting or re-reading the whole repository.
2. **Implement deeply and strictly within scope**: Go deep and thorough on the step's actual logic, invariants, and pinned edge cases, not wide. Make minimal, idiomatic edits satisfying the step; do not widen into unrelated files, adjacent refactors, or defensive code for invented problems that cannot occur in practice because scope creep and speculative guards introduce regressions and obscure the diff.
3. **Verify fresh**: Run the step's verification command(s) fresh after edits with bounded timeouts and read the full output and exit code because prior runs and assumptions hide regressions. Confirm any new regression/behavior tests actually exercise the new behavior.
4. **Check interface compliance**: Confirm exported names, signatures, types, and behavior match the plan's `Interfaces` so later steps do not drift.
5. **Checkpoint locally**: Commit the completed step (`jj commit -m "<step summary>"` or `git commit` when requested) so every verified step has a clean rollback boundary and `@` stays empty for the next step.

### Step 4 - Final Integration Verification and Review

- Run full relevant project checks (test, lint, format) fresh after the final step and read the full output and exit code because per-step checks can miss cross-step integration regressions.
- Inspect the aggregate diff against the starting base (`jj diff --stat --from <base>`) and verify every requirement and `Review Focus` edge case from the plan is covered so missing requirements or unintended side effects are caught before handoff.
- For multi-file or high-risk plans, delegate an unbiased final review to a fresh read-only subagent following `code-review` (pass only the aggregate diff and the plan, never session history, and prefer a top-capability model from a different family when available) so an independent reviewer catches blind spots without confirmation bias. Double-check every reported finding against the actual code before editing so you fix real defects rather than false positives, then re-verify fresh.

### Step 5 - Report

Report to the user:

1. **Completed Steps**: Each step with its local revision/commit ID and changed files.
2. **Deviations**: Any justified departure from the plan (or "None").
3. **Verification**: Exact final commands run and observed pass/fail counts and exit codes.
4. **Review & Follow-Ups**: Any findings resolved or deferred, plus natural next step (`code-review`, `code-commit`, or `code-pr`).

## Guardrails

- Stop and consult the user if a plan step's assumptions break, requires an unplanned API/schema/dependency change, or hits a security/destructive boundary because silent improvisation invalidates the approved plan.
- If a fix for a failing step fails twice, stop and switch to root-cause diagnosis (`code-debug`) or ask the user rather than thrashing because repeated retries indicate a broken assumption rather than a typo.
- Never claim a step or final check passes without running the command fresh after the last edit and reading its full output because stale runs hide regressions introduced by later edits.
- Never run parallel writers with overlapping file ownership because concurrent edits overwrite each other and corrupt working-copy state.
- Never push, create unsolicited bookmarks, or rewrite shared history while executing a plan because remote and history mutations are visible to others and require explicit approval.
