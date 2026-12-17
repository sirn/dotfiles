---
name: code-debug
description: Debug runtime errors, bugs, flaky tests, and unexpected behavior through root-cause investigation before proposing fixes. Use when troubleshooting a bug, crash, race condition, or unexpected symptom. For routine test/lint/format check-command failures, use `code-check` instead.
---

Find the root cause before changing code. Symptom-level patches mask underlying defects and create regressions, so complete root-cause investigation before proposing or applying any fix.

## Process

### Step 1 - Investigate Root Cause

Complete investigation before proposing any fix because guessing early wastes turns and leaves the real defect intact:

- **Read errors completely**: Read the full error message, stack trace, exit code, and surrounding logs rather than skimming, because earlier lines often name the true origin.
- **Reproduce reliably**: Confirm the exact trigger, inputs, and environment so fixes can be verified reliably. If the failure is not reproducible yet, gather more evidence instead of guessing.
- **Check recent changes**: Inspect working-copy and recent history (`jj diff -s`, `jj log -n 10`) plus recent config, dependency, or environment changes because regressions most often trace back to recent diffs or environment drift.
- **Instrument multi-component boundaries**: When a failure spans multiple layers (for example CI -> build -> runtime, or client -> API -> database), log inputs, outputs, and config at each boundary in one pass to pinpoint which boundary breaks before editing code.
- **Trace bad values backward**: When an error surfaces deep in a call stack, trace Symptom -> Immediate cause -> Caller chain -> Original trigger so you fix the source rather than adding downstream workarounds.

### Step 2 - Analyze Patterns & Research

- **Compare against working code**: Locate a similar working path in the codebase and list every difference between working and broken behavior, including config, environment, and assumptions. Read the full reference path rather than skimming because small differences often carry the bug.
- **Research external behavior**: Apply a researcher lens when the bug involves libraries, runtimes, or protocols:
  - Prefer official documentation and issue trackers over blog posts, and cite sources with URLs because official sources match actual version behavior.
  - Separate confirmed facts from plausible interpretations and note version requirements.

### Step 3 - Form and Test One Hypothesis

- State one specific hypothesis ("X causes Y because Z") so the evidence can falsify it cleanly.
- Test one variable at a time with the smallest possible probe or change; bundling multiple edits hides which change mattered and risks introducing new bugs.
- If the hypothesis fails, revert the probe and form a new hypothesis from the observed evidence instead of layering another change on top because stacked failed edits obscure the true state and compound bugs.

### Step 4 - Apply Root-Cause Fix & Verify

- Write a minimal failing reproduction or regression test before applying the fix whenever the behavior is testable, because watching the test fail confirms it actually exercises the bug.
- Apply a single minimal fix at the root cause without bundled refactoring so the diff stays easy to verify and revert.
- Remove any temporary diagnostic instrumentation added during investigation so debug noise does not leak into the diff.
- Run the relevant verification command(s) fresh after the final edit (consult `code-check` for command detection when needed) and read the full output and exit code to confirm both the reproduction passes and existing checks stay green, because prior runs and assumptions hide regressions.

### Step 5 - Report

Report to the user:

1. **Root Cause**: What broke and where it originates (`file:line`).
2. **Evidence**: Reproduction output, boundary findings, or doc references.
3. **Fix**: The minimal root-cause change applied (or proposed, if analysis-only), plus any boundary guards added.
4. **Verification**: Exact commands run and their observed results.

## Targeted Debugging Techniques

Apply these when the failure matches the pattern:

- **Stack-trace instrumentation**: When static reading cannot trace a deep call chain, log a stack trace, inputs, `cwd`, and key environment variables directly to `stderr` right before the failing operation (not through an application logger that tests may suppress), run the failing command once, and trace the caller chain to the origin.
- **Test-pollution bisection**: When an artifact, global mutation, or failure appears only during a full suite run, run test files individually or bisect them (binary search over the test list) to identify the first polluting test instead of guessing.
- **Defense-in-depth after a root-cause fix**: After fixing the original trigger of an invalid-data bug, add invariant checks at the boundaries the bad value crossed (entry point validation, domain invariant, or test-environment guard such as refusing destructive operations outside a temp directory) so alternate callers or mocks cannot reintroduce the bug. Scope these checks to real failure boundaries rather than speculative defensive noise.
- **Condition-based waiting for flaky async/timing bugs**: Replace arbitrary `sleep` or `setTimeout` guesses with bounded polling for the actual state, event, or file condition (with a clear timeout error). Use a fixed delay only when testing actual timing behavior (such as debounce or throttle intervals), after first waiting for the triggering condition, and document why.
- **Truly environmental or external failures**: Only after ruling out code defects, document what was investigated and add explicit timeout, retry, or contextual error handling plus diagnostics.

## Guardrails

- Do not propose or apply fixes before completing root-cause investigation because symptom patches fail under adjacent inputs.
- Stop and return to Step 1 if you catch yourself rationalizing a "quick fix for now", bundling multiple untested tweaks, skipping the reproduction test, or guessing without evidence because shortcuts without evidence hide root causes and create repeat failures.
- If a fix fails twice, stop, re-evaluate the diagnosis from Step 1, and ask for guidance rather than thrashing because repeated failed attempts mean your mental model of the bug is wrong.
- If three fixes fail or each fix reveals a new coupled failure elsewhere, stop and question the underlying architecture with the user because repeated localized fixes signal a structural design flaw.
