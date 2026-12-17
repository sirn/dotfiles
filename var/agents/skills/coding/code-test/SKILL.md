---
name: code-test
description: Design, write, and audit tests focused on observable public behavior, minimal inline fakes, boundary coverage, and proven failure detection. Use when adding tests for new features, writing characterization tests before refactoring, or repairing brittle mock-heavy test suites.
---

Write and audit tests that verify real observable behavior, survive valid refactors, and fail reliably when the tested behavior breaks.

## Modes

- **Write** (default): Add focused tests for new features, modified behavior, or uncovered edge cases.
- **Characterize**: Lock down existing observable behavior before a refactor so regressions surface immediately without encoding private internals.
- **Audit**: Inspect an existing test suite for brittle mocks, private-detail coupling, weak assertions, or flaky timing, and tighten the highest-risk tests.

## Prerequisites

- Read `code-check` to detect the project's test runner, flags, and formatting commands so tests run with the exact environment the repository expects.
- Read `sirn-coding-style` (Testing section) so new tests stay self-contained, flat, and free of heavy mocking frameworks.

## Process

### Step 1 - Inspect Target Contract and Existing Tests

- Read the target module's public interface, types, error contracts, and invariants before writing a single test so tests target the public contract rather than implementation steps.
- Read nearby test files to match the repository's test framework, assertion style, directory layout, and existing fakes/helpers without introducing new test dependencies.

### Step 2 - Build a Behavior Matrix

List the concrete behaviors worth pinning before coding so coverage is intentional rather than repetitive:

- **Happy paths**: Representative inputs covering each distinct public behavior or branch of the contract.
- **Boundaries and absence**: Empty inputs, zero/one/max counts, missing vs. empty/null values, malformed inputs, and idempotent repeats.
- **State transitions and errors**: Each meaningful state transition and caller-actionable error path (asserting error type/code/message contract, not just "throws").
- **Concurrency or ordering** (when relevant): Races, retries, timeouts, or out-of-order events.

Skip tests that merely duplicate compiler/type-checker guarantees or mirror private helper internals line by line because redundant tests slow the suite and break during valid refactors without catching real bugs.

### Step 3 - Write Self-Contained, Behavior-Focused Tests

- **Construct minimal state locally**: Build only the input needed for each test right next to it (using small local factory helpers when repeated) instead of mutating opaque global fixtures so each test stays readable in isolation and cannot leak state across cases.
- **Prefer real collaborators or tiny fakes over mocks**: Use real in-memory implementations or small inline fakes implementing only the boundary interface rather than mocking libraries and strict call-order assertions because heavy mock suites couple tests to private call sequences.
- **Assert observable outcomes**: Check return values, persisted/emitted boundary effects, and typed errors rather than private fields or internal method call counts so valid internal refactors do not break passing tests.
- **Name each test after the behavior**: One clear behavior per test (`test_rejects_expired_token`, not `test_auth_2`) so failures immediately identify the broken contract.
- **Eliminate timing flakiness**: Inject fake clocks or use bounded condition-based waiting instead of arbitrary `sleep` calls because fixed delays make suites slow and non-deterministic under load.

### Step 4 - Prove Tests Catch Real Defects

- When testing a bug fix or new behavior, observe the new test failing before the fix/implementation is applied (or confirm via a quick mental/local check that reverting the targeted behavior breaks the test) so you prove the test does not pass vacuously.
- In **Characterize** mode, verify the characterization tests pass against the untouched baseline before any refactoring begins so you know they accurately record existing behavior before changing anything.

### Step 5 - Audit Existing Tests (Audit Mode)

Flag and fix concrete test defects with `file:line` citations:

- **Mock-mirroring**: Tests that verify internal call sequences and break during valid refactors while passing when real behavior is broken.
- **Vacuous assertions**: Checks like `assert result is not None` or bare smoke runs that never validate the actual output or side effect.
- **Shared mutable state**: Order-dependent tests leaking globals, env vars, temp files, or database rows across cases.
- **Flaky waits**: Hardcoded `sleep`/`setTimeout` delays or wall-clock dependencies (`now()`).

### Step 6 - Verify Fresh

- Run the targeted test file(s) and the relevant broader suite fresh via `code-check`, reading the full output and exit code because prior runs hide regressions and suite-level interactions.
- Confirm tests pass cleanly in isolation and alongside the full suite so hidden order dependencies are caught before handoff.

### Step 7 - Report

Report to the user:

1. **Coverage Added or Audited**: Files and behaviors tested (happy paths, boundaries, errors).
2. **Test Design Choices**: Any fakes/helpers introduced or brittle mocks removed.
3. **Verification**: Exact test commands run and observed pass/fail counts and exit code.
4. **Gaps Remaining**: Untestable external boundaries or follow-up items, if any.

## Guardrails

- Never weaken assertions, skip failing tests, or broaden test ignores to make a suite green without explicit approval and technical rationale because silencing checks hides real regressions.
- Never add a mocking framework or test dependency when standard library primitives or a 10-line inline fake suffice because extra dependencies increase maintenance cost and encourage brittle mock-heavy tests.
- Never test private helpers directly when the behavior is reachable through the public interface because private-detail tests break on valid refactors and miss real integration wiring.
- Never leave temporary debug artifacts, leaked temp files, or hardcoded `sleep` workarounds in committed tests because leftover artifacts pollute workspaces and cause flaky CI runs.
