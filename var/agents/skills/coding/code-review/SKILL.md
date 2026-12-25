---
name: code-review
description: Review code for correctness, quality, conventions, simplicity, security, and overall health. Use when asked for a general or full code review.
---

Run a full code review or quality check by applying specialized lenses.

## Process

### Step 1 - Identify Context

- Run `jj diff -s` to list changed files, and use `jj diff -- path` to inspect specific paths.
- Focus on user-specified files or paths when provided.
- When delegating a review to a fresh subagent, pass only the diff (`jj diff`), the spec or requirements, and a short description of what changed, never your session transcript or reasoning history, so the reviewer judges the code without confirmation bias. When the subagent tool supports model selection, pick a review model from a different family than the implementer so independent defect detection stays unbiased.
- Identify the spec source: issue references in commit messages (`#123`, `Closes #45`), PRD/spec files under `docs/`, `specs/`, or `.scratch/`, a user-supplied path, or ask the user. If none is found, skip the spec review axis and note it in the final report because guessing requirements produces false-positive spec findings.
- Identify standards sources documenting how code should be written (`CONTRIBUTING.md`, `CODING_STANDARDS.md`, `docs/CONTRIBUTING.md`, linter configs encoding conventions). Use these when applying a reviewer lens so hard violations rest on documented rules instead of taste.

### Step 2 - Apply Review Lenses

Apply a reviewer lens to review {files}:

- Ground findings in file paths and line numbers, prioritize the requested lens, distinguish confirmed findings from speculative risks, and explain why each issue matters.

Review across these axes:

- **correctness/quality**: bugs, logic errors, edge cases, error handling, resource leaks, concurrency, performance traps, and implicit state machines (correlated booleans, phase-scoped nullable fields, scattered status guards or writes, or fragile call-order rules that allow impossible states instead of an explicit enum or tagged union).
- **security**: OWASP risks, injection flaws, auth/authz, cryptography, sensitive data exposure, dependency risks, secure defaults.
- **convention/simplicity**: assess using the 24 Fowler code smells (read `martin-fowler-code-smells` and apply each relevant smell as a heuristic, never a hard violation), comment hygiene (flag comments that restate code, narrate history, or lack grounded context), and replaceable direct or transitive dependencies introduced or touched by the diff (micro-utilities, oversized toolkits used for one helper, obsolete polyfills, narrowable default features, or duplicate transitive stacks replaceable with standard library primitives or roughly 5 to 50 lines of custom code). Keep external dependencies for security-critical and specification-heavy domains (cryptography, TLS, authentication, complex parsers and codecs, timezone databases, Unicode, database drivers, async runtimes, and OS or FFI layers).

Binding Rules:

- **The repo overrides**: a documented repo standard (from {standards_sources}) always wins so review feedback aligns with the team's agreed rules instead of contradicting them. Where it endorses something `martin-fowler-code-smells` would flag, suppress the smell.
- **Always a judgment call**: each smell is a labeled heuristic, never a hard violation. Skip anything tooling already enforces so review feedback focuses on human judgment rather than mechanical formatting.

Cite the specific source (file and rule) for any violation of identified repo standards {standards_sources} so the author can verify the rule rather than debate preference.

Example findings (state machines and replaceable dependencies):

- Implicit state machine (`src/worker.ts:18-44`): `running`, `draining`, `stopped`, and `drainError` create 8 boolean combinations and let `drainError` stay set while `running` is true. Replace with a tagged union (`idle | running | draining | stopped`) where only `draining` or `stopped` carries error context.
- Replaceable direct dependency (`Cargo.toml:14`, `src/time.rs:9`): Adding `humantime` pulls 1 direct dependency for a single `parse_duration("5m")` call on a fixed unit set. Replace with a 15-line local helper unless full arbitrary duration syntax is required.
- Replaceable transitive stack (`Cargo.toml:11`): Default features on `reqwest` drag in `reqwest -> hyper-tls -> native-tls -> openssl-sys` alongside existing `rustls`. Switch to `default-features = false` with `rustls-tls`.
- Keep external (do not flag): Adding `argon2` for password hashing or `serde_yaml` for YAML parsing stays external because hand-rolling those domains introduces security or specification bugs.

Apply a researcher lens for spec comparison and API verification in {files}:

- Prefer official documentation over blog posts and cite sources with URLs because official docs reflect exact API contracts and let the author verify claims directly.
- Separate confirmed facts from plausible interpretations, and note version requirements.
- Lead with the single most actionable recommendation.
- If a spec is identified, compare {files} against {spec_source}. Check for missing or partially implemented requirements, unrequested behavior (scope creep), and requirements that look implemented but are incorrect. Quote the relevant spec line for each finding.
- For API verification, cross-check relevant API/library usage in {files} against official documentation, idiomatic patterns, and known pitfalls.

### Step 3 - Audit

- For production-bound changes, apply an auditor lens to audit {files} for production readiness:
  - Correctness, security, data loss, migration hazards, rollback safety, and contract compatibility.
  - Flag only material risk because this is a final gate, not an iterative style review.

### Step 4 - Synthesize Findings

- Double-check every claim directly against the surrounding code, callers, types, and configuration before reporting it: trace whether an alleged bug, race, or edge case is actually reachable under real invariants, and drop speculative or invented problems that cannot occur in practice because unverified findings from diffs or summaries alone produce false positives and erode trust.
- Keep Spec review and Code Quality review on strictly separate axes, and never merge or rerank them. A perfectly written implementation of the wrong feature must remain visible as a spec failure.
- Distinguish hard violations of documented standards from judgment calls on baseline code smells so the author knows what is mandatory versus optional.

### Step 5 - Run Verification

Run verification commands only when the user requested full checks because running heavy test suites or builds unasked slows down a read-only review:

- Detect test, lint, check, and format commands from project instructions, task runners (`Makefile`, `justfile`, `Taskfile.yml`), wrapper scripts (`bin/`, `.my/bin/`), package manager scripts, or common defaults.
- Run appropriate non-destructive commands with timeouts so a review does not mutate workspace state or hang on slow commands.
- Report failures and modify files only if explicitly requested because reviews are read-only by default and unsolicited edits mix review with implementation.

### Step 6 - Report

#### Axis A: Specification Compliance

_(Skip or note if no spec source was found. Keep strictly separate from code quality.)_

1. **Requirements Gap**: quoted spec lines for missing or partially implemented requirements.
2. **Scope Creep**: behaviors in the diff not requested by the spec.
3. **Incorrect Logic**: quoted spec lines where the code attempts a requirement but does so incorrectly.

#### Axis B: Code Quality Review

1. **Executive Summary**
2. **Critical Issues** (must fix)
3. **Security Analysis**
4. **API / Documentation Verification**
5. **Quality & Logic**
6. **Simplicity & Convention**
   - **Hard Violations**: documented repo standard breaches (cite specific file and rule).
   - **Judgment Calls**: the 24 Fowler code smells from `martin-fowler-code-smells` (heuristics/suggestions, never hard violations; skip if tooling already enforces) and comment-hygiene violations.
   - **State Machines & Dependencies**: evidenced implicit state machines (fields, impossible combinations, transition sites) and replaceable direct or transitive dependencies (`direct -> ... -> transitive`, call sites, replacement sketch).
7. **Performance & Best Practices**
8. **Test/Lint Results** (only when run)
9. **Quick Wins**
10. **Action Items** prioritized Critical > High > Medium > Low

Prioritize real, evidenced issues over speculative concerns. Include file paths, line references, or quoted snippets, and provide concrete fixes with verification steps so the author can act immediately without guessing.
