---
name: code-check
description: Detect and run project test, lint, and format commands; diagnose and fix failures when requested. Use when asked to run tests, lint, format, check, verify, or fix failing tests/lint/format/check commands.
---

Run project checks (tests, lint, formatting). Diagnose and fix failures with minimal targeted changes when requested.

## Modes

- **Run-only** (default): Run checks, report pass/fail, and suggest fixes without editing.
- **Fix**: Run checks, then diagnose and fix failures. For formatting, applying the formatter is the fix.

## Process

### Step 1 - Identify Context

- For code changes: `jj diff -s` lists changed files; `jj diff -- path` restricts scope.
- Focus on user-specified files, commands, or failures.
- Read any provided failure output fully before editing because partial reads miss earlier cascading errors or the real root cause.

### Step 2 - Detect Command

Detect test, lint, and format commands in this order because project instructions and task runners encode project-specific flags and environment setup that generic defaults miss (single shared list, not duplicated per kind):

1. **Project instructions**: `README.md`, `CONTRIBUTING.md`, `CLAUDE.md`, `AGENTS.md`, `GEMINI.md`, `CODEX.md`.
2. **Task runners**: `Makefile`, `justfile`, `Taskfile.yml`.
3. **Wrapper scripts**: `bin/`, `.my/bin/` (`test`, `lint`, `check`, `fmt`, `format`, `*-test`, `*-lint`, `*-fmt`).
4. **Package manager scripts**: `package.json`, `pyproject.toml`, `Cargo.toml`, `go.mod`, `Gemfile`, etc.
5. **Common defaults by language**:
   - **JavaScript/TypeScript**:
     - Test: `npm test`
     - Lint: `npm run lint`, `npx tsc --noEmit`
     - Format: `npm run format`, `prettier --check .` (check) / `prettier --write .` (write)
   - **Python**:
     - Test: `pytest`
     - Lint: `ruff check .`, `mypy .` (when configured)
     - Format: `ruff format --check .` (check) / `ruff format .` (write)
   - **Go**:
     - Test: `go test ./...`
     - Lint: `golangci-lint run`, `go vet ./...`
     - Format: `gofmt` (check) / `gofmt -w` (write)
   - **Rust**:
     - Test: `cargo test`
     - Lint: `cargo clippy`
     - Format: `cargo fmt --check` (check) / `cargo fmt` (write)
   - **Ruby**:
     - Test: `bundle exec rake test`, `bundle exec rspec`
     - Lint: `bundle exec rubocop`
   - **Nix**:
     - Test/Lint/Check: `nix flake check path:.` for flakes (read the `nix` reference first)
     - Format: `nix run path:.#treefmt -- --ci` (check) / `nix run path:.#treefmt --` (write)

### Step 3 - Run Checks

- Default to check-only and do not edit unless asked to fix or format, because callers often run checks to inspect state before deciding on edits.
- Prefer the most specific command covering the requested files or changes to keep runs fast and failure output focused.
- Use bounded timeouts and avoid watch modes because unbounded or watching commands hang non-interactive sessions.

### Step 4 - Diagnose and Fix (Fix Mode Only)

- Prefer the exact failing command from the user or project output so you reproduce the same failure and environment.
- Diagnose the root cause before editing because symptom-level patches often mask the real bug or introduce regressions.

Apply a researcher lens to identify the root cause of the failure ({error output}):

- Prefer official documentation over blog posts because official docs match actual version behavior and avoid stale advice.
- Cite sources with URLs.
- Separate confirmed facts from plausible interpretations.
- Note version requirements.
- Lead with the single most actionable recommendation.

Classify the failure as one of: product-code bug, test bug, environment issue, stale expectation. Find relevant docs or known issues.

Then, apply a worker lens to fix {root cause} in {file}:

- Read files before editing, keep diffs minimal and idiomatic, preserve public behavior, and verify with the narrowest meaningful command.
- Do not weaken assertions, skip tests, or broaden ignores unless explicitly approved with sound rationale, because silencing a check hides real regressions.

### Step 5 - Verify

- Re-run the full relevant command(s) fresh after the final edit and read the full output and exit code before claiming success, because partial runs or earlier passes can hide regressions.
- Report the exact observed counts and exit status rather than stating that checks should pass.

### Step 6 - Report

Report to the user:

1. **Command Used**: The executed check command(s).
2. **Mode**: Run-only or fix.
3. **Results**: Pass/fail summary.
4. **Failures**: Root cause and file references.
5. **Fixes Applied**: Summary of changes (if fix mode).
6. **Remaining Issues**: Items requiring manual action.
7. **Verification**: Outcome from re-running relevant commands.

## Guardrails

- Follow the check-only default, specific command selection, bounded timeouts, exact-command reproduction, and no-weakening rules in Steps 3 and 4.
- If a fix fails twice, stop, analyze the root cause, and ask for guidance because repeated retries indicate a wrong mental model.
- For runtime/production errors not surfaced by a check command, use `code-debug` because check commands only verify static or test expectations.
