---
name: code-upgrade
description: Safely upgrade dependencies or migrate framework versions. Use when user asks to upgrade, update dependencies, or migrate to a new version.
---

Safely upgrade dependencies or migrate framework versions.

## Process

- If code changes are involved, inspect with `jj diff -s` and restrict with `jj diff -- path`.

### Step 1 - Identify Upgrade Type

Clarify the target if unclear:

- **Single dependency**: one package (e.g., `react 18 -> 19`).
- **All dependencies**: all packages to latest compatible versions.
- **Framework migration**: major version upgrade with breaking changes (e.g., `Next.js 13 -> 15`).
- **Language version**: runtime update (e.g., `Python 3.11 -> 3.12`).

### Step 2 - Analyze Current State

- Detect project type and package manager:
  - JS/TS: `package.json`, lockfiles, scripts.
  - Python: `pyproject.toml`, `requirements*.txt`, `uv.lock`, `poetry.lock`.
  - Rust: `Cargo.toml`, `Cargo.lock`.
  - Go: `go.mod`, `go.sum`.
  - Ruby: `Gemfile`, `Gemfile.lock`.
  - Nix: `flake.nix`, `flake.lock`, `shell.nix` (read the `nix` skill).
- Read dependency files to identify current versions.
- Identify test, lint/check, build, and format commands from instructions, task runners, wrappers, and scripts.
- Note lockfiles for Step 5 and leave them for the package manager to update.

### Step 3 - Research Changes

Apply a researcher lens to research breaking changes for upgrading {package} from {current_version} to {target_version}:

- Prefer official documentation over blog posts and cite sources with URLs because official migration guides and changelogs reflect exact version behavior rather than outdated third-party summaries.
- Separate confirmed facts from plausible interpretations, and note version requirements.
- Lead with the single most actionable recommendation.

Find official migration guides, changelogs, deprecated API replacements, common pitfalls, dependency manager commands, security advisories, and verification steps. Synthesize findings, prioritizing official sources.

### Step 4 - Generate Plan

Develop an upgrade plan from the research.

- For major/broad/high-risk upgrades:
  - Apply a reviewer lens to review the plan for breaking changes, behavior regressions, and project-convention risks:
    - Ground findings in file paths and line numbers, and prioritize the migration-risk lens.
    - Distinguish confirmed findings from speculative risks.
  - Apply an auditor lens to audit the plan for production risks:
    - Data loss, migration hazards, rollback safety, contract compatibility.
    - Flag only material risk because this is a final gate, not iterative style review.

- For framework migrations or changes crossing module boundaries, apply an architect lens to the migration:
  - Map current module boundaries, ownership, and dependency direction first so cross-module migrations do not introduce circular dependencies or break invariants.
  - Recommend the smallest migration path that preserves invariants.
  - Avoid speculative generality because adding extra abstraction during a migration compounds risk and hides upgrade-related regressions.

- The plan must address deprecated API replacements, breaking changes to address, dependency manager commands to run, lockfile updates (via the package manager only), and post-migration verification commands (test, build, lint).
- Seek user approval before executing broad or risky upgrades because major upgrades can alter transitive dependencies, APIs, or deployment behavior.

### Step 5 - Execute Upgrades

Once approved, apply a worker lens to apply the upgrade changes:

- Read files before editing and keep diffs minimal, idiomatic, and behavior-preserving because mixing unrelated refactors with an upgrade makes regressions hard to attribute.
- Verify with the narrowest meaningful command.

Specifically:

- Update dependency declarations and let the package manager update lockfiles.
- Fix the breaking changes identified in the plan.
- Run test/lint commands after each change so you can isolate which upgrade step introduced a failure.

### Step 6 - Fix Failures

- If you cannot resolve a failure, apply the researcher lens from Step 3 to investigate the exact symptom, likely root causes, and minimal verification steps.
- Use these to find the root cause and a minimal fix. Apply the fix with the same worker lens as Step 5, then re-run verification to confirm.

### Step 7 - Report

Provide a final summary detailing:

1. **Upgrading**: target dependencies.
2. **Current Versions**: versions before the upgrade.
3. **Target Versions**: upgraded versions.
4. **Breaking Changes**: key changes identified with sources.
5. **Migration Plan**: steps planned and executed.
6. **Updates Applied**: files changed and commands executed.
7. **Verification Results**: test, build, and lint outcomes.
8. **Failures Fixed**: troubleshooting and resolution details.
9. **Remaining Issues**: tasks requiring manual attention.

## Guardrails

- Do not edit lockfiles manually and let the package manager update them because manual edits break integrity hashes and resolution graphs.
- If a fix fails twice, stop and ask for guidance because repeated failures usually signal an undocumented breaking change or version mismatch.
