---
name: code-fix-pr
description: Evaluate and address PR review comments and CI failures with technical verification across correctness, security, and convention lenses. Use when triaging, responding to, or fixing PR feedback and failed PR checks.
---

Evaluate and address PR review comments and CI failures with technical rigor rather than blind agreement.

## Modes

- **Analyze** (default when triaging or when disputes/ambiguous items exist): Gather PR comments and CI logs, verify every claim against the codebase, classify feedback, and present a fix plan without editing files.
- **Fix** (when the user asks to fix or address feedback and scope is clear): Complete analysis, then implement verified fixes in priority order and verify each change.

## Prerequisites

Reference these skills first because they document local read-only flags, forge quirks, and Jujutsu working-copy rules:

- Read the `jujutsu` skill to understand change context.
- Read the `github-cli` skill for GitHub PRs (or `glab` for GitLab MRs / `forgejo-cli` for Forgejo PRs).

## Process

### Step 1 - Gather PR Data

- Get PR number: ask the user or infer from the current branch.
- Determine repository: `jj git remote list` (always pass `-R owner/repo` explicitly so forks or multi-remote repos never target the wrong repo).
- Fetch PR metadata and checks as JSON: `gh pr view <number> -R owner/repo --json title,state,headRefName,baseRefName,statusCheckRollup`.
- Fetch inline review comments: `gh api repos/owner/repo/pulls/<number>/comments -X GET --paginate`.
- Fetch review summaries: `gh api repos/owner/repo/pulls/<number>/reviews -X GET --paginate`.
- Get PR diff: `gh pr diff <number> -R owner/repo`.
- Check PR status: `gh pr checks <number> -R owner/repo`.
- Fetch failure logs: `gh run view <run-id> -R owner/repo --log-failed`.
- View working copy changes: `jj diff -s` (and check recent commits so already-addressed or outdated comments are not re-opened).

Always pass `-X GET` on read-only `gh api` calls because passing `-f`/`-F` without `-X GET` switches `gh api` to `POST`.

### Step 2 - Verify Feedback Against Codebase

Evaluate every comment against actual codebase reality before agreeing or editing because reviewers can miss surrounding context, platform constraints, or existing behavior:

- **Technical soundness check**: Verify whether each suggestion is accurate for this codebase, whether it breaks existing behavior or platform/version targets, and why the current implementation was written that way so you do not break invariants the reviewer missed.
- **YAGNI check**: When a reviewer suggests "implementing X properly" or expanding an abstraction, grep the codebase for actual callers first. If the feature or endpoint is unused, propose removing it rather than building out unused code because speculative additions increase maintenance burden.
- **Source distinction**: Direct instructions from the user are trusted once scope is clear; external reviewer suggestions require independent verification and reasoned pushback when wrong or when they conflict with the user's prior architectural decisions because external reviewers lack local session context and prior tradeoffs.
- **Batch clarity gate**: If any item in a multi-item feedback batch is unclear or ambiguous, stop and ask for clarification before implementing related items because partial understanding produces conflicting edits.
- **No performative agreement**: Never reply with filler praise or gratitude ("You're absolutely right!", "Great point!", "Thanks for catching that!") because filler praise obscures technical facts and slows resolution. State the technical fix, ask a specific question, or push back with code and doc evidence. If your own pushback turns out wrong after re-checking, state the correction factually and fix it without long apologies.

### Step 3 - Analyze Comments and CI

Apply a reviewer lens to review comments and CI failure logs across all relevant perspectives:

- Ground findings in file paths and line numbers; prioritize the requested lens.
- Distinguish confirmed findings from speculative risks; explain why each issue matters.

Review comments across these perspectives:

- **Correctness and quality**: Classify each comment as already-addressed, valid-fix-needed, invalid, or needs-discussion.
- **Security**: Identify valid security concerns vs. false positives; assess severity.
- **Simplicity and convention**: Prefer the simplest change satisfying valid feedback; distinguish valid simplifications from over-engineering.
- **CI correlation**: Check whether each comment relates to an observed CI failure and whether addressing it would resolve the failure.

Apply a researcher lens to validate APIs, check official docs for suggested fixes, and investigate CI error messages or test failures:

- Prefer official documentation over blog posts and cite sources with URLs because official docs match exact version contracts and let reviewers verify claims directly.
- Separate confirmed facts from plausible interpretations and note version requirements.
- Lead with the single most actionable recommendation.

If checks failed, classify and analyze each failure:

- **Failure classification**: Test flake, code regression, env/infra issue, dependency problem, or timeout.
- **Root cause**: Most likely root cause with supporting evidence from logs.
- **Diff relationship**: Whether failures occur in code touched by this PR's diff or unrelated code.
- **Fix suggestion**: Minimal fixes for code-regression failures; mitigation steps (retry, env fixes) for flakes/infra.

### Step 4 - Adjudicate Disputes

For disputes or conflicting recommendations, apply an oracle lens to decide which feedback to fix, discuss, or reject:

- Identify the decision and state assumptions and constraints.
- Pick the smallest safe path that preserves future options.
- Note what evidence would change the recommendation and explain the reasoning clearly.

### Step 5 - Apply Fixes (Fix Mode Only)

Proceed to edits only after unclear items and disputes are resolved:

- Implement verified fixes in priority order so critical regressions are addressed first:
  1. Blocking issues (bugs, security flaws, CI regressions).
  2. Simple fixes (typos, imports, small hygiene edits).
  3. Complex fixes (logic changes, targeted refactors).
- Apply one logical fix at a time and verify each with the narrowest relevant check (consult `code-check` for command detection) so regressions stay isolated.
- Run full relevant checks fresh after the final edit and read the full output before claiming fixes are complete because earlier runs or partial checks can hide regressions.
- Never post PR comments, thread replies, or commits/pushes without explicit user request and confirmation because remote writes are visible to others and hard to undo. When explicitly asked to reply to inline GitHub review comments, reply in the comment thread (`gh api repos/owner/repo/pulls/<number>/comments/<id>/replies -f body="..."`) rather than posting a top-level PR comment so reviewers see responses attached to the exact line of code.

### Step 6 - Synthesize Report

Report to the user:

1. **PR Summary**: PR number, title, state; total comments analyzed.
2. **Comment Classification**:
   - **Already Addressed**: List with resolution evidence.
   - **Valid - Fixed / Should Fix**: List with severity, `file:line` location, and applied change (if Fix mode).
   - **Not Valid - Won't Fix**: List with technical reasoning.
   - **Needs Discussion**: List with specific questions.
3. **Fix Plan** (Analyze mode): Numbered steps with `file:line` targets, doc references, and verification commands.
4. **CI Failure Analysis** (only if checks failed):
   - **Failing Checks**: Each failed check with run ID and error summary.
   - **Failure Classification**: Test flake / code regression / env-infra / dependency / timeout.
   - **Root Causes**: Per-failure analysis with log evidence.
   - **PR Relationship**: In PR-touched code or unrelated.
   - **Recommendations**: Minimal fixes for regressions; mitigation steps for flakes/infra.
5. **Verification** (Fix mode): Exact commands run, observed results, and `jj diff -s` summary.
6. **Next Steps**: Immediate actions, draft replies (if requested), and open questions for reviewer or user.
