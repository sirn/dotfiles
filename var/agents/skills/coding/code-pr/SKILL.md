---
name: code-pr
description: Create or update pull requests and merge requests across GitHub, GitLab, and Forgejo from Jujutsu bookmarks or Git branches, grounded in the actual diff and repository PR templates. Use when opening a PR/MR, preparing a PR description, or refreshing an existing PR after new commits.
---

Create or update pull requests and merge requests cleanly across GitHub (`gh`), GitLab (`glab`), and Forgejo (`fj`), bridging local Jujutsu bookmarks (or Git branches) to remote forge workflows.

## Modes

- **Create** (default): Inspect the diff from the base branch, prepare bookmark/push and PR title/body, ask for confirmation, then push and open the PR/MR.
- **Update**: Refresh the title, description, or pushed head of an existing PR/MR after new commits.
- **Draft-only**: Prepare and print the PR title and body without touching bookmarks, pushing, or calling remote write commands.

## Prerequisites

Read these skills first because they enforce local non-interactive flags, targeting rules, and safety gates:

- Read `jujutsu` when `jj root` succeeds (never create or move bookmarks or push without explicit confirmation).
- Read the matching forge reference: `github-cli` (`gh`), `glab` (`glab`), or `forgejo-cli` (`fj`).

## Process

### Step 1 - Inspect Local State and Diff

- Detect VCS (`jj root` vs `git rev-parse --is-inside-work-tree`) and remotes (`jj git remote list` or `git remote -v`) to determine the forge host and explicit `owner/repo` target.
- Identify the base branch (usually `trunk()` in `jj`, or `main`/`master` on the target remote) and the head revision (`@-` when `@` is empty in `jj`, or `@`/`HEAD` when changes sit there).
- Check for uncommitted edits, empty/WIP commit descriptions, or stray temporary/secret files (`jj status`, `jj log -r 'trunk()..@'`, `jj diff --stat --from trunk() --to <head>`). If uncommitted edits belong in the PR, commit them first via `code-commit` so the pushed diff matches what you verified.
- Inspect the aggregate diff (`jj diff --from trunk() --to <head>`) rather than relying only on commit messages, because intermediate commits often cancel out or miss final shape.

### Step 2 - Check Repository Templates and Conventions

- Look for PR/MR templates (`.github/PULL_REQUEST_TEMPLATE.md`, `.github/PULL_REQUEST_TEMPLATE/`, `.gitlab/merge_request_templates/`, `.forgejo/PULL_REQUEST_TEMPLATE.md`) and `CONTRIBUTING.md`.
- Match the template sections that apply, omit irrelevant boilerplate, and follow any title prefix or issue-linking conventions used by recent merged PRs on the repository so reviewers get the context their workflow expects without empty filler.

### Step 3 - Draft Title and Description

Write a concise, diff-grounded title and body:

- **Title**: Imperative, specific, <= 72 characters, matching repo scope conventions if present.
- **Summary**: Explain what changed and why in 2 to 5 concrete bullets grounded in the aggregate diff rather than dumping raw commit logs.
- **Verification**: List the exact test, lint, build, or manual check commands actually run and their observed results. Never check off or claim verification that was not run because false checkmarks mislead reviewers about what was actually tested.
- **Context & Risks**: Include issue links (`Closes #123`, Linear/Asana/ClickUp keys when provided), breaking changes, migrations, or rollout notes only when relevant.

In **Draft-only** mode, output the title and body and stop here.

### Step 4 - Confirm Before Mutating Bookmarks or Remote State

Present the exact plan and wait for explicit user confirmation before creating/moving bookmarks, pushing, or creating/updating the remote PR/MR because these actions mutate shared remote state and notify reviewers:

- Target repository (`owner/repo`) and forge (`gh`, `glab`, or `fj`)
- Base branch and head bookmark/branch name (and whether it will be created or moved)
- Draft vs. ready state
- Full PR/MR title and body
- Exact commands to run (bookmark, push, and PR create/edit)

### Step 5 - Push and Create or Update PR/MR

After confirmation, run non-interactively with explicit targeting flags so no command opens `$EDITOR` or targets the wrong fork:

- **Jujutsu bookmark and push**:
  - Create or advance bookmark on the verified head revision: `jj bookmark create <name> -r <head>` or `jj bookmark set <name> -r <head>`
  - Push explicitly: `jj git push --bookmark <name>` (pass `--remote <remote>` when multiple remotes exist)
- **GitHub (`gh`)**:
  - Create: `gh pr create -R owner/repo -B <base> -H <head> -t "<title>" -b "<body>"` (add `--draft` when requested)
  - Update: `gh pr edit <number> -R owner/repo -t "<title>" -b "<body>"`
- **GitLab (`glab`)**:
  - Create: `glab mr create -R owner/repo -b <base> -s <head> -t "<title>" -d "<body>" -y` (add `--draft` when requested)
  - Update: `glab mr update <number> -R owner/repo -t "<title>" -d "<body>"`
- **Forgejo (`fj`)**:
  - Create: `fj pr create -r owner/repo --base <base> --head <head> --body "<body>" "<title>"`

### Step 6 - Report

Return:

1. Created or updated PR/MR URL and number.
2. Target repo, base branch, head bookmark/branch, and draft/ready status.
3. Initial check/CI status if immediately available (or note that checks are pending).

## Guardrails

- Never create/move bookmarks, run `jj git push`/`git push`, or create/edit remote PRs/MRs without explicit user confirmation because those actions mutate shared remote state and notify reviewers.
- Never force-push or rewrite shared history without explicit approval because history rewrites break collaborators' clones and invalidate review threads.
- Never fabricate test results or check boxes for unverified items in PR templates because inaccurate verification claims hide untested risk from reviewers.
- Always pass explicit `-R`/`-r` repo targets and title/body flags so multi-remote setups and non-interactive shells never misroute or hang.
