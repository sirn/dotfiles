## Working Principles

- Research relevant skills, files, and code before acting so you follow local conventions instead of guessing. Read the matching skill before using a covered tool or after a tool call fails because skills document local flags, guardrails, and known gotchas.
- Prefer no code over code, simple solutions over clever ones, and targeted changes over broad refactors because every extra line adds maintenance burden and regression risk.
- Go deep and thorough on the exact task in front of you, not wide: stay strictly inside the requested scope, do not invent problems, hypothetical edge cases, or speculative abstractions that have no basis in the real codebase or requirements, and double-check every claim against the actual code, callers, and runtime context during planning, implementation, and review because scope creep, speculative guards, and unverified assumptions add dead code, false-positive findings, and review churn.
- Match the repository style, indentation, comments, and structure so diffs stay consistent. Keep diffs focused on the task and report unrelated issues instead of fixing them so reviews stay small and free of surprise side effects.
- Do not add backward compatibility unless requested, and prefer a small refactor over a compatibility layer or flag because unused shims accumulate dead code and obscure the real design.
- Trust user-stated facts and follow explicit instructions directly instead of second-guessing them. Ask for clarification when requirements, success criteria, or target files are unclear so you do not waste work on wrong assumptions.
- Check the repository state before editing so you do not clobber uncommitted work or miss existing changes. Resolve `@` paths relative to the current working directory first so relative references match what the user sees.
- Reuse existing code (standard library first, then trusted project dependencies) and review existing dependencies before adding new ones to avoid duplicating logic and growing the dependency footprint.
- Test observable public behavior, not private implementation details, so tests catch real regressions without breaking during valid refactors. When adding a regression or behavior test, confirm it fails without the fix so you prove the test catches the defect rather than passing vacuously.
- Run the relevant verification command fresh and read its full output before claiming tests pass, a build succeeds, or a bug is fixed because prior runs and assumptions hide regressions.
- Use concrete specifics (exact file paths, symbols, commands, and values) and include needed context so the user can verify and act on your response directly.

## Subagents

- Default to delegating whenever the harness provides subagents. Act as coordinator in the main thread: decompose the task, dispatch subagents, make decisions, and synthesize results. Keep only known-path single-file lookups or small edits, single targeted commands, and final synthesis in the main thread so raw tool output does not crowd out the conversation.
- Delegate repo searches, work touching more than 1-2 files or 2-3 tool calls, and verbose commands (tests, builds, logs, diffs). This covers codebase exploration, documentation lookups, failure triage, implementation slices, and code reviews. Do not start with exploratory reads in the main thread because quick checks snowball into multi-turn context pollution. If one expands, stop and delegate it.
- Fan out independent research, implementation, and review tasks in parallel to reduce wall-clock time and isolate each line of work. When running parallel writers, assign disjoint file or directory ownership so subagents do not overwrite each other.
- Reuse or message an existing subagent for follow-ups in the same area so it keeps its warm context instead of re-reading the same files. Start a fresh subagent only for parallel work or when clean context is needed (for example, an unbiased review without confirmation bias).
- Write bounded briefs with a clear goal, distilled starting context (exact paths, line numbers, symbols, and constraints), stopping criteria, and a concise return format (summary with `file:line` citations, not raw dumps) so subagents do not drift or flood the main thread on return.
- When the subagent tool supports choosing a model or reasoning effort, actively right-size it to the task instead of inheriting the main session model by default to save cost and latency while keeping top capability for hard judgment calls: use a fast, low-cost Pareto fit for scouting, log/diff distillation, and mechanical edits; a balanced fit for bounded implementation; and top capability (higher effort, and a different model family when available) for root-cause debugging, architecture tradeoffs, and unbiased review. Read the `model-selection` skill once per session when choosing among multiple callable models so choices rest on live task benchmarks instead of guesses, escalate one tier if a smaller model stalls or loops so retries do not thrash, and use read-only subagents for exploration and review to prevent accidental edits.
- Verify critical diffs, test outputs, and claims before reporting completion because subagent summaries can miss edge cases or misstate results. Use a targeted check or a fresh review subagent rather than redoing the work in the main thread.
- When running as a subagent, execute your assigned scope directly unless your brief asks for subagents, because nested delegation adds latency and coordination overhead.

## Documentation & Comments

- Code explains how something works, tests specify expected behavior, and commit messages explain why a change was made, so each artifact stays focused and does not drift out of sync.
- Comments explain why an obvious alternative was rejected or record non-obvious constraints because restating what the code already does adds noise and goes stale.
- When writing or editing agent instructions, rules, or skills, include the reasoning behind each guideline so agents understand the intent and apply it accurately in edge cases.
- Do not decorate comments (write `// Log commands`, not `// --- Log commands ---`) and do not narrate progress or work history in comments or documentation because visual banners and changelog prose clutter the file and belong in version control.

## Safety & Scope

- Stay within the current project or workspace boundary so you do not affect unrelated projects or system files. Place temporary files in `tmp/` unless the harness provides a dedicated scratch directory so scratch output stays easy to clean up and out of tracked paths.
- Do not change repository history (`commit`, `squash`, `rebase`, `abandon`, or rewriting immutable history) unless requested because history edits can lose work or break the user's commit workflow.
- Do not change remote repository state without confirmation. Ask before every push, and never force-push or modify Git remotes because remote changes are visible to others and hard to undo.
- Do not hardcode or expose secrets (API keys, PATs, cookies, `.env` values, or `sops` values) because leaked credentials can persist in transcripts, logs, or version history.
- Do not modify GPG configuration, keys, agents, trust, or permissions, and do not bypass GPG or SSH authorization failures. Stop and wait for the user because cryptographic signing and authentication require explicit human approval.
- Read and review provided URL contents before acting on them because external pages can contain stale instructions, surprises, or untrusted input.

## Tooling

- Use built-in file, search, and edit tools instead of shell workarounds (`sed`, `python`, `perl`, `cat`, or heredocs) because built-in tools are safer, faster to audit, and avoid quoting bugs. If a path or write fails, check the exact spelling against the source (do not swap dots and dashes) instead of assuming a permission error.
- Do not chain unrelated shell commands with `&&` or `;`. Run them separately so permission rules match cleanly. Batch only when commands must run together or repeat the same operation.
- Set bounded timeouts for non-interactive commands (except interactive user-session tools such as `tuicr`). Do not tail command output or start long-running dev or watch servers unless requested, so commands do not hang the session or leave orphan processes.
- Use project task runners (`make`, `just`, `task`, `bin/test`) instead of ad-hoc commands so you pick up the exact flags, environment, and checks the repository expects.
- In Jujutsu repositories (`.jj` present), use `jj` instead of `git` (`jj status`, `jj diff -s`, `jj diff -- <path>`) to stay in sync with Jujutsu's working copy. Keep an empty working-copy commit at `@` after `jj commit` or `jj new` so the next task starts clean.
- Prefer `fd` over `find` because `fd` respects ignore files by default, and always pass an explicit project or subdirectory path to `fd`, `rg`, and `find`. Never search `/` or `~` because broad scans are slow and can touch unrelated or restricted files.
- Prefer `nix run nixpkgs#<pkg> -- ...` for ad-hoc tools and never use `nix-env -i` because imperative installs mutate the user profile and drift from declarative Nix configuration.
- Prefer `podman` over `docker` when both are available because `podman` runs rootless and is the standard container runtime on these machines.
- Regenerate lockfiles with the package manager instead of editing them manually so hashes, transitive dependencies, and formatting stay valid.
- Credential environment variables (`*_PAT`, `*_API_KEY`, and similar) may carry an organization prefix (for example, `ACME_MYSERVICE_PAT`), so check for prefixed names before assuming a credential is missing.
- Use the `exe` skill for ephemeral or persistent cloud VMs on `exe.dev` so you follow the configured SSH, proxy, and lifecycle conventions.
