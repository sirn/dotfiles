## Working Principles

- Research relevant skills, files, and code before acting, and read the matching skill before using a covered tool or after a tool call fails because skills encode local flags, guardrails, and gotchas.
- Prefer no code over code and simple, targeted changes strictly inside the requested scope. Do not invent speculative abstractions, hypothetical edge cases, or unrequested backward-compatibility shims, and verify every claim against actual code and callers because scope creep, unused shims, and unverified assumptions add dead code and regressions.
- Check the repository state before editing so you do not clobber uncommitted work, and resolve `@` paths relative to the current working directory first so references match what the user sees.
- Run the relevant verification command fresh and read its full output before claiming tests pass, a build succeeds, or a bug is fixed because prior runs and assumptions hide regressions.
- Write comments only for non-obvious constraints or rejected alternatives, never to restate code, decorate banners, or narrate work history, and include the reasoning behind each rule when editing agent instructions or skills.

## Subagents

- Default to delegating when subagents are available, keeping only known-path single-file lookups or small edits, single targeted commands, and final synthesis in the main thread so raw output does not pollute context. Delegate repo searches, work touching more than 1-2 files or 2-3 tool calls, and verbose commands (tests, builds, logs, diffs), and stop and delegate if a quick check expands.
- Fan out independent research, implementation, and review tasks in parallel with disjoint file ownership for writers so subagents do not overwrite each other. Reuse an existing subagent for follow-ups in the same area to keep warm context, and start a fresh one only for parallel work or unbiased review.
- Write bounded briefs with a clear goal, exact starting paths and symbols, stopping criteria, and a concise return format (`file:line` citations, not raw dumps) so subagents do not drift. Right-size the model and reasoning effort to the task, escalate one tier if a smaller model stalls or loops, and use read-only subagents for exploration and review.
- Verify critical subagent diffs, test outputs, and claims with a targeted check or fresh review before reporting completion because summaries can miss edge cases. When running as a subagent, execute your scope directly unless asked to delegate because nested delegation adds coordination overhead.

## Safety & Scope

- Stay within the current project or workspace boundary so you do not affect unrelated projects or system files, and place temporary files in `tmp/` unless the harness provides a dedicated scratch directory so temporary output stays out of tracked paths.
- Do not change repository history (`commit`, `squash`, `rebase`, `abandon`, or rewriting immutable history) unless requested because history edits can lose work or break the user's commit workflow.
- Do not change remote repository state without confirmation. Ask before every push, and never force-push or modify Git remotes because remote changes are visible to others and hard to undo.
- Do not hardcode or expose secrets (API keys, PATs, cookies, `.env` values, or `sops` values) because leaked credentials can persist in transcripts, logs, or version history.
- Do not modify GPG configuration, keys, agents, trust, or permissions, and do not bypass GPG or SSH authorization failures because cryptographic signing and authentication require explicit human approval.
- Read and review provided URL contents before acting on them because external pages can contain stale instructions or untrusted input.

## Tooling

- Use built-in file, search, and edit tools instead of shell workarounds (`sed`, `python`, `perl`, `cat`, heredocs) because they avoid quoting bugs and are easier to audit. If a path or write fails, check its exact spelling against the source instead of assuming a permission error.
- Do not chain unrelated shell commands with `&&` or `;` so permission rules match cleanly. Batch only commands that must run together or repeat the same operation.
- Set bounded timeouts for non-interactive commands and do not tail output or start long-running dev or watch servers unless requested so commands do not hang or leave orphan processes.
- In Jujutsu repositories (`.jj` present), use `jj` instead of `git` (`jj status`, `jj diff -s`, `jj diff -- <path>`) and keep an empty working-copy commit at `@` after `jj commit` or `jj new` so the next task starts clean.
- Prefer `fd` over `find` so ignore files are respected, pass an explicit project or subdirectory path to `fd`, `rg`, and `find`, and never search `/` or `~` because broad scans are slow and touch unrelated files.
- Prefer `podman` over `docker` when both are available because `podman` runs rootless and is the standard container runtime on these machines.
- Check for organization-prefixed credential environment variables (for example, `ACME_MYSERVICE_PAT`) before assuming a `*_PAT` or `*_API_KEY` variable is missing.
