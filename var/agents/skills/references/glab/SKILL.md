---
name: glab
type: reference
description: Local guardrails and gotchas for GitLab CLI (glab). ALWAYS read BEFORE using glab commands.
---

## GitLab CLI Guardrails (`glab`)

Run `glab <subcommand> --help` (or `man glab-<subcommand>`) for exact command syntax, subcommands, and flags. Apply these local rules:

### Safety & Permissions

- **Read vs. write boundary**: Read operations run without prompting. Write operations (creating, updating, commenting, closing, or merging issues/MRs/releases, or triggering/retrying CI pipelines) require explicit user request and confirmation because they mutate shared remote state and trigger notifications or CI jobs.
- **Never delete repos**: Never run `glab repo delete`, because repository deletion is destructive and irreversible.
- **Always pass `-X GET` on read-only `glab api` calls**: Passing `-f`/`-F` or `--input` without `-X GET` switches `glab api` to `POST`. Use write methods or data flags only when explicitly requested.

### Non-Interactive & Flag Gotchas

- **Always pass `-R owner/repo` explicitly**: Do not rely on implicit repository detection, because forks, multiple remotes, or nested groups can target the wrong project. Accepts `OWNER/REPO`, `GROUP/SUBGROUP/REPO`, or full repo URL. Identify the target via `jj git remote list`.
- **Prevent interactive prompts on writes**: Pass explicit `-t`, `-d`, `-m`, and `-y` (`--yes`) flags so `glab` never opens `$EDITOR` or blocks on stdin.
- **Prefer `--output json` over `-F json` or `-O json`**: `glab issue list` binds `-O` to `--output` and `-F` to `--output-format`, whereas other subcommands bind `-F` to `--output`. Use `--output json | jaq .` consistently.
