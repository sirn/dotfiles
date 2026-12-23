---
name: skill-authoring
type: reference
description: Write, refine, and audit agent skills (`SKILL.md`) and bundled helper scripts so every rule changes agent behavior without bloating context. Use when creating a new skill, tightening an existing skill, adding a helper script to a skill, or auditing skills for overlap and drift.
---

Author and maintain lean, high-signal agent skills that reliably change agent behavior without wasting context tokens.

## Core Principles

- **Encode failure-preventing process, not textbook essays.** Start from concrete mistakes agents actually make without the skill (wrong flags, skipped verification, unsafe defaults, missing steps) and write only the rules that prevent them because unneeded prose consumes context budget and dilutes high-signal rules.
- **Pair every rule with its reasoning.** Explain _why_ a rule exists so agents apply the intent accurately in edge cases instead of mechanically obeying or ignoring it.
- **Write trigger-focused descriptions.** The frontmatter `description` must name exact situations and user intents that activate the skill, without summarizing the whole procedure inside `description` (summary-heavy descriptions tempt agents to skip reading `SKILL.md`).
- **Keep one cohesive responsibility per skill.** Check neighboring skills before creating a new one; if an existing skill already owns the workflow, extend it instead of creating overlapping triggers because overlapping skills cause inconsistent routing. Name explicit handoffs to adjacent skills at boundaries.
- **Cut lines that do not change behavior.** Remove filler, decorative banners, redundant restatements, and obvious advice agents already follow by default because verbose filler crowds out critical guardrails.
- **Offload brittle shell logic to helper scripts.** When a skill needs deterministic validation, API caching, or multi-line `jaq`/CLI pipelines (> ~15 lines), bundle a standalone script alongside `SKILL.md` so agents call one tested command instead of re-synthesizing error-prone one-liners.

## Skill Structure

Use a consistent layout so skills scan cleanly:

```markdown
---
name: <kebab-case-name>
type: reference # include for pure reference/guardrail skills; omit for workflow skills
description: <What the skill does + explicit "Use when ..." triggers.>
---

<1-sentence summary of purpose and outcome.>

## Modes (optional, only when the skill has distinct operating modes)

## Prerequisites (optional, sibling skills or tools to read/check first)

## Process (or focused reference sections for `type: reference` skills)

## Guardrails (hard safety boundaries paired with why)
```

## Bundled Helper Scripts

When adding a script next to `SKILL.md` (for example `<skill-dir>/check-foo.sh`):

- Use `#!/usr/bin/env bash` and `set -euo pipefail` so failures stop immediately instead of producing corrupt partial output.
- Document usage, flags, environment overrides, and exit codes (`0` success, `1` runtime/check failure, `2` usage error) in the top comment and print it on `-h`/`--help` so agents and humans can inspect the contract without reading the whole script.
- Instruct `SKILL.md` to invoke it as `bash <skill-dir>/<script>.sh ...` so execution works even if store copies or checkouts strip executable bits.
- Use atomic temp-file writes (`mktemp` + `mv`) for any local cache files so concurrent invocations never read truncated cache files, and fail open to stale cache when offline if appropriate.
- Keep dependencies minimal (standard coreutils, `curl`, `jaq` with `jq` fallback) so scripts work reliably across NixOS and macOS environments without extra packages.

## Authoring and Verification Process

1. **Check for overlap**: List existing skills and confirm no existing skill already owns the trigger or conflicts with the new rules.
2. **Draft tightly**: Write `SKILL.md` (and optional helper script) applying the core principles above. Cross-check against global `AGENTS.md` so rules reinforce rather than contradict each other.
3. **Verify scripts**: Run `shellcheck` (0 warnings) and test happy paths, edge cases, and error exit codes directly.
4. **Format**: Run the repository formatter (for example `nix run .#treefmt -- --no-cache <paths>`).
5. **Verify discovery**: Confirm the harness or build config actually discovers the skill before claiming completion.

## Local Dotfiles Conventions

When authoring skills inside `sirn/dotfiles`:

- Place skills under the matching category in `var/agents/skills/`:
  - `apis/<name>/`: external HTTP/GraphQL API references.
  - `behavior/<name>/`: cross-cutting agent communication, writing, coding style, and behavioral standards.
  - `coding/<name>/`: coding workflow skills (`code-*`).
  - `lifecycle/<name>/`: session lifecycle skills (such as `handoff`).
  - `references/<name>/`: CLI guardrails, domain/style references, and cross-cutting utilities.
- Verify Nix discovery without rebuilding the whole system:

  ```bash
  nix eval path:.#homeConfigurations.stub.config.agents.discoveredSkills \
    --apply 's: builtins.filter (n: n == "<skill-name>") (map (x: x.name) s)'
  ```

- Lint bundled scripts with `nix run nixpkgs#shellcheck -- <script>` and format all modified files with `nix run .#treefmt -- --no-cache <paths>`.
- Never edit `~/.pi/agent/skills/` or other Nix-managed home paths directly; edit `var/agents/skills/` instead because Nix rebuilds overwrite manual changes and cause configuration drift.

## Audit Checklist (Refining Existing Skills)

When reviewing or cleaning up an existing skill, check:

- Does `description` clearly distinguish when to load this skill versus neighboring skills?
- Does every guardrail explain _why_ it exists?
- Are all referenced commands, flags, file paths, and sibling skill names still accurate?
- Can any long inline shell pipeline be moved into a tested helper script, or any generic paragraph deleted without changing agent behavior?
