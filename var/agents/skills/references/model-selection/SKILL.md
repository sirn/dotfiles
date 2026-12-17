---
name: model-selection
description: Right-size subagent model and reasoning-effort choices using live zero-key benchmark data (llmbench.site) and Pareto dominance instead of static lists or token price alone. Use when a harness exposes multiple subagent models or effort levels and you need to pick the best fit for a task.
---

Right-size subagent models dynamically using live benchmark performance, real task cost, and latency instead of hardcoded model lists or raw token prices.

## Core Principles

- **Start from callable models only.** Check which model IDs and reasoning-effort levels the current harness's subagent tool actually accepts before running `rank-models.sh` so you never pick an unroutable model.
- **Do not use token price as a proxy for quality.** A cheaper, newer model often scores higher, spends less per task, and finishes faster than an expensive model across providers.
- **Skip external lookups when the harness already abstracts tiers.** If the harness only exposes semantic aliases (for example fast/balanced/frontier) or reasoning effort on one model, map the task directly without calling the script so you do not add latency before spawning.
- **Query once per session for a given model pool.** Reuse the ranked results for subsequent subagent spawns in the same session instead of re-running queries before every dispatch so you do not add repeated shell and parsing latency.
- **Separate capability constraints from quality ranking.** Use `rank-models.sh` (`llmbench.site`) for quality, task cost, and latency, and use `models-dev` (`~/.cache/agents/models.json`) only for hard technical constraints (`tool_call`, `limit.context`, `modalities.input`) because benchmark leaderboards do not track per-provider context limits or multimodal support.

## Task-to-Benchmark Mapping

Match the subagent's job to the closest benchmark family, then pick the right point on the Pareto frontier of your callable models:

| Subagent task | Benchmark (`-b`) | Selection target |
| --- | --- | --- |
| Scouting, repo search, log/diff distillation, doc lookup, verbose check triage, mechanical edits with exact specs | `skillsbench` primary; `terminal-bench` secondary for multi-hop shell exploration | Fast/cheap knee of the Pareto frontier above the score floor (`50` on `skillsbench`, `40` on `terminal-bench`) so bounded tool tasks stay fast without looping |
| Bounded implementation, test writing from a clear spec, routine review of small diffs | `terminal-bench` + `swebench` | High-efficiency mid-to-top Pareto point |
| Frontend, HTML/CSS, UI prototyping | `vibe-code` | Mid-to-top frontier point; require `image` input modality if inspecting screenshots |
| Skill-heavy or multi-tool workflows | `skillsbench` | High-efficiency frontier point with `tool_call: true` |
| Cross-component root-cause debugging, architecture tradeoffs, security audits, unbiased whole-branch review | `terminal-bench` + `effort` subcommand | Top Pareto score (high reasoning effort; prefer a different model family from the main agent for unbiased reviews) |

## Usage

Run `rank-models.sh` through `bash` (resolving `<skill-dir>` to this skill's directory). The script caches zero-key JSON from `https://llmbench.site/data/` under `~/.cache/agents/llmbench/` for 24 hours with atomic writes, auto-detects the latest benchmark version, normalizes harness model IDs (stripping provider prefixes, snapshot dates like `-20261017` or `-1017`, and `-preview`/`-latest`), filters models below `--min-score`, and marks Pareto-dominated entries via `dominated_by`.

```bash
# Pareto-rank callable models for scouting (defaults: -b skillsbench, --min-score 50)
bash <skill-dir>/rank-models.sh pareto model-a model-b model-c

# Pareto-rank for implementation or debugging (auto --min-score 40 on terminal-bench)
bash <skill-dir>/rank-models.sh pareto -b terminal-bench -m "provider/model-a,provider/model-b"

# Inspect reasoning-effort and scaffold breakdown on official Terminal-Bench
bash <skill-dir>/rank-models.sh effort model-a model-b

# Resolve an unusual model alias to its canonical llmbench.site ID
bash <skill-dir>/rank-models.sh search neon
```

Useful flags:

- `-b, --bench <name>`: `skillsbench` (default), `terminal-bench`, `swebench`, or `vibe-code`.
- `-s, --min-score <N>`: override the default score floor (`50` for `skillsbench`/`swebench`, `40` for `terminal-bench`/`vibe-code`, `0` to inspect all models).
- `--all`: rank all indexed models instead of filtering to a candidate list.
- `--refresh` / `--offline`: force a cache refresh or forbid network calls.

## Decision Rules & Guardrails

1. **Drop dominated models and keep the score floor.** Keep `--min-score` at its default so weak models that fail quickly and cheaply cannot pollute the Pareto frontier. Do not pick a model with a non-empty `dominated_by` list unless you specifically need it for a hard constraint (larger context window, image/PDF input) or cross-family diversity (for example, an unbiased second-opinion code review from a different model family than the implementer).
2. **Filter hard constraints first.** For huge diffs, logs, or multi-file sweeps, verify `limit.context` via `models-dev`. For screenshot or PDF inspection, verify `modalities.input` includes `image` or `pdf`. Always require `tool_call: true` for tool-using subagents because high benchmark scores cannot compensate for truncated context or missing tool/media support.
3. **Escalate once on failure.** Start at the lowest Pareto-optimal point that fits the task. If a subagent loops, misses requirements, or stalls, escalate one tier up (or raise reasoning effort) instead of retrying on the same weak model because repeating the same failing prompt on an underpowered model wastes tokens and turns.
4. **Fail open when offline or unindexed.** `rank-models.sh` falls back to stale cache automatically when a refresh fails. If a brand-new model is not yet indexed or no cache exists, fall back to the harness's semantic tier or the active session model rather than blocking the task because missing benchmark metadata must never stall real work.
