---
name: code-explore
description: Explore open-ended problems by comparing genuinely distinct approaches with concrete previews, throwaway prototypes in tmp/, or sibling Jujutsu spikes before committing to a plan. Use when requirements, UX, APIs, CLIs, or architecture are unsettled, or when the user asks for options, variations, or a spike.
---

Explore an open problem by putting 2 to 3 concrete, genuinely different directions in front of the user so they can judge real artifacts before committing to a plan or production build.

## Modes

Choose the lightest mode that makes the tradeoffs concrete so exploration stays fast and disposable:

- **Concrete Sketches** (default for APIs, CLIs, configs, and schemas): Show side-by-side artifacts inline, such as real call-site snippets, sample CLI invocations and output transcripts, schema shapes, or text diagrams.
- **Throwaway Artifacts (`tmp/`)**: Write self-contained prototypes, sample runners, or a standalone HTML comparison page with a switcher under `tmp/explore-<topic>/` so the user can inspect or visually compare options without modifying tracked files.
- **Codebase Spikes (sibling `jj` revisions)**: When real behavior can only be judged inside the live codebase, build each variant on its own sibling Jujutsu revision from the same base (`jj new <base> -m "Spike A: ..."`, `jj new <base> -m "Spike B: ..."`) so the user can run each option and compare diffs with `jj interdiff --from <A> --to <B>`.

## Process

### Step 1 - Ground in Context & Intent

- Inspect relevant files, existing conventions, and constraints first (`jj diff -s` for working-copy context) so every proposed direction fits the real codebase.
- Identify the user's core goal, non-goals, and constraints. Ask a clarifying question only when the answer changes what gets explored and neither the request nor the codebase answers it, so exploration stays fast without unnecessary back-and-forth.
- State any assumptions or defaults you fill in explicitly so the user can correct them immediately.

### Step 2 - Design 2 to 3 Distinct Directions

- Propose 2 to 3 genuinely different approaches that vary on meaningful axes (architecture, ergonomics, abstraction boundary, interaction model, or operational tradeoff). Drop weak options instead of padding with strawmen because weak alternatives waste review time and distort the choice.
- If there is genuinely only one sensible approach, say so plainly and explain why alternatives do not fit rather than manufacturing fake choices that slow down the decision.
- Ground every option in the same realistic scenario or dataset from the project so comparisons stay apples-to-apples.

### Step 3 - Build Concrete Previews or Spikes

- Show concrete artifacts instead of abstract descriptions whenever seeing or running an option clarifies the choice faster than reading prose.
- Keep spikes explicitly throwaway: skip production hardening, exhaustive error handling, and full test suites so variants remain cheap to produce and discard.
- For visual, layout, or interactive UI decisions, build a standalone HTML preview under `tmp/explore-<topic>/` (side-by-side view or live switcher) so the user can compare visually in a browser without polluting the source tree.
- For sibling `jj` spikes, read the `jujutsu` skill first and branch every spike from the exact same base revision so `jj interdiff` stays clean.

### Step 4 - Present Options & Recommend

Present a concise comparison covering:

1. **Options**: Each variant with its concrete artifact, file path or `jj` revision ID, how to view or run it, what it optimizes for, and what it trades off.
2. **Recommendation**: Your pick and why, naming the specific constraint or tradeoff that tips the decision.
3. **Open Decisions**: Any remaining question whose answer would change the winning direction.

### Step 5 - Hand Off & Clean Up

- Wait for the user to pick a direction (or request a hybrid) before starting production implementation because building an unapproved direction wastes effort.
- Treat throwaway prototypes as reference material unless the user explicitly asks to keep them; do not silently promote unverified spike code into production because spikes intentionally skip hardening and tests.
- Do not abandon discarded `jj` spike revisions without explicit user confirmation (per `jujutsu` guardrails) because dropping revisions can destroy comparison work the user still wants. Clean up `tmp/explore-<topic>/` once the user is done comparing.
- Once a direction is chosen, hand off multi-step work to `code-plan` or proceed directly for small, self-contained changes.

## Guardrails

- Do not manufacture strawman alternatives just to steer toward a preferred option because fake choices waste review time.
- Do not turn throwaway spikes into production commits without explicit approval, proper tests, and cleanup because spikes intentionally omit edge-case handling.
- Do not leave scratch prototypes in tracked directories; keep disposable artifacts under `tmp/` or isolated sibling `jj` revisions so unfinished experiments never leak into real commits.
- Do not abandon, rebase, or squash `jj` spike revisions without explicit user confirmation because history rewrites can discard comparison work the user still needs.
