---
name: handoff
description: Summarize the current session for handing off to another session. Use when the user wants to end the current session and transfer context to a new session.
---

Create a handoff summary to transfer the current session context seamlessly to another session.

## Process

### Step 1 - Gather Context

- Review conversation history to identify active tasks.
- Note the current working directory, project context, and any running processes/servers.
- List uncommitted modified files using `jj diff -s` so the next session knows what working-copy state already exists before making edits.
- Capture user preferences, constraints, instructions, and recent debugging state (errors or failures) so the next session does not repeat rejected approaches or lose established constraints.

### Step 2 - Identify Command Patterns and Skills

- Record project-specific commands (build, test, lint, etc.) and custom scripts/aliases so the next agent does not waste time rediscovering the toolchain.
- Note custom agent skills used during the session (e.g., `jujutsu`, `clickup`, `context7`) because the next session starts without loaded skills and needs to know which references apply.

### Step 3 - Determine Remaining Work

- List incomplete tasks, TODOs, and next steps or planned actions.
- Identify specific files the next agent should read first and note any blockers/issues to avoid redundant codebase exploration.

## Output Format

The handoff file should follow this structure:

```markdown
# Handoff - <Timestamp>

## Current Context

- Working directory: `<path>`
- Project: `<project name and brief description>`
- Uncommitted changes: `<summary of jj diff -s>`

## What We Were Working On

<Summary of the task, feature, bug fix, or investigation in progress>

## Files to Read First

- `<path/to/file1>` - <why it is relevant>
- `<path/to/file2>` - <why it is relevant>

## Key Context & Decisions

- <Important decisions made or context discovered>
- <User constraints or preferences established>
- <Environment state worth preserving (e.g., running dev servers)>

## Recent Errors / Debugging State

- <Exact error message or test failure being investigated, or "None">

## Command Patterns & Skills Used

- `<command>` - <what it is for>
- `<skill-name>` - <custom skills the next agent should be aware of>

## What Is Left to Do

- [ ] <Incomplete task 1>
- [ ] <Incomplete task 2>
- [ ] <Next planned step>

## Blockers/Issues

- <Any blockers encountered, or "None">

---
```

## Output Location

Write to `HANDOFF.md` in the current working directory unless the user specifies a different path.

Guidelines:

- If the handoff file already exists, append a new timestamped section instead of overwriting it so prior session history stays intact.
- Keep summaries concise while ensuring enough context remains for a seamless handoff.
- Never include sensitive information (e.g., passwords, API keys, or tokens) because handoff files live on disk and may be committed or shared.
