---
name: code-plan
description: Create actionable plans before modifying code for feature/fix implementation, targeted refactoring (plan-only), API contracts, or database schema/migration design. For small in-place cleanup, use `code-cleanup` instead.
---

Generate a concise, actionable plan based on codebase inspection and official documentation. Do not apply code changes unless explicitly asked because planning stays read-only so the user can review tradeoffs before edits begin. When requirements or direction are still open and comparing prototypes or multiple approaches would help, use `code-explore` first; once a plan is approved, hand off execution to `code-implement`.

## Process

### Step 1 - Identify Scope & Context

- For working-copy changes, run `jj diff -s` (and `jj diff -- <path>` to narrow scope).
- Inspect affected files, tests, call sites, dependency edges, and existing conventions directly because plans built from assumptions break during execution.
- Clarify expected behavior, constraints, non-goals, and verification criteria when requirements are ambiguous because unresolved ambiguity forces guesswork into the plan.

### Step 2 - Apply Domain Design References

Consult local design references when they apply so the plan aligns with local architectural principles:

- **Modules, interfaces, or abstractions**: Read `john-ousterhout-software-design` (deep modules, information hiding, pull complexity downward, "better together or better apart", define errors out of existence).
- **Refactoring**: Read `martin-fowler-code-smells` (match smells to primary fixes; treat smells as heuristics and skip what tooling already enforces). Prefer deleting or inlining code over adding layers, identify characterization tests needed first, and break into small behavior-preserving steps with verification after each.
- **Business logic, APIs, or schemas**: Read `martin-fowler-eaa-patterns` (domain-logic and data-source patterns; Remote Facade + DTO across process/network boundaries only; O/R mapping patterns for hierarchies, associations, and N+1 avoidance).

### Step 3 - Research, Risk Check & Decomposition

- Verify external library, protocol, or database/ORM constraints against official docs (note version requirements and pitfalls) so the plan does not rely on stale or nonexistent APIs.
- Evaluate simplicity first: consider no-code, deletion, or minimal viable scope before adding abstractions, fields, or endpoints because every extra layer adds maintenance cost and regression risk.
- Model multi-phase lifecycles explicitly: represent lifecycle phases as an explicit enum or tagged union with phase-scoped payloads and centralized transitions instead of adding correlated boolean flags (`isLoading`, `isReady`, `hasError`) or nullable temporary fields. When planning a refactor handed off from `code-cleanup`, preserve serialized wire and storage formats or include an explicit migration step.
- Scrutinize new and existing dependencies: prefer the language standard library or roughly 5 to 50 lines of local code over adding a new package, and inspect the transitive dependency tree (including default features or optional extras) before proposing any dependency. Keep external dependencies for security-critical and specification-heavy domains (cryptography, TLS, authentication, complex parsers and codecs, timezone databases, Unicode, database drivers, async runtimes, and OS or FFI abstractions).
- Go deep, not wide: trace the exact invariants, callers, data flow, and real failure modes of the requested change thoroughly instead of widening into adjacent refactors, unrelated cleanup, or invented problems that cannot occur under actual callers or constraints, because scope creep and speculative guards waste effort and muddy the design.
- Right-size each step to the smallest independently testable deliverable so each step carries a concrete verification command rather than bundling unrelated work or splitting trivial scaffolding.
- Identify up to five high-likelihood edge cases or failure modes actually implied by the requirements and real callers (inputs or conditions that silence in a spec does not excuse breaking; omit padding or hypothetical scenarios that do not apply) and pin each one to a test in the step that owns that code so critical invariants are tested explicitly without inflating scope.
- For production-bound changes, flag material risks: security/authz, data loss, migration/backfill hazards, breaking contract changes, and rollback safety so irreversible hazards are caught before code is written.

Examples (explicit state design and dependency choice):

- State design (avoid -> prefer): Avoid adding `isConnecting: bool`, `isConnected: bool`, and `retryAfter: Option<Instant>` to an existing struct. Plan an explicit `SessionState` enum (`Disconnected`, `Connecting`, `Connected(Socket)`, `Backoff { retry_after: Instant, err: Error }`) with one transition method and explicit serialization mapping if persisted.
- Dependency choice (avoid -> prefer): Avoid adding `lodash` for one `debounce` call or enabling default features that drag in a second TLS or HTTP stack (`direct -> transitive-a -> transitive-b`). Plan a small local helper or `default-features = false`, while keeping vetted external packages for domains like JWT verification or SQL and YAML parsing.

### Step 4 - Self-Review Before Reporting

Before delivering the plan, check it inline against four criteria so gaps and drift are caught before implementation starts:

- **Requirement coverage**: Every stated requirement maps to a concrete step.
- **Step clarity and proportion**: Every step gives the decisions an implementer cannot make alone (exact file paths, signatures/types, pinned values, test assertions, and verification commands). Remove vague placeholders ("TBD", "handle edge cases", "add appropriate validation"), and avoid turning the plan into a full-code transcript (include code bodies only for algorithms the signature and tests do not determine) so implementers have concrete decisions without brittle copy-paste prose.
- **Interface consistency**: Symbol names, parameter lists, and return types match across every step's `Consumes` and `Produces` declarations.
- **Scope discipline**: Every step and `Review Focus` item addresses a real requirement or verified codebase constraint rather than widening scope or inventing problems that do not exist.
- **Edge-case coverage**: Every item in `Review Focus` is tied to a specific step's test.

### Step 5 - Report

Present only the sections relevant to the task:

1. **Context & Constraints**: Relevant files, conventions, integration points, and external doc constraints.
2. **Simplicity & Tradeoffs**: Simpler alternatives considered (including standard library or small local code vs. external dependencies and explicit state representations), design choices, and assumptions.
3. **Design**: Module boundaries, API shapes, or schema/migration details as needed.
4. **Review Focus**: Up to five high-likelihood edge cases or failure modes implied by the requirements, naming the condition, expected behavior, and owning step/test.
5. **Risks & Mitigations**: Security, data integrity, compatibility, or rollback hazards.
6. **Step-by-Step Plan**: Numbered concrete steps with target files, explicit `Interfaces` (`Consumes` / `Produces` signatures or contracts when steps span multiple files or tasks), verification commands with expected pass signal, and stop/rollback points.
