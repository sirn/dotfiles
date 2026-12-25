---
name: code-cleanup
description: Find and fix surface hygiene, redundancies, non-idiomatic code, dead code, unnecessary complexity, policy-violating comments, implicit state machines, and direct or transitive dependencies replaceable with standard library or small custom code. Use when asked to clean up, simplify, strip bad comments, remove dead code, spot implicit state machines, audit replaceable dependencies, or address code-quality findings directly.
---

Apply small, behavior-preserving fixes in place and report implicit state machines or replaceable dependencies that require a wider refactor.

## Modes

Choose the mode from the user request and default to Focused. Each mode controls what you edit in place versus what you only report, so cleanup matches the user's risk tolerance without silently hiding structural findings.

- Focused (default): Clean the requested files, diff, or subsystem. Apply safe in-place fixes, including local private state-machine cleanup and trivial direct dependency removals when testable locally, and report every broader state-machine or dependency finding.
- Diff: Clean only current working-copy changes.
- Opportunistic: Clean nearby low-risk issues inside the targeted subsystem.
- Conservative: Remove only obvious dead code, redundant code, policy-violating comments, and simple non-idioms. Report implicit state machines and replaceable dependencies instead of changing them.
- Analysis-only: When the user asks to inspect, identify, or audit without edits, run the full mapping pass and report every evidenced finding and proposed fix without modifying files.

## Process

### Step 1 - Identify Scope

Run `jj diff -s` to list changed files and `jj diff -- <path>` to inspect specific paths when working on uncommitted changes, or focus directly on user-specified files or subsystems. Determine the active mode from the request before reading files so discovery stays bounded to the target area. Include relevant package manifests and lockfiles in scope when inspecting imports or repository directories so dependency findings rest on primary graph evidence.

### Step 2 - Map Cleanup Opportunities

Stay read-only during mapping so discovery never mixes with partial edits. Trace real callers, types, invariants, and lockfile edges, cite exact `file:line` locations, and distinguish recurring patterns from one-offs. Read `martin-fowler-code-smells` and flag relevant Fowler smells as heuristics (for example Duplicated Code, Lazy Element, Speculative Generality, Middle Man, Long Function, Temporary Field, Primitive Obsession, and Repeated Switches). Skip style issues that the project linter or formatter already enforces because manual style edits fight automated tooling and add noise.

#### Redundancies and dead code

Flag code that repeats work, restates invariants, or can never run:

- Redundant defensive guards that restate invariants already guaranteed by callers or types (for example testing `arr is not None and len(arr) > 0` when the caller always passes a non-empty list).
- Single-use intermediate variables that only rename an expression (for example `is_valid = check(x)` followed immediately by `if is_valid:` -> `if check(x):`).
- Duplicate logic blocks differing only by a constant or small parameter that can share one local helper.
- Unreachable branches after early returns, throws, or exhaustive matches.
- Unused imports, variables, functions, parameters, struct fields, and commented-out code left after edits.

Example (redundant guard, renaming variable, and unreachable branch -> flat direct code):

```python
# Bad: empty-list guard duplicates the loop fallback, single-use alias, dead call
def first_active(items: list[Item]) -> Item | None:
    if len(items) == 0:
        return None
    for item in items:
        is_active = item.active
        if is_active:
            return item
            log_match(item)
    return None

# Clean: drop redundant guard, inline alias, and remove unreachable call
def first_active(items: list[Item]) -> Item | None:
    for item in items:
        if item.active:
            return item
    return None
```

#### Non-idiomatic code and unnecessary complexity

Flag control flow and abstractions that obscure simple behavior:

- Verbose manual equivalents of established language idioms (for example manual index loops where `for...in`, iterators, or comprehensions are standard).
- Collapsible conditionals (for example `if x == True:` -> `if x:`, redundant boolean returns, or deeply nested `if` chains that flatten with guard clauses and early returns).
- Unnecessary abstractions and premature generalization (for example a generic wrapper, hook, or strategy interface with only one caller and one implementation).

Example (deep nesting, redundant boolean comparison, and single-use wrapper -> flat guard clauses):

```go
// Bad: deep nesting, boolean comparison, and single-caller pass-through helper
func canPublish(user *User, doc *Doc) bool {
	if user != nil {
		if user.Active == true {
			if doc.OwnerID == user.ID {
				return true
			}
		}
	}
	return false
}

func checkPublishAllowed(u *User, d *Doc) bool { return canPublish(u, d) }

// Clean: guard clauses and one direct function
func canPublish(user *User, doc *Doc) bool {
	if user == nil || !user.Active {
		return false
	}
	return doc.OwnerID == user.ID
}
```

#### Implicit state machines

Identify lifecycles encoded implicitly across flags, nullable fields, or ad-hoc branching instead of an explicit state type and transition function. Cite the participating variables, the impossible state combinations they permit, and the scattered sites that inspect or mutate them. Look for these concrete signals:

- Correlated booleans, nullable fields, or sentinel values tracking phases (for example `isLoading`, `isLoaded`, `hasError`, and `data`, or `connected`, `reconnecting`, and `closed`), because `n` independent booleans create `2^n` combinations when only a few states are valid.
- Phase-scoped fields (Fowler's Temporary Field) stored flat on one mutable struct (for example `error` populated only on failure, `retryAt` only during backoff, or `token` only after authentication) instead of hanging off explicit state variants.
- Scattered `if`/`else` guards or direct status writes (`status = "done"`, `ready = true`) spread across methods or callbacks to infer or advance phase, rather than one explicit enum or tagged union with centralized transition logic.
- Implicit call-order rules between methods or handlers (for example requiring `init()` before `start()`, or breaking silently when `close()` runs twice or an event arrives mid-transition) enforced only by fragile mutation order or scattered runtime checks.

Separate local state machines from cross-boundary ones before planning edits. When the state stays private inside one module or component with no change to exported types or serialized wire and storage formats, mark it eligible for an in-place fix in Focused or Opportunistic mode by replacing the ad-hoc flags with an explicit local enum or tagged union and transition table or switch. When making the state machine explicit changes public types, serialized formats, database schemas, or multiple modules, do not rewrite it in place. Record the exact fields, invalid combinations, transition sites, and proposed explicit states and transitions in the report, and recommend `code-plan`.

Example (implicit flags with temporary fields -> explicit tagged union):

```ts
// Bad: 8 boolean combinations and fields valid only in one phase
type Conn = {
  connected: boolean;
  reconnecting: boolean;
  closed: boolean;
  socket?: Socket;
  retryAt?: number;
  lastError?: Error;
};

// Explicit: only valid states exist, and each phase owns its fields
type ConnState =
  | { kind: "connected"; socket: Socket }
  | { kind: "reconnecting"; retryAt: number; lastError: Error }
  | { kind: "closed" };
```

#### Replaceable dependencies (direct and transitive)

Audit every direct and transitive dependency relevant to the scope to find packages whose real usage can be replaced by the language standard library or small, self-contained custom code. Inspect manifests, lockfiles, and actual import sites instead of guessing from package names. For repository or manifest scopes, inspect the dependency tree directly (for example `package.json` with `npm ls`, `pnpm why`, or `bun pm ls`, `Cargo.toml` with `cargo tree`, `go.mod` with `go mod graph` and `go mod why`, `pyproject.toml` with `uv tree`, or `flake.lock`). For file-scoped cleanup, trace every external import in the target files back to its manifest entry and transitive subtree in the lockfile.

Flag a direct dependency as replaceable when any of these conditions hold:

- It is a micro-utility or thin wrapper replaceable in roughly 5 to 50 lines of plain local code or already covered by the target runtime's standard library (for example trivial string, array, or object helpers, `is-odd`, `left-pad`, `ms`, `clsx`, `classnames`, `rimraf`, `mkdirp`, simple debounce, throttle, retry, or sleep helpers, basic ANSI color wrappers, or tiny 2 to 3 flag CLI parsers).
- It is a heavy toolkit imported only for one or two tiny helper functions (for example pulling in `lodash`, `ramda`, `moment`, `date-fns`, or a broad utility suite just for one formatting or collection call).
- It is an obsolete polyfill or backport for APIs that the project's declared minimum language or runtime version already provides natively (for example `node-fetch`, `abort-controller`, `object.assign`, or old typing backports).

Flag a transitive dependency as replaceable when any of these conditions hold:

- A replaceable direct dependency drags it in, so replacing that direct dependency removes the entire transitive subtree. Always cite the full chain (`direct -> ... -> transitive`) and the count of eliminated packages.
- Default features, optional extras, or broad umbrella imports on a direct dependency pull in unused or trivial transitive packages that disappear when narrowing features (for example `default-features = false` in Cargo or a narrower package import) alongside a small local helper.
- A direct dependency drags in duplicate or overlapping transitive stacks (for example a second HTTP client, regex engine, date library, or polyfill tree) that small custom glue or an already-installed project dependency can remove.

Do not recommend replacing dependencies that implement security-critical or specification-heavy domains with custom code. Keep external dependencies for cryptography, TLS, password hashing, authentication, OAuth, JWT validation, constant-time primitives, complex parsers and codecs (HTML, XML, SQL, YAML, TOML, Markdown, PDF, image, audio, or video formats), IANA timezone databases, Unicode segmentation and normalization, database drivers, async runtimes, and cross-platform OS or FFI abstractions because hand-rolling those domains creates vulnerabilities and long-term maintenance debt.

Conversely, flag custom code under this pass when it reinvents the language standard library, duplicates a core dependency already installed in the project, or hand-rolls one of the security-critical or specification-heavy domains listed above without an explicit user request or documented constraint (license, binary size, or target platform).

Apply dependency removal in place only in Focused or Opportunistic mode when replacing a direct dependency with standard library calls or small local code (under roughly 50 lines), every caller across the repository is inside scope, no exported public types expose the removed package, and the manifest, lockfile, build, and tests update cleanly offline without regressions. For all transitive-only chains, feature-flag changes with broad impact, cross-repository callers, public API exposure, lockfile edits needing network resolution, or Conservative mode, report the finding instead of editing. Include the full dependency chain (`direct -> ... -> transitive`), exact call sites, standard library or custom-code replacement sketch, and count of direct and transitive packages eliminated, and recommend `code-plan` for structured migration.

Example findings and contrast:

- Replaceable direct: `ms` imported once in `src/cache.ts:4` for `ms("5m")`. Replace with a `300_000` constant or a 10-line duration helper to eliminate 1 direct package.
- Replaceable transitive via direct utility: `tiny-retry` -> `lodash.isplainobject` + 6 polyfill packages used only for 3 retries in `src/client.ts:42`. Replace with a 15-line backoff loop to eliminate 1 direct and 7 transitive packages.
- Replaceable transitive via default features: `reqwest` (default features) -> `hyper-tls` -> `native-tls` -> `openssl-sys` when the project already uses `rustls`. Switch to `default-features = false` with `rustls-tls` to remove the duplicate TLS stack.
- Keep external (do not flag for custom code): `jsonwebtoken` or `serde_yaml`, because signature validation and full YAML parsing carry security and specification edge cases.

#### Hygiene and artifacts

Flag surface defects that clutter code or diffs:

- Spelling typos, grammatical errors in user-facing text or identifiers, and naming mismatches against local conventions.
- Whitespace or newline noise, missing final newlines, and leftover merge markers.
- Ad-hoc debug statements (`print()`, `console.log()`, `dbg!()`).
- Out-of-scope edits accidentally included in the diff.

Example (debug logging and internal identifier typo -> clean code):

```ts
// Bad: leftover debug print and misspelled internal helper name
function loadUserProflie(id: string) {
  console.log("DEBUG load", id);
  return fetchUser(id);
}

// Clean: fix internal typo and remove debug output
function loadUserProfile(id: string) {
  return fetchUser(id);
}
```

#### Comment hygiene

Per the project commenting policy, comments exist only to capture why not (non-obvious decision rationale, rejected alternatives, or external constraints). Report every violating comment with `file:line`, the comment text, and its category:

- Describes what or how: restates code, function names, type signatures, counts, or obvious mechanics (for example `// Returns the user` on `function getUser()`).
- Narrative or changelog: step-by-step narration, work history, "replaced x with y", "previously we...", or changelog blocks.
- Decorated: inline borders or banners like `// --- Title ---`, `# ==== Title ====`, or `/* ===== */`. Reduce these to `// Title`, or strip them when obvious.
- Filler and boilerplate: `Note:`, `Important:`, or `NB:` prefixes adding nothing, filler words (`simply`, `just`, `basically`), over-detailed docstrings on trivial functions, or built-in and standard library explanations.
- Stale: commented-out code, orphaned TODOs, references to deleted constructs or removed behavior, or transitional and legacy markers.
- Ungrounded context: assumes private session or diff context without naming the referent (for example "matches the other handler", "workaround for the bug", "must run before init", or "kept for compatibility").

Apply one of four actions to each comment:

- Strip the comment completely when it carries no why-not rationale.
- Trim to the rationale when a why-not reason sits inside a violating comment.
- Ground a kept constraint or workaround comment to the concrete file, symbol, invariant, or issue when the codebase supports it, or strip it if no referent exists. Never add new comments to self-evident code.
- Keep comments that record a genuine constraint or rejected alternative, even when terse.

Never strip license or copyright headers, shebangs, editor modelines, language or tooling pragmas, region markers, i18n message comments, or configuration-file comments that explain setting meanings because those comments carry legal, runtime, or tooling behavior rather than code narration.

Example (strip, trim, ground, and keep actions):

```go
// Strip (describes what): returns the user by ID
// Strip (changelog): replaced legacy map lookup with cache lookup
// Strip (decorated banner): ==== Fetch User ====
// Trim (buried rationale): Note: simply retries once because upstream drops idle sockets after 60s
// Ground (ungrounded): workaround for the bug
// Keep (constraint): Load before TLS init; otherwise Go ignores custom root CAs (see crypto/x509.SystemCertPool).

// Clean result:
// Retries once because upstream drops idle sockets after 60s.
// Workaround for upstream issue #412: reset deadline before reusing pooled conn.
// Load before TLS init; otherwise Go ignores custom root CAs (see crypto/x509.SystemCertPool).
```

### Step 3 - Partition Findings and Run Baseline Checks

Partition every evidenced finding into two lists so structural and dependency insights are never dropped silently when they fall outside safe in-place edits:

- Apply in place: safe, behavior-preserving fixes matching the active mode (surface hygiene, comment hygiene, dead code, redundancies, non-idiomatic code, simple simplifications, local private implicit state machines, and trivial locally testable direct dependency replacements).
- Report without editing: cross-boundary implicit state machines, replaceable direct or transitive dependency chains outside the safe in-place threshold, risky hand-rolled reimplementations needing a new dependency, and any category excluded by Conservative or Analysis-only mode.

Discard speculative items that lack direct code, caller, or lockfile evidence because unverified cleanup risks breaking subtle behavior. Align every planned edit with existing project patterns rather than outside preferences so the cleaned code matches the rest of the repository. If edits will be applied, read `code-check` to detect project test, lint, and format commands, then run targeted baseline checks on the current diff before modifying any file so pre-existing failures stay distinct from regressions.

### Step 4 - Apply Fixes and Stop at Diminishing Returns

Read each target file before editing, apply one logical cleanup per step so regressions stay easy to isolate and revert, and preserve public behavior, API signatures, serialized formats, and test expectations. Strip or trim policy-violating comments per Step 2 while keeping all exempt categories. When refactoring a local implicit state machine or replacing a trivial direct dependency in place, add or update targeted unit tests covering the state transitions or custom helper boundary cases if existing tests miss them. Run the narrowest meaningful test or lint command after each logical cleanup. If a fix fails twice, stop and report because repeated failures show the cleanup is not as safe or isolated as assumed.

Halt cleanup once diminishing returns arrive:

- Remaining items are speculative or lack direct evidence.
- Remaining fixes require risky, cross-cutting refactors.
- Remaining changes depend on product, API, or dependency decisions beyond the request.
- Further edits add churn without maintainability value.

### Step 5 - Run Final Checks and Report

When files changed, re-run the baseline test and lint commands fresh, read the full output and exit code, and run the project formatter if configured. Deliver a concise report with these sections:

- Scope: targeted files or diff and active mode.
- Cleanup applied: each edit with a short before/after summary (omit in Analysis-only mode).
- Implicit state machines identified: every evidenced finding (fixed or deferred) with `file:line`, involved flags or fields, impossible states, scattered transition sites, and proposed explicit states and transitions.
- Replaceable dependencies identified: every evidenced direct and transitive finding (fixed or deferred) with the dependency chain (`direct -> ... -> transitive`), call sites, standard library or custom-code replacement sketch, and count of direct and transitive packages eliminated.
- Test and lint results: exact commands run and observed results.
- Deferred and remaining items: unfixed findings with rationale and handoff recommendation (`code-plan` for cross-module refactors, public state-machine redesigns, or complex dependency migrations, and `code-debug` for runtime failures).

## Guardrails

- Preserve public behavior, API signatures, serialized formats, and test outcomes because cleanup edits must stay safe to review and merge without functional regressions.
- Stay strictly inside the defined scope because unrelated edits muddy diffs and introduce unreviewed risk.
- Do not delete code or remove dependencies unless caller analysis, lockfile inspection, and build or test evidence support removal (or the user explicitly asked) because dynamic dispatch, reflection, or indirect runtime lookups can hide callers.
- Never recommend replacing security-critical or specification-heavy dependencies (cryptography, authentication, complex parsers, timezone databases, Unicode, or protocol drivers) with custom code because hand-rolling those domains introduces vulnerabilities and maintenance debt.
- Strip only policy-violating comments and preserve genuine why-not rationale plus the exempt categories in Step 2 because removing legal, pragma, or constraint comments breaks tooling or hides non-obvious invariants.
- Hand off cross-module refactors, public-API state-machine redesigns, and complex dependency migrations to `code-plan`, and runtime failures to `code-debug`, because `code-cleanup` owns bounded in-place fixes and structured reporting rather than multi-step architecture changes.
- Do not invoke other skills directly. Read only `martin-fowler-code-smells` and `code-check` so cleanup stays bounded and does not spiral into unrelated workflows.
