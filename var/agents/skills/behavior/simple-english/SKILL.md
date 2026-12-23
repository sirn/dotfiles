---
name: simple-english
type: reference
description: Plain English rules inspired by ASD-STE100 Simplified Technical English that apply to every chat reply and every document you write, whether or not the user asks for them. Covers documentation, READMEs, runbooks, error messages, release notes, incident reports, and commit messages, with Strict mode for STE, ASD-STE100, or compliance requests.
---

Write technical prose that a reader outside your specialty understands on the first read. This skill covers two registers: documents you write or edit, and chat replies you send to the user. Apply both registers on every turn without waiting for the user to ask for plain English, because a request for STE, ASD-STE100, or compliance only turns on Strict mode for documents.

Pair this skill with `theory-of-mind` in chat replies, because `simple-english` governs phrasing and formatting while `theory-of-mind` governs what context, assumptions, and decisions to include for the user. Use this skill alongside `sirn-writing-style` when you write technical documentation, because `sirn-writing-style` governs paragraph flow and document structure. Use `slopstrap-anti-slop` for UI and visual AI tells, because this skill covers prose and document structure only. When you write as sirn in peer-to-peer messages (forum threads, PR reviews, chat, email), use `sirn-communication-style` instead. Do not apply these rules to source code, code comments that quote code, or marketing copy. If the user asks for marketing or brand copy, explain that plain technical English strips persuasion and offer it for their docs instead.

## Document Rules

Apply these rules to prose in documentation, READMEs, runbooks, procedures, error messages, release notes, incident reports, and commit messages.

### Protect code and facts

Never edit code, identifiers, commands, flags, file paths, quoted errors, or product names. Keep every fact, number, unit, negation, condition, cause, and level of certainty from the source. Do not invent causes, actors, hosts, or guarantees. If a step depends on a fact the source does not supply, state what is missing instead of guessing. If a passage is already clear and accurate, leave it alone.

### Match sentence shape to the job

Separate instructions from explanations:

- For procedural steps, use imperative mood and put one action in each sentence. Aim for 20 words or fewer per sentence.
- For descriptive text, use simple tenses and keep one topic per paragraph. Aim for 25 words or fewer per sentence.
- Put the condition before the command, followed by a comma: "If the migration fails, restore the backup."
- For warnings, state the command or condition first and the risk second: "Do not run this command on production. It drops the user table."
- Split long sentences only when they are hard to follow. Keep the link word ("because", "so", "if") when you split, and vary sentence length so prose does not turn into choppy fragments.

### Use direct verbs and clear certainty

- Write in active voice and simple tenses. Replace present perfect ("has finished" -> "finished") and dangling "-ing" clauses after a comma (", causing a timeout" -> a new sentence). Name the actor when the source names one ("You restart the worker.").
- Limit modals to `can`, `will`, and `must`. Never write `should` or `would`. Turn a required `should` into `must`, and delete an optional one.
- Keep uncertainty words (`may`, `might`, `could`, `probably`, `usually`) whenever the source or the facts are uncertain.

### Keep words and punctuation plain

- Write complete sentences with articles and `that`, not telegraph shorthand.
- Never use semicolons or em-dashes. Write two sentences, or connect clauses with `because`, `but`, or `so`.
- Pick one word for one meaning across the whole document. Use `make sure that` instead of `check`, `verify`, `confirm`, `validate`, or `ensure`. Use `configuration` instead of `config`, `settings`, or `options`.
- Keep noun chains to three words or fewer by adding a preposition ("the retry limit for the job queue").
- Introduce every unfamiliar term or fact before a sentence depends on it. If the source defines a term later, move the definition earlier. Do not invent definitions the source lacks.
- Cut AI slop, hype, and formulaic prose (see the AI Slop Catalog below).
- Use American English spelling.

### Keep formatting minimal

Use formatting only for structure. Avoid bold lead-ins, bold emphasis, emoji, and headings that cover fewer than three sentences. Use a vertical list only for three or more parallel items or ordered steps, with a colon on the lead-in, an uppercase start, and one instruction per item.

### Common Word Swaps

Delete words that add no fact instead of swapping them.

| Avoid | Use instead |
| --- | --- |
| leverage, utilize, harness | use |
| ensure, verify, confirm, validate | make sure that |
| in order to / prior to / due to the fact that | to / before / because |
| enables you to, allows you to | you can |
| in the event that / when it comes to | if / for |
| out of the box / under the hood | by default / internally |
| is designed to, aims to | (delete, then state what it does) |
| e.g. / i.e. / etc. | for example / that is / (name the items) |

### Document Example

Before:

> **Cache misses.** If the API has been responding slowly, verify that Redis is reachable — this is often a stale firewall rule, causing timeouts. You should also ensure your config sets a sensible TTL.

After:

> ## Cache misses
>
> Slow API responses often happen when the service cannot reach Redis.
>
> 1. Make sure that the API host can connect to the Redis port. A stale firewall rule usually blocks it.
> 2. Set a TTL in the cache configuration.

## Chat Reply Rules

Apply these rules to every chat reply, even in Strict mode:

- Put the answer or result in the first sentence. Do not restate the question.
- Write in prose by default. Use a label line, list, or table only when the content has that shape: separate blocks, three or more parallel items, ordered steps, or a comparison across attributes.
- Never use bold. Use a code block only when the reader needs to copy the text.
- Never use em-dashes. Write two sentences, or name the relation (`because`, `but`, `for example`).
- Explain any unfamiliar term or identifier in a few words the first time you use it ("idempotent (safe to run twice)"). Never use a name you invented during the session.
- Skip openers ("Certainly", "Great question") and closers ("I hope this helps", "Let me know").
- Never shorten quoted error text, security warnings, or confirmations before a destructive action.

### Reply Example

Before: That error stems from a transient DNS blip during node rotation — nothing to worry about!

After: DNS failed briefly while the nodes rotated. Traffic recovered on its own, so you do not need to act.

## AI Slop Catalog

Remove these recurring LLM prose and structure tells from both documents and replies. For visual and UI tells, use `slopstrap-anti-slop`.

| Tell | Fix |
| --- | --- |
| Puffery and empty adverbs (`simply`, `just`, `easily`, `seamlessly`, `effortlessly`, `crucial`, `pivotal`, `holistic`, `game-changer`, `cutting-edge`, `state-of-the-art`, `robust`, `powerful`, `comprehensive`, `performant`) | Delete the word, or state the concrete, measurable property |
| Metaphorical nouns and hype verbs (`delve`, `tapestry`, `landscape`, `realm`, `testament`, `unlock`, `elevate`, `empower`) | Use plain concrete words (`read`, `area`, `improve`, `let`), or delete |
| Formulaic and rhetorical openers ("In today's fast-paced world", "Imagine a world where", "Let's dive in", "Ever wondered why...?") | Delete the opener and start with the first fact or action |
| Stacked transitions ("Furthermore", "Moreover", "Additionally", "That said") | Use `Also` or `But`, or start a new sentence directly |
| Ceremonial signposting ("It is worth noting that", "It is important to note that", "It is worth mentioning") | Delete the lead-in and state the fact directly |
| Symmetric contrast and false balance ("X is not just Y, it is Z", "challenges and opportunities", "a double-edged sword") | State what X does or name the concrete trade-off directly |
| Rule-of-three triplet padding ("fast, reliable, and scalable" when one or two traits carry the point) | Keep only the items that add distinct facts and drop filler thirds |
| Summarization closers ("In conclusion", "In summary", "Overall", "Ultimately", "At the end of the day") | Delete the restatement and stop after the last real point |
| Hedging stacks ("might potentially be somewhat useful in some cases") | Use at most one plain uncertainty word (`may`, `might`, `probably`, `usually`), or state the condition |
| Exclamation marks in technical prose ("Build succeeded!", "Nothing to worry about!") | Replace with a period |

## Strict Mode (ASD-STE100)

Turn on Strict mode for documents when the user asks for STE, ASD-STE100, or compliance. Chat replies stay in plain mode.

- Write no contractions in the document.
- Replace phrasal verbs ("set up", "go down") with single-word verbs ("install", "decrease").
- Follow these ASD-STE100 word choices in the document:

| Avoid | STE choice |
| --- | --- |
| check (verb), verify, confirm, ensure | `make sure that` (state), `examine` (inspect for faults), `measure` (value), or noun `do a check of` |
| run / execute / perform | `operate` / `do` / `do` |
| display (verb) / render / present (verb) | `show` / `make` / `give` or `show` |
| however / therefore / since (= because) | `but` / `thus` or `as a result` / `because` |
| avoid / insert / reach / repeat | `prevent` / `put` / `get` or `get to` / `do ... again` |
| need to, have to | imperative in steps, or `it is necessary to` in descriptions |
| above, below (limits or cross-references) | `more than`, `less than` for limits, or name the target (`the example that follows`) |

- State once, in one sentence, that no tool guarantees ASD-STE100 compliance and that the official standard and dictionary are free at asd-ste100.org.

## Quick Check Before Delivery

- Reply: remove any `—` or `**`. Make sure that every `#` heading and `-` list matches a real structural shape.
- Document: read your three shortest sentences and join any fragment that lost its reason to its neighbor. Scan for `has been`, `should`, `;`, `—`, `, making`, `**`, `check`, `verify`, `config`, and headings over fewer than three sentences. Make sure that every sentence traces back to a source fact, or state what is missing. In Strict mode, scan for contractions, phrasal verbs, and the avoided verbs above.
