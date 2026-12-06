---
name: slopstrap-anti-slop
type: reference
description: Use when designing, writing, or reviewing web pages, landing pages, marketing sites, dashboards, or UI components to prevent generic AI-generated aesthetics, fake social proof, decorative status dots, bento-grid templates, and buzzword copy. Derived from Mike Lacher's Slopstrap catalog; pair with impeccable and web-design.
---

# Slopstrap Anti-Slop UI and Copy Rules

Default LLM frontend output converges on one recognizable template cataloged by Mike Lacher in Slopstrap (`https://slopstrap.mikelacher.com/`, by Mike Lacher at `https://mikelacher.com`). Every rule below inverts one of Slopstrap's cataloged tells and specifies what to build instead.

Apply these rules to every web UI unless the user explicitly asks for a vibecoded aesthetic or specifies a motif in their own brand brief. Pair with `impeccable` for visual direction, `web-design` for layout invariants, `diegohaz-design-polish` for CSS geometry and interaction craft, and `simple-english` for documentation and prose.

## Visual Surface and Color

| AI Slop Tell | Build This Instead |
| --- | --- |
| Defaulting to near-black slate (`#030712`, `#080c14`) with faint grid or dot backgrounds and blurred glowing radial orbs (purple, cyan, pink, emerald) | Choose a light or dark palette grounded in the product domain, using clean solid surfaces and clear contrast hierarchy |
| Purple-to-indigo-to-cyan gradients on headlines, buttons, borders, or hero glow | Use solid high-contrast ink for headings and one deliberate solid accent color for primary actions |
| Animated rainbow text, rotating 360-degree conic border beams, hover sheen sweeps, or cursor-following radial card spotlights | Use restrained hover and focus states (`background-color`, `border-color`, `outline`) that clarify interactivity without decorative motion |
| Frosted glass (`backdrop-filter: blur()`) on every navbar, card, and banner | Use opaque surfaces with crisp contrast, reserving translucency only for genuine overlays that need underlying context |
| Thick 3px to 4px multicolored, gradient, or rainbow left accent borders on cards, stats, and callouts | Separate items with typography, spacing, or subtle 1px neutral borders, reserving semantic color strips strictly for real warning or error states |
| Low-contrast washed-out slate gray body copy (`#94a3b8` on dark or faint gray on light) | Keep body text at strong WCAG AA or AAA contrast against its actual surface |

## Typography and Emphasis

| AI Slop Tell | Build This Instead |
| --- | --- |
| Inter everywhere paired with one arbitrary italic serif word (`Instrument Serif` italic) dropped into headlines | Keep a consistent typographic voice across headings, or pair display and body fonts across complete structural roles |
| Handwritten SVG swoops, double strokes, squiggles, or rainbow marker underlines on random headline words | Communicate emphasis through direct wording, scale, weight, and placement |
| Emoji prefixes (`✨`, `⚡`, `🚀`, `🤖`) on headings, buttons, pills, or feature titles, and click or cursor sparkle bursts | Use plain labels, and add restrained icons from one cohesive icon set only where visual scanning improves |

## Components and Layout

| AI Slop Tell | Build This Instead |
| --- | --- |
| Blinking or pulsing status dots (green, purple, rainbow) next to static labels like "All Systems Operational" or "Live" with no real backend | Omit status dots completely unless bound to live health or telemetry data, and never animate decorative dots on static copy |
| Rounded eyebrow pills (`border-radius: 999px`) stamped above every section heading and micro-badge clutter ("AI-POWERED", "MOST POPULAR", "10X FASTER", "VERIFIED", "BETA") | Let section headings stand on their own, and limit badges to one factual tag per item when categorization matters |
| Cards nested inside cards inside cards, or 40px to 48px tinted glowing icon squircles above every card title | Keep surface hierarchy flat or two levels deep at most, and omit decorative icon boxes when headings already scan cleanly |
| Forcing prose or uneven content into symmetrical 3-card feature grids or asymmetrical 12-column bento grids | Pick the layout that fits the content: crisp prose, definition lists, tables, comparison rows, or real product screenshots |
| Cookie-cutter 3-tier pricing with a glowing or gradient-elevated middle "MOST POPULAR" card | Present only the real plans and constraints the user provides, using clear typography and alignment instead of hype callouts |
| Fake macOS red-yellow-green (or gray) traffic-light window dots on code blocks and mockups | Render plain code blocks with a filename or copy button, or clean framed screenshots without fake OS chrome |
| Gratuitous "Ask AI anything..." sparkle prompt bars on pages without a real AI feature | Include interactive inputs only when wired to real product functionality |

## Content, Proof, and Copy

| AI Slop Tell | Build This Instead |
| --- | --- |
| Invented or unprovable animated stat counters ("99.99% Uptime", "14.8M+ Users", "+420% MoM", "0 Incidents") | Show only sourced numbers supplied by the user or backend, and omit the stats band when no real metrics exist |
| Unverified startup logo marquees ("Trusted by innovative teams..." with OpenAI, Stripe, Vercel, YC, Linear, or placeholder brands) | Include customer logos only when the user supplies verified customer names and assets |
| Fake 5-star testimonials from synthetic personas ("Dr. Sarah Chen at NexusAI", "Marcus Vance at ApexFlow", "Elena Rostova", "Alex Rivera") | Use real attributed quotes provided by the user, or omit testimonials completely |
| Trope-heavy LLM copy: `"It's not just X — it's Y"`, excessive em-dashes, and filler buzzwords ("supercharge", "unprecedented velocity", "seamless", "mission-critical", "paradigm shift", "at scale", "effortless") | Write concrete, factual copy that states what the product does, how it works, and what happens when the user clicks |

## Common Rationalizations

| Excuse | Reality |
| --- | --- |
| "A subtle radial glow in the background makes it feel modern." | Blurred ambient orbs on dark slate are the single loudest AI-slop tell. Use solid surfaces and strong layout composition instead. |
| "An eyebrow pill above each section helps structure the page." | Repeating pills above every `<h2>` creates template clutter. Clear headings and spacing establish hierarchy on their own. |
| "The pulsing dot is just a visual accent for monitoring." | Static pulsing dots fake live telemetry. Omit them unless connected to real state. |
| "A bento grid or 3-card grid looks more SaaS and high-converting." | Generic card grids dilute real product information. Use the layout that best explains the actual product. |
| "Three window dots on the preview frame look polished." | Fake macOS traffic lights scream generated mockup. Use a plain border and real header label. |
| "Highlighting the middle pricing card helps users pick a plan." | Forced "MOST POPULAR" glow cards look manipulative unless backed by real tier framing. Keep pricing scannable and honest. |

## Pre-Delivery Audit

Before finishing any UI or landing page, inspect the HTML and CSS for every red flag below. If any item appears without an explicit user requirement, remove and replace it before replying:

1. Ambient `radial-gradient` glow blobs, grid/dot backdrops, or purple-to-cyan gradients on dark slate.
2. Any pulsing or blinking status dot not bound to live telemetry.
3. Repeated eyebrow pills above sections, sparkle emojis (`✨`, `⚡`, `🚀`), or micro-badge clutter.
4. Arbitrary italic serif words inside sans headlines or SVG marker underlines.
5. Thick colored left accent borders on cards or alerts (outside real semantic error/warning banners).
6. Nested bordered cards, glowing icon squircles, rotating conic borders, or fake macOS window traffic-light dots.
7. Forced 3-card or bento grids where prose, lists, tables, or real code/UI examples communicate better.
8. Any unverified stats, customer logos, or fake testimonials.
9. Filler copy using `"It's not just X — it's Y"`, decorative em-dashes, or hype buzzwords.

## Attribution

Adapted into anti-slop guardrails from Slopstrap (`https://slopstrap.mikelacher.com/`), created by Mike Lacher (`https://mikelacher.com`).
