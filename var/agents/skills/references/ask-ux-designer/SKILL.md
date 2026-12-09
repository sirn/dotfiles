---
name: ask-ux-designer
type: reference
description: Use when the user asks to consult, research, or check what prominent UX designers, design engineers, or usability researchers say in public posts about a UI, UX, interaction, animation, accessibility, or design-system question.
---

# Ask UX Designer

Consult public posts, articles, recipes, and usability studies by Diego Haz, Emil Kowalski, and other prominent UX designers and design engineers, then synthesize a concrete recommendation with verified citations and trade-offs.

Load [references/designer-roster.md](references/designer-roster.md) to select the best practitioners and verified domains for the topic.

## Workflow

### 1. Check Local Designer Skills First

Before querying the web, check whether an already-installed skill covers part of the question so you reuse curated local guidance before spending search calls:

| Topic | Local Skill |
| --- | --- |
| Diego Haz optical geometry, tabs, safe polygon, OKLCH contrast, CSS perf | `diegohaz-design-polish` |
| Emil Kowalski UI polish, motion, gestures, choreography, mobile touch | `emil-design-eng`, `animate`, `choreograph`, `gestures`, `mobile-native` |
| Apple fluid motion, springs, translucency, HIG craft | `apple-design` |
| Visual direction, audits, anti-slop rules, layout invariants | `impeccable`, `slopstrap-anti-slop`, `web-design`, `modern-web-guidance` |

Always run fresh public-post searches when the user asks for recent posts, citations, viewpoints beyond local skills, or broader UX practitioner consensus, because local skills are static summaries without live URLs.

### 2. Select 2 to 4 Practitioners by Domain

Pick practitioners from [references/designer-roster.md](references/designer-roster.md) that match the question's domain:

- Micro-interactions, motion, drawers, toasts, popovers: Emil Kowalski, Rauno Freiberg, Jakub Krehel, Benji Taylor, Diego Haz.
- Accessible components, keyboard navigation, focus, ARIA, CSS geometry: Diego Haz, Devon Govett, Sara Soueidan, Adrian Roselli, Heydon Pickering.
- CSS layout, defensive responsive design, color, visual hierarchy: Ahmad Shadeed, Josh W. Comeau, Adam Argyle, Andy Bell, Steve Schoger.
- Forms, onboarding, checkout, navigation, information architecture, tables: Adam Silver, Nielsen Norman Group, Baymard Institute, Luke Wroblewski, Vitaly Friedman.

### 3. Search Public Posts by Domain

Use whatever web search and content-fetching tools your runtime provides (for example, built-in web search with domain filters, `site:<domain>` queries, or `exa`).

- Scope queries to the verified domains in [references/designer-roster.md](references/designer-roster.md) and ignore generic SEO listicles or content farms, because open-web results repackage advice without original research, measurements, or context.
- Do not query `x.com` directly, because search tools and extractors commonly block `x.com` or return empty results. For practitioners who post heavily on X (such as Diego Haz), search their public cross-posted feeds and code artifacts on `linkedin.com`, `threads.com`, `bsky.app`, `codepen.io`, `ariakit.com`, `preview.ariakit.com`, and `github.com`.
- Fan out queries by domain group when a question spans multiple areas:
  - Motion and interaction craft: search `emilkowal.ski`, `rauno.me`, `interfaces.rauno.me`, `jakub.kr`, `benji.org`, `paco.me`.
  - Diego Haz and headless UI / accessibility: search `ariakit.com`, `preview.ariakit.com`, `linkedin.com`, `threads.com`, `codepen.io`, `react-spectrum.adobe.com`, `sarasoueidan.com`, `adrianroselli.com`, `inclusive-components.design`.
  - CSS craft and layout: search `ishadeed.com`, `defensivecss.dev`, `joshwcomeau.com`, `nerdy.dev`, `piccalil.li`, `refactoringui.com`.
  - Forms, usability, and enterprise UX: search `nngroup.com`, `baymard.com`, `adamsilver.io`, `lukew.com`, `smashingmagazine.com`.
- Review snippets or highlights first, then fetch full page contents only for the 2 to 4 highest-signal primary posts when snippets omit exact timings, measurements, or caveats, so you avoid flooding context with low-value pages.

### 4. Synthesize the Answer

Structure every response in this exact order so the user gets an actionable answer before the supporting evidence:

1. Direct recommendation tailored to the user's actual interface and constraints.
2. Practitioner viewpoints: group by designer or research org, stating the exact rule, measurement, or reasoning alongside the verified post title and URL retrieved in this session.
3. Consensus and trade-offs: highlight where practitioners agree and where they genuinely disagree (such as OS conventions or density vs clarity).
4. Gaps: state explicitly if no primary public post was found on a sub-question rather than guessing or inventing a citation.

## Rules and Common Mistakes

| Mistake | Fix |
| --- | --- |
| Searching `x.com` directly (`site:x.com` or `x.com` domain filter) | Search practitioner blogs, `linkedin.com`, `threads.com`, `bsky.app`, `codepen.io`, and official docs (`ariakit.com`, `react-spectrum.adobe.com`) |
| Citing generic SEO listicles or content farms | Scope searches to verified primary practitioner and research domains in [references/designer-roster.md](references/designer-roster.md) |
| Citing URLs or quotes from memory | Cite only URLs, titles, and claims verified via search results or local skill files in the current session |
| Fetching full page text for dozens of search hits | Triage snippets first, then read full contents for only the 2 to 4 best primary URLs |
| Presenting one designer's opinion as universal law | Contrast at least two perspectives when trade-offs exist (for example, visual polish vs accessibility or mobile vs desktop) |
