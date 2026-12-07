---
name: diegohaz-design-polish
type: reference
description: Use when building, refining, or auditing web UI components, CSS geometry, optical alignment, pill buttons, concentric border radii, folder tabs, hover menus or hovercards, scrollable strips, closable tabs, forms, navigation shells, dialogs, tooltips, OKLCH dark-mode contrast, or CSS engine performance, or when polishing an AI-generated interface.
---

# Diego Haz Design Polish Reference

Comprehensive UI craft, CSS geometry, accessibility, and interaction rules compiled from Diego Haz (`@diegohaz`, co-founder of Ariakit) across his 2025–2026 X/Threads/Bluesky/LinkedIn posts, CodePen demos, `@ariakit/tailwind`, `@ariakit/ui`, and Ariakit Recipes.

Pair with `impeccable` for visual direction, `web-design` for local layout invariants, and `slopstrap-anti-slop` to eliminate generic LLM templates. Load only the focused reference file that matches your current task:

| Task / Topic | Reference File |
| --- | --- |
| Pill button `1 - pi / 4` padding and concentric icon pull | [references/pill-button-optical-padding.md](references/pill-button-optical-padding.md) |
| Multi-line icon, avatar, or dot alignment (`1lh` and `1cap`) | [references/multiline-icon-alignment.md](references/multiline-icon-alignment.md) |
| Continuous 3-regime concentric border radius | [references/concentric-border-radius.md](references/concentric-border-radius.md) |
| Outward folder-tab curves (`radial-gradient` and `:has()`) | [references/folder-tab-curves.md](references/folder-tab-curves.md) |
| Scrollable strips, hover-preserved end chevrons, and closable tabs | [references/scrollable-and-closable-tabs.md](references/scrollable-and-closable-tabs.md) |
| Pure-CSS 3D `<kbd>` keycap and flat inline key chips | [references/keyboard-keycap.md](references/keyboard-keycap.md) |
| Plain-CSS animated segmented control (Anchor Positioning) | [references/segmented-control-anchors.md](references/segmented-control-anchors.md) |
| Horizontal CSS `subgrid` forms, option groups, and errors | [references/subgrid-forms.md](references/subgrid-forms.md) |
| Touch-safe hover, settled states, and continuous hit-target bridges | [references/hover-and-hit-targets.md](references/hover-and-hit-targets.md) |
| Zero-shift bold nav links, external link icons, radio dots, switches, and `corner-shape` | [references/nav-links-and-micro-controls.md](references/nav-links-and-micro-controls.md) |
| 4-corner safe polygon, OKLCH contrast math, timings, and CSS engine performance | [references/interaction-and-color-math.md](references/interaction-and-color-math.md) |

## Core Mental Model

- Design is human-to-human empathy (Theory of Mind), whereas architecture is code-to-code structure. Automated checks can pass while a UI still fails low-vision, motor-control, keyboard, or optical perception needs.
- Think in materials, not DOM wrappers. Assign surfaces only to real materials (canvas, raised, recessed, group container) instead of creating a tonal staircase of boxes.
- Do not delegate UI implementation to a weaker model after planning with a stronger model. Most polish failures surface only during implementation and live inspection.

## 1. Optical Geometry and Alignment

- Icon + multi-line text alignment: Never use `align-items: center` on rows whose text can wrap (the icon detaches from the first line). Use `align-items: start`, center the leading graphic on the first line with `margin-block: calc((1lh - var(--size)) / 2)`, compensate horizontal padding for half-leading with `padding-inline: calc(var(--py) + (1lh - 1cap) / 2)`, and pull the graphic with `margin-inline-start: calc((1cap - var(--size)) / 2)` (or `--mx: calc(var(--py) - var(--px) + var(--my))`). Do not rely on `text-box-trim` for control boxes because it breaks `1lh` icons, `inline-flex`, `<input>`, truncation, and cross-font height parity.
- Pill buttons and round-end math: Do not use `border-radius: 999px` in radius calculations. Compute the true pill radius `--pill: calc(var(--py) + 0.5lh)` (adding border width when bordered). Pull icons concentric with the semicircular end via `--edge: calc(var(--py) - var(--px))`. Restore the corner area cut by rounded ends to text edges via `--edge: calc(var(--r) * (1 - pi / 4) * var(--r) / var(--pill))` (about `0.2146 * r` on a full pill, scaling smoothly toward `0` on small radii). Keep empty or hidden labels from shifting icon-only circular buttons, and reserve at least `calc((var(--px) + var(--px-round)) * 0.8 - 0.15em)` between a pulled icon and label (accounting for ~`0.15em` of empty SVG `viewBox` side-bearing).
- Concentric border radius (3-regime rule): Naive `parentRadius - distance` collapses to harsh `0px` squares or jumps abruptly as padding grows. Let `d = parentPadding + parentBorder + childMargin` and `R = parentRadius`:
  1. Tight (`d <= 0.5 * R`): pure concentric `R - d`.
  2. Transition (`0.5 * R < d < 2 * R`, or up to `1 * R` for pills): smoothly interpolate from `max(0.125em, R / 2)` up to `declaredRadius` (using `tan(atan2(a, b))` for cross-browser CSS length division).
  3. Roomy (`d >= 2 * R`): full `declaredRadius`. Exclude axis-only padding (`px-*`, `py-*`) and single-side borders (`border-b`) from concentric math. Give isolated components semantic radius tokens (`--radius-card`, `--radius-field`), and opt out explicitly on flush edges or viewport sidebars.
- Dialog close button alignment: Give the corner `×` button negative top and inline-end margins equal to its padding so the glyph aligns with dialog content while its hover box stays equidistant from both dialog edges.
- Inline external link icons: Render the icon via `::after` with `content: "\2060" / ""` (Unicode Word Joiner plus empty alt text) and `mask-image`. The word joiner glues the icon to the final word so it never orphans onto a new line, stays outside text underlines, and adds nothing to the accessible name.
- Pure-CSS `<kbd>` keycaps and badges: Derive keycap lip, dish gradient, and accessible ink from one `--face` variable with OKLCH relative colors and `contrast-color()` (plus `@supports` fallback), `font-size-adjust: 0.49`, `line-height: 1`, and `vertical-align: 0.08em`. For flat inline key chips and badges, use `text-box: cap alphabetic` so vertical padding does not inflate line height, reset `letter-spacing: normal` on badges, and set square `min-width` for single-digit counts.

## 2. Material Layers, Color, and WCAG Contrast

- Unified light-source physics: Raised and floating surfaces (cards, popovers, dialogs, toolbars) lighten (`ak-layer-lighten-*`) and recessed tracks or wells darken (`ak-layer-darken-*`) in both light and dark modes.
- Raised text fields in dark mode: Do not sink dark-mode inputs into darker holes. Lift inputs slightly (`ak-layer-lighten-6`) and pair them with a `3:1` boundary.
- Move checkbox WCAG 3:1 contrast to the edge: WCAG 1.4.11 requires `3:1` non-text contrast for form controls, but forcing `3:1` onto an unchecked checkbox fill produces an unnatural washed-out box. Keep the fill natural and place the `3:1` contrast (aiming `+2.5%` headroom, `4.5:1` under `prefers-contrast: more`, `1.5:1` when disabled) on the border. On saturated dark backgrounds, use a `border` rather than a `ring` so contrast does not drop below `3:1`.
- OKLCH contrast guardrails: Use `L = 0.645` as the dark/light threshold (minus `0.2` cyan bias when `c > 0.29`, `h` in `150..220`, `l > 0.45`). Floor near-black positive shifts at `L = 0.13` so dark steps stay visible. Jump surfaces out of the forbidden mid-luminance band (`0.55..0.725`, widening up to `0.2..0.9` under high contrast).
- Adaptive tinted badges: Mix semantic pigment (`~15%`) into the actual parent layer in OKLCH (`color-mix()`) as a solid contextual surface rather than translucent alpha washes, and adapt ink lightness to guarantee `4.5:1` contrast.
- Adaptive contrast and font weight: Bind a global `--contrast` (`0..100`, auto `100` in `@media (prefers-contrast: more)`) to scale edge contrast floors and button/active-link weight (`calc(500 + var(--contrast, 0))`).
- Outset indicators: When an indicator bar paints outside its parent container (over the outer canvas), compute its contrast against the outer surface rather than its immediate parent.

## 3. Hover, Menus, and Pointer Intent

- Safe polygon (4 corners + 50 ms stop delay): Never rely on raw `mouseleave`, long close delays (`500ms` makes sibling switches sluggish), or 2-corner safe triangles (which leave dead sibling items when the pointer stops and drop wide-link hovercards). Instead:
  1. Build a 4- or 5-vertex convex polygon from the pointer to all 4 corners of the open popup.
  2. Recompute the polygon on every `pointermove` so turning away exits immediately.
  3. Include polygon edges in `isPointInPolygon` (fixes Safari submenu drops).
  4. When the pointer stops inside the polygon, wait `50ms` (below the `~55ms` human drag-latency perception threshold from Deber et al., CHI 2015), then end the safe zone and replay a synthetic `mousemove` to the element under the pointer.
- Hovercard resilience: Keep hovercards open while the pointer is inside a same-origin `iframe`, while focus lives inside the popup or shadow root, or while dragging a resize handle past the edge. Support `hideOnClick` (hide on click without re-opening on jitter until pointer leave/re-enter) and `hoverOnScroll` (open hovercards when wheel scrolling moves new rows under a stationary cursor).
- Touch-safe hover with nested button guard: Gate hover styles with `@media (hover: hover)` so touch taps never stick, exclude disabled states, and exclude `:has(button:hover)` so hovering an inner action button does not light up the outer row.
- Settled states: Active tabs, checked radios, and `[aria-current]` links cannot change on click, so remove `:active` scale press feedback and hover lighting on them.
- Continuous gap hit-targets: Extend `::before` across the gap between adjacent controls in a group to stop hover flicker and dead clicks, dividing the offset by `--active-scale-x` / `--active-scale-y` so pressing a button does not shrink the hit bridge away from the gap.
- Never scroll on hover: Composite items focused via pointer hover must not call `scrollIntoView`. Only keyboard focus triggers scrolling.

## 4. Tabs, Folder Curves, and Scrollable Strips

- Outward folder-tab curves: Overlap the panel border by `1px` (`margin-bottom: -1px; padding-bottom: 9px;`) so active tab and panel merge into one surface. Paint `var(--r) x var(--r)` outward curves on `::before` and `::after` with one `radial-gradient` whose stops are softened by `±0.2px` (`-1.2px`, `-0.8px`, `-0.2px`, `+0.2px`) to remove pixel stair-stepping. Fix the overhanging first-tab curve with `.tabs:has(:first-child[aria-selected="true"])` (square panel `border-top-left-radius: 0` and set `::before { content: none; }`).
- Scrollable tab strips and carousels:
  1. Hide native horizontal scrollbars and signal overflow via CSS `mask` edge fades driven by `animation-timeline: scroll()` (with a `2px` inset tolerance because Chromium can stop `1px` short on fractional widths). Do not tint overflowing text gray because it reads as disabled.
  2. Show chevron scroll buttons only on fine pointers (`@media (any-pointer: fine)`), placed outside the `tablist` or `nav` landmark to keep Tab order clean.
  3. When scrolling hits the start or end, keep a hovered chevron rendered in a disabled, low-opacity state until the pointer leaves (using a `500ms` exit transition matching the OS double-click window) so rapid clicks never misclick the tab underneath.
  4. Set `scroll-padding-inline` large enough to clear both the fade mask and chevron buttons when keyboard focus scrolls a tab into view.
- Never hide destructive close buttons behind hover: Revealing a tab `×` button on hover places it under the user's cursor moments before a click (`~0.18s`), causing accidental closes. Always keep destructive buttons visible and enforce `min-width: 8em` on closable tabs so clicking a short title does not hit `×`. Hover-reveal is acceptable only for non-destructive menu triggers (such as `...`). Put `aria-hidden` on inline close icons inside `role="tab"`, support `Delete`/`Backspace`, move focus to the next tab (or previous if last), and animate tab add/remove widths smoothly with `interpolate-size: allow-keywords`.
- Async tab panels: Set `selectOnMove={false}` when switching tabs triggers fetches or route transitions so arrow-key browsing does not fire wasted requests. Keep disabled tabs focusable (`accessibleWhenDisabled`) so tooltips explain why they are disabled.

## 5. Navigation, App Shells, and Layout Stability

- Active nav indicator placement: Low-contrast fills or font-weight shifts alone fail low-vision users. Placing an indicator bar on the right competes with the scrollbar, and placing it flush on the left blends into the screen bezel. Give the high-contrast bar breathing room on both sides (centered halfway between nav edge and link), using `3px` thickness on light surfaces and `2px` on dark surfaces.
- Zero-shift active font weight: Reserve the active bold/medium width inside horizontal nav links with a hidden zero-height `::before` pseudo-element (`content: attr(data-text); font-weight: var(--font-weight-adaptive); height: 0; overflow: hidden; visibility: hidden;`) so selecting a link never shifts neighbors.
- Stationary sidebar toggles: Anchor the sidebar toggle button and brand in an overlay layer paired with an `aria-hidden` grid-collapsing placeholder inside the header or tab row so the toggle button never jumps away from the pointer when clicked twice. Compensate centered main-column widths so reading content stays steady, and set `scroll-padding-block` on `html` so keyboard focus never lands behind sticky headers.
- Table of contents polish: Keep active ToC links at normal font weight (highlight with surface and full ink) so multi-word titles never rewrap while scrolling. Cap indentation and rail guide bends at 3 levels, mask guide lines one gap before numbered or dot markers, and keep `aria-current="location"` silent (no live announcements).
- Breadcrumbs: Hide adjacent `/` or `>` separators on hover, focus, or open sibling popover when spacing is tight (shy separators). Offset the first breadcrumb by its start padding so text aligns with page content (disabled in scrollable trails). Use CSS Grid (`grid-auto-flow: column; grid-auto-columns: auto;`) so the longest labels truncate first while short labels stay intact, and anchor scrollable trails at the trailing end so the current page is visible without JS.
- Subpixel and scroll stability: Use `scrollbar-gutter: stable` on `html` for modal scroll locking. Floor floating popover dimensions (`Math.floor`) to prevent subpixel blur. Render carousel dots at full active size (`12x12px`) and scale inactive dots down via `scale: calc(2 / 3)` (avoiding whole-pixel width/height jitter) inside `24x24px` hitboxes with no gap to satisfy WCAG 2.2 SC 2.5.8.

## 6. Forms and Gestalt Proximity

- Horizontal forms with CSS `subgrid`: Place `.field` rows inside a parent CSS Grid using `grid-column: 1 / -1; grid-template-columns: subgrid;` so non-sibling rows share one label column sized to the longest label. Align labels to `end` (right in LTR) so each label sits close to its own input, keep `row-gap > column-gap` (Gestalt proximity), make the gap between label and input focus the input on click, and stack vertically below `20rem`.
- Option group proximity: Set the row gap inside `CheckboxList` or option grids to `2/3` of the outer `CheckboxGroup` gap so options read as a tight group clearly separated from the group label.
- Form error craft: Prefix error text with an `aria-hidden` alert icon so color is never the sole indicator, align wrapped error lines under the text (not under the icon), keep empty `role="alert"` regions pre-mounted in the DOM for reliable screen-reader announcements, and list the error ID before the hint ID in `aria-describedby`.
- Whole-pixel choice controls: Center radio dots cleanly on whole pixels via `--dot-size: calc(var(--inner) - 2 * round(var(--inner) / 4, 1px))`. Flip switch travel direction in RTL via a direction multiplier (`-1`).

## 7. Dialogs, Tooltips, Copy Buttons, and Loading Timings

- Dialog focus isolation via `inert`: Use `inert` on background content instead of hidden focus-trap sentinels so keyboard users can reach browser chrome and browser extensions (1Password, Grammarly, translation popups) keep working inside modals. Never close a modal when the user clicks or drags the backdrop scrollbar.
- Destructive `role="alertdialog"` defaults: Disable click-outside dismissal (`hideOnInteractOutside={false}`), focus the safe action (`Cancel`) by default, and name the destructive button with the concrete verb (`Delete`, not `OK`). Keep disabled dialog triggers focusable (`accessibleWhenDisabled`) so focus restores cleanly on close.
- Tooltip warm zone and surface polarity: Delay the first tooltip (`showTimeout`), then switch instantly across adjacent items in a shared group while cancelling exiting transitions via `[data-instant]:not([data-open]) { transition: none; }` so two tooltips never overlap. Invert UI label tooltips (dark on light, light on dark, no border), but render `TruncatedText` tooltips as a normal bordered popover surface and turn them off completely whenever the text fits. Never place interactive controls inside tooltips or store essential touch-only information solely in tooltips.
- Copy buttons: Stack idle (`Copy`) and confirmation (`Copied`) labels in the same centered CSS grid cell so the button reserves the wider label width with zero layout shift. Read dynamic copy values synchronously on click so Safari does not reject the clipboard write.
- Perceptible loading and async comboboxes: Delay skeleton fade-in by `150ms` so fast requests never flash, and once shown hold skeletons for at least `200ms` (or `350ms` via `usePerceptibleValue` for status swaps). Swap shimmer to a static pulse under `prefers-reduced-motion`. In async comboboxes, keep stale results mounted with `useDeferredValue` while loading so keyboard focus stays anchored on matching items.

## 8. Cursors, Controls, and Native Motion

- Cursors: Keep `cursor: default` on buttons and `[role="button"]`, reserving `cursor: pointer` for links. If a button does not look clickable without a pointer cursor, fix its idle and hover visual affordance so touch users benefit too.
- Physical press consistency: Avoid percentage-based press scaling that shrinks wide buttons more than narrow buttons; aim for a subtle, consistent physical press inset (or darkened pressed surface) and disable press motion on settled controls.
- Native popovers and progressive CSS: Animate popovers and dialogs with `@starting-style` and `transition-behavior: allow-discrete` (spring-like overshoot on open ~`500ms`, brisk `ease` `250ms` on close). Use `corner-shape: bevel round` inside `@supports (corner-shape: bevel)` when custom slanted controls need conforming native `:focus-visible` outlines. Use CSS Anchor Positioning + `:has(:checked)` for simple JS-free segmented controls (`250ms cubic-bezier(0.4, 0, 0.2, 1)`).

## 9. CSS Engine Performance Guardrails

- Register animated or frequently mutated custom properties with `inherits: false` in `@property` to avoid per-frame subtree restyling (50%+ speedup in Ariakit benchmarks).
- Never write `:has(...) *` selectors that force Chrome to restyle entire subtrees on every state change. Instead, set an integer custom property on the host via `:has()` and read it on target children with `@container style(--flag: 1)`.
- Avoid `@apply` on complex composite utilities (prevents CSSOM bloat and Safari/WebKit style recalculation stalls), and split Tailwind `@source` entry points for isolated routes.
- Guard engine quirks: wrap inherited `em` padding calculations in `calc(<val> + 0em)` for Firefox, multiply zero-width ring alpha by `sign(var(--ring))` to prevent Firefox `0px` corner shadow artifacts, and apply `filter: blur(0px)` on dialog roots wrapping sticky blurred headers inside rounded iframes in Chrome.

## Common Mistakes

| Mistake | Fix |
| --- | --- |
| Using `align-items: center` on icon + text alerts or items | Use `align-items: start` + `1lh` / `1cap` margin math |
| Hardcoding `border-radius: 999px` and equal padding on pill buttons | Compute `--pill: calc(var(--py) + 0.5lh)` and apply `1 - pi / 4` text compensation |
| Using `outer - padding` alone for nested border radius | Use the 3-regime formula (`<= 0.5R`, `0.5R..2R` ramp, `>= 2R` declared) |
| Using a 2-corner safe triangle or `500ms` delay for hover menus | Use a 4-corner safe polygon recomputed on move plus a `50ms` stop delay |
| Hiding tab close (`×`) buttons until hover | Keep destructive actions visible (`min-width: 8em`); hover-reveal only non-destructive menus |
| Hiding an end-of-scroll chevron button the instant scrolling ends | Keep it disabled at low opacity while hovered (`500ms` delay) until pointer leave |
| Forcing 3:1 WCAG contrast on an unchecked checkbox fill | Keep the fill natural and put `3:1` contrast on the border/edge |
| Putting focus-trap sentinels on modal dialogs | Use `inert` so browser chrome and password managers keep working |
| Animating inheritable CSS variables or using `:has(...) *` | Use `@property` with `inherits: false` and host flags + `@container style()` |

## Pre-Ship Polish Checklist

Before delivering any UI component or page, make sure that:

1. Icons next to wrappable text stay anchored to the first line (`align-items: start` + `1lh`), and pill buttons balance rounded ends optically.
2. Nested corners follow 3-regime concentric math without collapsing to `0px` in roomy containers, and axis-only padding stays out of radius math.
3. Hover menus and hovercards use a 4-corner safe polygon with a `50ms` stop window, and hover styles are gated by `@media (hover: hover)`.
4. Destructive actions (close, delete) are never hidden behind hover, and end-of-scroll chevrons stay disabled under a hovered pointer until pointer leave.
5. Active nav bars have breathing room on both sides, active bold labels cause zero layout shift, and collapsible sidebar toggles stay stationary under the cursor.
6. Unchecked form controls meet WCAG `3:1` contrast on their edge against the real parent layer, dark-mode inputs are lifted rather than sunken, and horizontal forms align via CSS `subgrid` with `row-gap > column-gap`.
7. Modals isolate background content with `inert` and lock scroll with `scrollbar-gutter: stable`; tooltips switch cleanly via `[data-instant]` without overlapping; skeletons delay `150ms` and hold at least `200ms`.
8. Buttons use `cursor: default` with clear idle/hover affordance, and animated custom properties declare `inherits: false`.
