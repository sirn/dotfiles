# Interaction Mechanics, OKLCH Contrast Math, and CSS Engine Performance

Deep-dive specifications extracted from `@ariakit/tailwind`, `@ariakit/react-components`, and Diego Haz's engineering benchmarks.

## 1. Safe Polygon for Hover Menus and Hovercards

### Why Other Strategies Fail

| Strategy | Diagonal to Submenu | Stop on Sibling Item | Wide Link to Hovercard |
| --- | --- | --- | --- |
| No fix | Closes immediately | Works | Closes immediately |
| Close delay (`500ms`) | Works | Stale menu lags `500ms` | Works with lag |
| Safe triangle (2 corners) | Works | Sibling stays dead while stopped | Exits triangle on wide links |
| Safe polygon (4 corners + `50ms` rest) | Works | Responds in `50ms` (imperceptible) | Works from any anchor edge |

### Implementation Rules

1. Build a 4- or 5-vertex convex hull from the current pointer point `enterPoint` to all 4 corners of the open popup `DOMRect`.
2. Recompute `enterPoint` on every `pointermove` while in transit so reversing or turning away exits the safe zone immediately.
3. In `isPointInPolygon(point, polygon)`, treat points lying directly on polygon edges as inside (prevents Safari submenu drops).
4. While the pointer moves inside the polygon over a sibling item, block hover takeover (`preventDefault` / `stopPropagation`) and schedule a `requestAnimationFrame` rest watcher with `TRANSIT_REST_DELAY = 50` ms.
   - Rationale: Deber et al. (CHI 2015) measured human latency perception starting around `~55ms` for dragging and `~96ms` for tapping. `50ms` sits below perception while eliminating dead items.
5. Once `50ms` elapses without pointer movement, clear the safe polygon and dispatch a synthetic `mousemove` to the target currently under the cursor so the hovered sibling activates immediately.
6. Preserve the popup whenever the pointer enters a same-origin `iframe` inside it, whenever keyboard focus moves inside it (including shadow roots), or while dragging a resize handle past the popup edge.
7. Support `hideOnClick` (dismiss on click and suppress hover re-open until pointer leaves and re-enters) and `hoverOnScroll` (evaluate hovered rows when scrolling under a stationary pointer).

## 2. OKLCH Material Layer and Contrast Pipeline

Core constants from `@ariakit/tailwind` (`packages/ariakit-tailwind/src/input.ts`):

- Dark/light lightness threshold: `DARK_THRESHOLD_L = 0.645`.
- Cyan readability bias: when `c > 0.29`, `h` in `[150, 220]`, and `l > 0.45`, subtract `0.2` from the foreground threshold so bright cyans switch to dark ink sooner.
- Near-black visibility floor: `LAYER_L_FLOOR = 0.13`. Before adding a positive lightness shift on pure black (`#000`), clamp base lightness up to `0.13` so gamma compression and ambient glare do not swallow the elevation step.
- Auto chroma cap: `--chroma-max: calc(1.607161974 * l * (1 - l))` (derived from `0.368 / (0.645 * (1 - 0.645))`).
- Forbidden mid-luminance band: `LA_BASE = 0.55` to `LB_BASE = 0.725`, widened by chroma (`0.15` spread) and global `--contrast` (`0..100`) up to hard bounds `0.2..0.9`. Branchless jump:
  ```css
  clamp(min(l, la), (l - (la + lb) / 2) * 1e9, max(l, lb))
  ```
- Minimum ink opacity curves (`ak-ink`):
  - Light layers: `1.386 - 0.85 * l + 0.135 * c`.
  - Dark layers: `0.457 + 1.45 * l^2 + midBoost + 0.135 * c` (`midBoost` up to `0.08` across `l = 0.25..0.645`).
  - Colored text targets an LCH WCAG contrast ratio of `5.263` with quantized chroma caps (`0` mid, `20` near-mid, `40` low, `80` high).
- Cross-color WCAG contrast floor in pure CSS (`ak-edge-contrast` `3:1`):
  1. Compute clipped parent sRGB-linear luminance `Y = 0.2126 * r + 0.7152 * g + 0.0722 * b`.
  2. Encode parent log-luminance into black's alpha: `alpha = ln((Y + 0.05) / 0.05) / ln(21)`.
  3. Mix candidate color `50%` with that encoded black in `xyz-d65`, then decode both candidate channels (`2 * r`, `2 * g`, `2 * b`) and reference luminance (`0.05 * exp((2 * alpha - 1) * ln(21))`) inside `srgb-linear` to raise or lower the edge color until contrast reaches `target * 1.025` (`+2.5%` margin absorbs 8-bit alpha rounding).
  4. `prefers-contrast: more` (`--contrast: 100`) multiplies the `3:1` edge target by `1.5` to `4.5:1`. Disabled controls scale excess contrast above `1:1` by `0.25` (down to `1.5:1`).
- Quantized style dispatch: Quantize parent OKLCH lightness into `8` steps (or LCH into `32` steps). Where CSS `if(style(...))` is supported, order conditions from lightness extremes (`L = 100, 0, ...`) inward toward `50` so common light and dark themes short-circuit early.
- Outset parity contexts (`ak-outset`): When an element paints outside its parent (such as an external active tab indicator over the outer canvas), record the grandparent layer in alternating even/odd variables so the child queries the outer canvas rather than its immediate parent.

## 3. Component State, Animation, and Accessibility Timings

| Pattern | Rule / Value | Reason |
| --- | --- | --- |
| Hover safe-polygon rest | `50ms` | Below `~55ms` drag latency perception (Deber et al., CHI 2015) |
| Disabled end-of-scroll chevron exit | `500ms` (while not hovered, immediate keep while hovered) | Matches OS double-click window so rapid clicks do not hit tabs underneath |
| Skeleton show delay | `150ms` | Avoids flashing skeletons on fast loads |
| Skeleton minimum visible hold | `200ms` (`350ms` for general `usePerceptibleValue` state changes) | Prevents jarring flicker once rendered |
| Popover open / close motion | `500ms` overshoot spring open, `250ms` `ease` close via `@starting-style` + `allow-discrete` | Crisp entrance with quick dismissal |
| Tooltip instant group handoff | `[data-instant]:not([data-open]) { transition: none; }` | Cancels outgoing tooltip exit immediately so two tooltips never overlap |
| Carousel dot target size | `12x12px` active dot scaled by `2/3` when inactive inside `24x24px` target, `0` gap | Zero half-pixel size jitter and WCAG 2.2 SC 2.5.8 target compliance |
| Modal scroll lock | `scrollbar-gutter: stable` + `overflow: hidden` on `html` | Zero horizontal shift without `margin-right` hacks |
| Floating popover rounding | `Math.floor` on measured width and height | Prevents subpixel border and text blur |
| Dialog viewport height | `--dialog-viewport-height` tied to `visualViewport` | Keeps modal actions visible above mobile virtual keyboards |

## 4. Ariakit Styling State Contract

- `[data-open]`: applied synchronously (use for CSS `@keyframes`).
- `[data-enter]`: applied one frame after mount so `@starting-style` paints first (use for CSS transitions).
- `[data-leave]`: applied while exit animation or transition runs.
- `[data-active]`: simulates `:active` for non-`<button>` elements.
- `[data-focus]` vs `[data-active-item]`: `[data-focus]` applies only while focus is inside the composite (including `aria-activedescendant` virtual focus), whereas `[data-active-item]` persists the remembered active item. Style focused items with `.item:is(:focus, [data-focus])`.
- `[data-focus-visible]`: covers both DOM focus and `virtualFocus`.

## 5. CSS Engine Performance Findings

1. Register animated or toggled custom properties (glider positions, corner flags, active bar offsets) with `inherits: false` in `@property`. Preventing inheritance stopped per-frame subtree style invalidation and delivered over `50%` faster recalculation in `@ariakit/tailwind` benchmarks.
2. Replace `:has(...) *` selectors with a host integer variable set by `:has(...)` and consumed on specific descendants via `@container style(--flag: 1)`. Universal `:has()` descendant selectors cause Chrome to restyle entire subtrees on each state flip.
3. Avoid `@apply` on large composite utility bundles. Expanding complex utilities across components inflates compiled CSS and degrades Safari/WebKit style recalculation.
4. Split Tailwind `@source` entry points (`@source not "./internal"` on the main stylesheet, `@import "tailwindcss" source(none);` on isolated routes) so unused sandbox classes do not bloat production stylesheets.
5. Engine bug workarounds:
   - Firefox `em` inheritance: wrap padding values in `calc(<value> + 0em)` so `em` resolves on the element's own `font-size`.
   - Firefox zero-width `box-shadow` arcs: multiply ring color alpha by `sign(var(--ring-width))`.
   - Chrome iframe `backdrop-filter` bleed: apply `filter: blur(0px)` on a dialog container (`&:has(> .dialog-scroll)`) so blurred sticky headers respect rounded iframe corners.
   - Chromium scroll-timeline rounding: inset scroll-driven edge-fade ranges by `2px` because Chromium can stop `1px` short on fractional content widths.
