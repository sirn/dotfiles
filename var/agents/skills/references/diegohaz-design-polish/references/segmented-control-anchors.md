# Plain-CSS Animated Segmented Control (Anchor Positioning)

Use this recipe when building a sliding hover pill and active thumb segmented control with zero JavaScript bounding-box measurement.

## CSS Implementation

Wrap visually hidden `<input type="radio">` elements inside `<label class="segmented-option">` items. Each option exposes two anchor names toggled by `:hover` and `:has(:checked)`, and `.segmented::before` / `.segmented::after` animate their `inset` toward the active anchors.

```css
.segmented {
  --padding: 0.25rem;
  position: relative;
  display: inline-flex;
  padding: var(--padding);
  border-radius: 0.5rem;
  anchor-name: --segmented-hover;
}

.segmented::before,
.segmented::after {
  content: "";
  position: absolute;
  border-radius: inherit;
  pointer-events: none;
  transition: inset 250ms cubic-bezier(0.4, 0, 0.2, 1);
  inset: calc(anchor(start) + var(--padding)) calc(anchor(end) + var(--padding))
    calc(anchor(end) + var(--padding)) calc(anchor(start) + var(--padding));
}

.segmented::before {
  position-anchor: --segmented-hover;
}

.segmented::after {
  position-anchor: --segmented-checked;
}

.segmented-option {
  position: relative;
  z-index: 1;
  cursor: default;
  anchor-name: var(--a1, --none-a), var(--a2, --none-b);
}

.segmented-option:hover {
  --a1: --segmented-hover;
}

.segmented-option:has(:checked) {
  --a2: --segmented-checked;
}
```

## When to Use `ViewTransition` or a Glider Instead

For scrollable horizontal navigation strips or complex tab panels where CSS Anchor Positioning hits clipping or scroll edge cases, animate the traveling bar with `ViewTransition` or registered non-inheritable (`inherits: false`) `--glider-travel-start` / `--glider-travel-end` custom properties (`200ms cubic-bezier(0.3, 0, 0, 1)`), jumping immediately when off-screen or under `prefers-reduced-motion`.
