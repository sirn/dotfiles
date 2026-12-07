# Touch-Safe Hover, Settled States, and Continuous Hit Targets

Use this recipe when styling hover states on interactive rows, grouped buttons, active tabs/radios, and inline links.

## Touch-Safe Hover with Nested Button Guard

Gate hover rules behind `@media (hover: hover)` so touch taps never leave sticky hover highlights, exclude disabled controls, and prevent hovering an inner action button from lighting up the outer row.

```css
@media (hover: hover) {
  .interactive-row:hover:not(:disabled, [aria-disabled="true"]):not(
      :has(button:hover),
      :has(*:hover > button)
    ) {
    background-color: var(--hover-bg);
  }
}
```

## Settled States

Active tabs (`[aria-selected="true"]`), checked radios, and `[aria-current]` links cannot change state on click. Disable press scaling and hover lighting on settled controls:

```css
.control:is([aria-selected="true"], [aria-current], :checked) {
  scale: none;
}
```

## Continuous Group Hit-Target Bridges

Prevent hover flicker and dead clicks in the gap between adjacent controls in a group by extending a `::before` hit area across `--control-hit-gap`. Divide by `--active-scale-x` or `--active-scale-y` so `:active` scaling does not pull the hit area away from the gap.

```css
.group-control {
  position: relative;
}

.group-control::before {
  content: "";
  position: absolute;
  inset-block: calc(
    var(--control-hit-gap, 4px) / -2 / var(--active-scale-y, 1)
  );
  inset-inline: 0;
}
```

## Expanding Inline Link Hit Targets Without Layout Shift

```css
.inline-link {
  margin-top: -0.25em;
  padding-top: 0.25em;
  margin-bottom: -0.375em;
  padding-bottom: 0.375em;
}
```
