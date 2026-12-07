# Pill Button Optical Padding (`1 - pi / 4` and Concentric Icons)

Use this recipe when styling rounded or pill buttons containing icons, text labels, or both.

## Why Equal Padding Fails

With `border-radius: 999px` and equal horizontal padding (`padding: 0.5em 1em`), an icon sits closer to the top and bottom edges than to the start edge (breaking concentricity with the semicircular cap), while rounded corners cut `(1 - pi / 4) * r^2` of visual area from the text edge so text looks cramped.

## CSS Implementation

```css
@property --pill {
  syntax: "<length>";
  inherits: true;
  initial-value: 0px;
}

@property --r {
  syntax: "<length>";
  inherits: true;
  initial-value: 0px;
}

.pill-btn {
  --py: 0.5em;
  --px: 1em;
  --pill: calc(var(--py) + 0.5lh);
  --r: var(
    --pill
  ); /* override to a smaller radius; compensation scales down automatically */
  display: inline-flex;
  align-items: center;
  gap: 0.5em;
  padding: var(--py) var(--px);
  border: none;
  border-radius: var(--r);
  cursor: default;
}

.pill-btn .icon {
  width: 1lh;
  height: 1lh;
  flex-shrink: 0;
  /* Pull icon concentric with the semicircular end (becomes a circle when icon-only) */
  --edge: calc(var(--py) - var(--px));
}

.pill-btn .label {
  /* Restore corner area cut by rounded ends: (1 - pi / 4) * r * (r / pill) */
  --edge: calc(var(--r) * (1 - pi / 4) * tan(atan2(var(--r), var(--pill))));
}

.pill-btn > :first-child {
  margin-inline-start: var(--edge, 0px);
}

.pill-btn > :last-child {
  margin-inline-end: var(--edge, 0px);
}
```

## Notes

- Wrap bare button text in `<span class="label">` so `:first-child` and `:last-child` target it.
- Include border width in `--pill` (`calc(var(--py) + var(--border, 0px) + 0.5lh)`) when the button has a border.
- When pairing a pulled icon slot with a label inside a padded frame, reserve minimum ink room between icon and text (`~0.15em` accounts for blank SVG `viewBox` side-bearing):
  ```css
  --side-room: calc(var(--px) + var(--px-round, 0px));
  --slot-room: calc(var(--side-room) * 0.8 - 0.15em);
  ```
- Guard empty or responsively hidden labels so icon-only buttons stay centered.
