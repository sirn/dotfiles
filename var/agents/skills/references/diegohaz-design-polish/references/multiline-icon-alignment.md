# Multi-Line Icon, Avatar, and Dot Alignment (`1lh` and `1cap`)

Use this recipe when placing an icon, avatar, checkbox, or status dot beside text that can wrap onto multiple lines.

## Why `align-items: center` and `text-box-trim` Fail

`align-items: center` centers the graphic against the entire multi-line box so it detaches from the first line on wrap. Hardcoded `margin-top` offsets break when font size or line height changes. `text-box-trim` breaks `1lh` icons, `inline-flex`, `<input>`, text truncation, and cross-font height parity.

## CSS Implementation

```css
.slot-box {
  --py: 0.75rem;
  --px: calc(var(--py) + (1lh - 1cap) / 2);
  display: flex;
  align-items: start;
  gap: 0.5rem;
  padding-block: var(--py);
  padding-inline: var(--px);
}

.slot-box > .slot-graphic {
  --size: 1.25rem;
  width: var(--size);
  height: var(--size);
  flex-shrink: 0;
  /* Center vertically on line 1 regardless of total wrapped line count */
  --my: calc((1lh - var(--size)) / 2);
  margin-block: var(--my);
  /* Pull into optical horizontal padding so top, side, and text gaps balance */
  margin-inline-start: calc((1cap - var(--size)) / 2);
}
```

## Notes

- When using scaled optical padding (`--px: calc(var(--py) + (1lh - 1cap) * var(--px-scale))`), compute the side pull as `--mx: calc(var(--py) - var(--px) + var(--my))`.
- Different leading graphics (icons, avatars, dots) automatically share one optical center line at any `--size` and `font-size`.
