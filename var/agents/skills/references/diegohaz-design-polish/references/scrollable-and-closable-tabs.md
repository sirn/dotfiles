# Scrollable Strips, End Chevrons, and Closable Tabs

Use this recipe when building horizontally overflowing tab strips, nav bars, carousels, or closable tabs.

## Scrollable Strip and Hover-Preserved End Chevrons

- Hide native scrollbars and signal overflow via CSS `mask` fades driven by `animation-timeline: scroll()` (with a `2px` inset tolerance because Chromium can stop `1px` short on fractional widths). Do not tint overflowing text gray.
- Render chevron scroll buttons only on fine pointers (`@media (any-pointer: fine)`), placed outside the `tablist` or `nav` landmark so Tab order stays clean.
- When scrolling hits either end, keep a hovered chevron button visible in a disabled, low-opacity state until the pointer moves away (`500ms` exit delay matching the OS double-click interval) so rapid clicks never misclick the tab underneath.
- Set `scroll-padding-inline` large enough so keyboard focus clears both edge fades and chevron buttons.

```css
.scroll-strip {
  overflow-x: auto;
  scrollbar-width: none;
  scroll-padding-inline: calc(
    var(--chevron-width, 2.25rem) + var(--fade-width, 1.5rem)
  );
}

.scroll-strip::-webkit-scrollbar {
  display: none;
}

.scroll-chevron {
  display: none;
}

@media (any-pointer: fine) {
  .scroll-chevron {
    display: inline-flex;
  }
}

/* Keep hovered end-of-scroll chevron disabled in place until pointer leaves */
.scroll-chevron[aria-disabled="true"]:not(:hover) {
  visibility: hidden;
  opacity: 0;
  transition:
    opacity 150ms ease,
    visibility 0s 500ms allow-discrete;
}

.scroll-chevron[aria-disabled="true"]:hover {
  opacity: 0.35;
  cursor: default;
}
```

## Closable Tabs

- Never hide destructive close (`×`) buttons behind hover because they appear under the cursor ~`0.18s` before a click and cause accidental closes. Hover-reveal is acceptable only for non-destructive menu triggers (such as `...`).
- Enforce `min-width: 8em` on closable tabs so short titles leave safe click room beside `×`.
- Put `aria-hidden` on inline close glyphs inside `role="tab"`, handle `Delete`/`Backspace` on keyboard, and move focus to the next tab (or previous if last).

```css
.closable-tab {
  min-width: 8em;
  interpolate-size: allow-keywords;
  transition:
    width 200ms ease,
    padding-inline 200ms ease,
    margin-inline-end 200ms ease;
}

.closable-tab[data-leave] {
  width: 0;
  padding-inline: 0;
  margin-inline-end: calc(var(--group-gap, 0px) * -1);
  overflow: hidden;
}
```
