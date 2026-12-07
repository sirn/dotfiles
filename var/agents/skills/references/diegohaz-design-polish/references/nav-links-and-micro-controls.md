# Nav Links, External Link Icons, Choice Controls, and Beveled Shapes

Use these focused CSS snippets for zero-shift bold navigation links, inline external link indicators, whole-pixel radio dots, switches, badges, and slanted controls.

## Zero-Shift Active Bold Font Weight

Reserves the active bold/adaptive text width using a hidden zero-height `::before` pseudo-element so selecting a horizontal nav item never shifts neighboring links.

```css
.nav-label {
  display: inline-block;
  text-align: center;
}

.nav-label[data-text]::before {
  content: attr(data-text);
  font-weight: calc(500 + var(--contrast, 0));
  display: block;
  height: 0;
  overflow: hidden;
  visibility: hidden;
}
```

## Inline External Link Icon (Word Joiner, Zero Orphan Wrap)

`content: "\2060" / ""` pairs a Unicode Word Joiner (gluing the icon to the final word so it never wraps alone onto a new line) with empty alt text (so it adds nothing to the accessible name) and stays outside the link underline.

```css
a[target="_blank"]::after {
  content: "\2060" / "";
  display: inline-block;
  width: 1em;
  height: 1em;
  vertical-align: -0.15em;
  margin-inline-start: 0.15em;
  background-color: currentColor;
  mask: var(--external-icon-svg) center / contain no-repeat;
}
```

## Whole-Pixel Radio Dot and RTL-Safe Switch Travel

```css
/* Symmetric whole-pixel margins around a radio indicator dot */
.radio-dot {
  --dot-size: calc(var(--radio-inner) - 2 * round(var(--radio-inner) / 4, 1px));
  width: var(--dot-size);
  height: var(--dot-size);
  border-radius: 50%;
}

/* Concentric switch travel that mirrors cleanly in RTL */
.switch {
  --size: 1.25rem;
  --switch-dir: 1;
  width: calc(var(--size) * 1.75);
}

.switch:dir(rtl) {
  --switch-dir: -1;
}

.switch[aria-checked="true"] .switch-thumb {
  translate: calc(var(--size) * 0.375 * var(--switch-dir)) 0;
}
```

## Single-Digit Badges and Truncated Breadcrumbs

```css
.badge {
  letter-spacing: normal;
  min-width: calc(
    1lh + (var(--badge-padding, 0px) + var(--badge-border, 0px)) * 2
  );
}

/* Longest-first breadcrumb truncation via CSS Grid auto tracks */
.breadcrumb-list {
  display: grid;
  grid-auto-flow: column;
  grid-auto-columns: auto;
}
```

## Slanted Controls with Conforming Focus Rings (`corner-shape`)

Gate with `@supports` because unsupported browsers render broken corners.

```css
@supports (corner-shape: bevel) {
  .bevel-step {
    corner-shape: bevel round;
    border-radius: 1em 0 / 3em 0;
  }
}
```
