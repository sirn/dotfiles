# Pure-CSS 3D `<kbd>` Keycap and Flat Key Chip

Use this recipe when styling keyboard shortcut keys from `12px` inline prose up to large hero callouts from a single `--face` color variable.

## 3D Tactile Keycap

Derives the lower lip, top dish gradient, and accessible ink automatically from `--face` using OKLCH relative color syntax and `contrast-color()` (with an `@supports` fallback). `font-size-adjust: 0.49` normalizes cap height across fonts, and `vertical-align: 0.08em` aligns the keycap face with surrounding capitals while letting the lip hang below.

```css
kbd {
  --face: #2f3136;
  --light: clamp(0, (l - 0.65) * 100, 1);
  --lip: oklch(from var(--face) calc(l - 0.08 - 0.09 * var(--light)) c h);
  --dish: oklch(from var(--face) calc(l + 0.08 - 0.03 * var(--light)) c h);
  --text: contrast-color(var(--face));
  padding: 0 0.25em;
  font-family: inherit;
  font-size: 0.875em;
  font-size-adjust: 0.49;
  line-height: 1;
  vertical-align: 0.08em;
  color: var(--text);
  border-bottom: max(1px, 0.2em) solid var(--lip);
  border-radius: 0.27em 0.27em 0.4em 0.4em;
  background: linear-gradient(transparent, var(--dish)) var(--face);
  box-shadow:
    0 min(-1px, -0.06em) #ffffff29,
    0 0 0 max(1px, 0.06em) #ffffff29;
}

@supports not (color: contrast-color(red)) {
  kbd {
    --text: oklch(from var(--face) calc(1 - var(--light)) 0 0);
  }
}
```

## Flat Inline Key Chip and RTL Shortcut Chords

```css
/* Flat inline chip without inflating surrounding line height */
.kbd-flat {
  display: inline-block;
  font-size: calc(1em / 1.3);
  vertical-align: calc(1cap * 0.15);
  text-box: cap alphabetic;
}

/* Keep shortcut chords in physical modifier-first order in RTL text */
.kbd-chord {
  direction: ltr;
  unicode-bidi: isolate;
}
```
