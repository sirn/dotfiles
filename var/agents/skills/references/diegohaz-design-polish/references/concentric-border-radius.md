# Continuous 3-Regime Concentric Border Radius

Use this recipe when nesting rounded containers, buttons, or inputs inside padded cards, panels, or popovers.

## Why Naive `outer - padding` Fails

Strict `parentRadius - distance` shrinks to `0px` (a harsh square) as padding approaches `parentRadius`, then jumps abruptly if you switch to a declared radius at a cutoff.

## Three Regimes

Let `d = parentPadding + parentBorder + childMargin` and `R = parentRadius`:

1. Tight (`d <= 0.5 * R`): pure concentric `R - d`.
2. Transition (`0.5 * R < d < 2 * R`, or `1 * R` for pills): smooth linear ramp from `max(0.125em, R / 2)` up to `declaredRadius`.
3. Roomy (`d >= 2 * R`, or `>= 1 * R` for pills): full `declaredRadius`.

## CSS Implementation

```css
.nested-frame {
  /* Inputs supplied by parent and child */
  --d: calc(
    var(--parent-padding, 0px) + var(--parent-border, 0px) + var(--margin, 0px)
  );
  --parent-r: var(--outer-radius, 0px);
  --decl-r: var(--declared-radius, 0.5rem);
  --half-h: calc(var(--padding, 0px) + var(--border, 0px) + 0.5lh);

  --round-r: min(var(--decl-r), var(--half-h));
  --roundness: tan(atan2(var(--round-r), var(--half-h)));
  /* 1 for standard rounded rects (full radius at 2 * R), up to 3 for pills (full at 1 * R) */
  --speed: clamp(1, var(--roundness) * 8 - 5, 3);
  --d-ratio: tan(atan2(var(--d), max(var(--parent-r), 0.25em)));
  --line-r: calc(var(--round-r) * var(--speed) * (2 * var(--d-ratio) - 1) / 3);
  --ramp-r: min(
    var(--decl-r),
    max(0.125em, var(--parent-r) / 2, var(--line-r))
  );

  border-radius: max(calc(var(--parent-r) - var(--d)), var(--ramp-r));
}
```

## Guardrails

- Exclude axis-only padding (`padding-inline`, `padding-block`) and single-side borders (`border-bottom`) from `--d`.
- Wrap inherited `em` padding values in `calc(<val> + 0em)` so Firefox resolves `em` against the element's own `font-size`.
- Give isolated components semantic radius tokens (`--radius-card`, `--radius-field`), and opt out explicitly on flush edges or viewport sidebars.
