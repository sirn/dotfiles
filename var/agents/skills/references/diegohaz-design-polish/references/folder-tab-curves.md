# Folder-Style Outward Tab Curves (`radial-gradient` and `:has()`)

Use this recipe when building folder-style tabs whose active tab merges seamlessly into the tab panel with outward concave bottom fillets.

## Key Details

- Extend the active tab `1px` downward over the panel border (`padding-bottom: 9px; margin-bottom: -1px;`) so tab and panel read as one surface.
- Soften every `radial-gradient` stop by `0.2px` (`-1.2px`, `-0.8px`, `-0.2px`, `+0.2px`) to eliminate jagged pixel stair-stepping at high zoom.
- Use `:has()` to square the panel's top-left corner and drop the overhanging `::before` curve when the first tab is selected.

## CSS Implementation

```css
.folder-tabs {
  --r: 12px;
  --edge: #d4d4d8;
  --surface: #ffffff;
}

.folder-tabs [role="tab"] {
  position: relative;
  padding: 8px 14px;
  border: 1px solid transparent;
  border-bottom: 0;
  border-radius: var(--r) var(--r) 0 0;
}

.folder-tabs [role="tab"][aria-selected="true"] {
  border-color: var(--edge);
  background: var(--surface);
  padding-bottom: 9px;
  margin-bottom: -1px;
  z-index: 1;
}

.folder-tabs [role="tab"][aria-selected="true"]::before,
.folder-tabs [role="tab"][aria-selected="true"]::after {
  content: "";
  position: absolute;
  bottom: 0;
  width: var(--r);
  height: var(--r);
  pointer-events: none;
  background: radial-gradient(
    circle at var(--x) 0,
    transparent calc(var(--r) - 1.2px),
    var(--edge) calc(var(--r) - 0.8px) calc(var(--r) - 0.2px),
    var(--surface) calc(var(--r) + 0.2px)
  );
}

.folder-tabs [role="tab"][aria-selected="true"]::before {
  right: 100%;
  --x: 0%;
}

.folder-tabs [role="tab"][aria-selected="true"]::after {
  left: 100%;
  --x: 100%;
}

/* Remove overhanging left curve and square panel top-left corner when first tab is active */
.folder-tabs:has([role="tab"]:first-child[aria-selected="true"])
  [role="tabpanel"] {
  border-top-left-radius: 0;
}

.folder-tabs:has([role="tab"]:first-child[aria-selected="true"])
  [role="tab"][aria-selected="true"]::before {
  content: none;
}
```

## Notes

- In scrollable folder strips, round the panel's top-left corner smoothly as the selected first tab scrolls out under the start fade (mirroring for the last tab).
- Avoid `border-shape` hacks that require oversized tab boxes and negative-margin padding workarounds.
