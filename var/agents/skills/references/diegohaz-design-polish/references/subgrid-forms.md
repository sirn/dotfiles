# Horizontal Forms with CSS `subgrid` and Gestalt Proximity

Use this recipe when laying out label-plus-input form rows, checkbox lists, and inline field error messages.

## Horizontal Form Grid

Wrapping each row in `.field` normally prevents labels across rows from sharing a column width. Using `grid-template-columns: subgrid` aligns every input cleanly while sizing the label track to the longest label, aligning labels to `end` (close to their input), and keeping `row-gap > column-gap` (Gestalt proximity).

```css
.fields {
  display: grid;
  grid-template-columns: max-content minmax(0, 1fr);
  column-gap: 0.75rem;
  row-gap: 1.25rem;
  container-type: inline-size;
}

.field {
  display: grid;
  grid-column: 1 / -1;
  grid-template-columns: subgrid;
  align-items: start;
}

.field > label {
  text-align: end;
  padding-top: calc(var(--input-py, 0.5rem) + var(--input-border, 1px));
}

@container (max-width: 20rem) {
  .fields {
    grid-template-columns: 1fr;
  }

  .field > label {
    text-align: start;
    padding-top: 0;
  }
}
```

## Option Groups and Error Craft

- Make clicking the horizontal gap between a label and its field focus the input.
- In `CheckboxGroup`, set the inner `CheckboxList` row gap to `2/3` of the outer group gap so options visually group together and stay distinct from the group label.
- Prefix error text with an `aria-hidden="true"` alert icon anchored to the first line, aligning wrapped error lines under the text rather than under the icon.
- Keep empty `role="alert"` containers mounted in the DOM (visually hidden) so live announcements fire reliably when errors appear, and list the error ID before the hint ID in `aria-describedby`.
