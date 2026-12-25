---
system: ui-layout
test-system: ui-layout/tests
brief: ../lane-cl-stack-ui-impeller-ui3-9b4f/docs/capabilities/ui.md
---

# UY2: layout for a backend with no toolkit (ui-layout 0.2.0)

Implement the section "UY2 contract (ui-layout 0.2.0)" of the brief, for
https://github.com/egao1980/ui-layout/issues/5. All six points of the issue are in this slice;
nothing was cut. The section "UY contract" and "UY as built" before it describe what exists.

What to build:

1. One layout: `:natural` as a width or height, `layout-result-size`, `layout-session-size`,
   the preferred content sizes, positional keys `(SYMBOL INTEGER)`.
2. `src/containers.lisp`: `stack-constraints`, `grid-constraints`, `split-constraints`,
   `frame-constraints`, `tabs-constraints`, `form-constraints`.
3. `src/tree.lisp`: boxes and the layout tree, `update-layout-tree` with its delta, the measurer,
   scrolling, whole pixels, `layout-tree-infeasible` with its restarts.

The exported names are present as stubs that signal "not implemented"; replace them all and remove
`not-implemented`. Files may be split or renamed under `src/`.

Rules:

- `tests/`, this file and the brief are the contract and are not edited. The 206 cases of 0.1.0 pass
  unchanged; the 146 new ones are in `natural-test`, `containers-test`, `tree-test`, `nesting-test`,
  `scroll-test` and `tree-update-test`.
- The API and behaviour of 0.1.0 stay as they are, except for the three things the brief says are
  now accepted.
- Every rectangle comes from optimize-protocol. No second solver and no closed-form placement.
- Only exported names of other systems. No new dependency. No theme, renderer or toolkit, no number
  that belongs to a theme.
- Priorities and tie-breaks are stated in the brief ("When space runs out", "What a box reports");
  every layout the functions give has one optimum. A form's label column must not grow when it has
  fewer labels than fields.
- Updates are incremental as the brief says ("Changes"); the tests count measurements and solves.
- README: the new functions with one runnable example, and the version.
