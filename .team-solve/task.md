---
system: ui-layout
test-system: ui-layout/tests
brief: ../lane-cl-stack-rules-3e8c/docs/capabilities/ui.md
---

# Rules that produce constraints (ui-layout 0.5.0)

Implement the section "Layout rules contract (ui-layout 0.5.0)" of the brief, for
https://github.com/egao1980/ui-layout/issues/2. The sections "UY contract" and "UY2 contract" of the
brief and what follows them describe what exists.

What to build:

1. The rules element: `layout-rules`, its checks, the facts, the evaluation through logic-protocol,
   the ids, `layout-facts`, `layout-ruled-constraints`, `:facts` where the contract lists it.
2. Settling: classes with a margin on entry, remembered as the contract says.
3. Sessions and trees: only what differs is changed or solved; a new size in the same classes
   evaluates no rule; `layout-tree-facts`, `layout-tree-assume`, `layout-tree-layout`; the restart
   `remove-constraints` for constraints the rules gave.
4. `layout-why`, `layout-why-text`, and the rules in `layout-report-core` and `layout-report-text`.
5. `agent-change-constraints` and `layout-change-message`.

The names are exported in `src/package.lisp`; none is defined yet. New files under `src/` are fine;
add them to `ui-layout.asd`.

Rules:

- `tests/`, this file and the brief are the contract and are not edited. The 462 cases of 0.4.0 pass
  unchanged; the 89 new ones are in `rules-test`, `rules-settle-test`, `rules-session-test`,
  `rules-tree-test`, `rules-why-test` and `rules-agent-test`.
- A layout, session or tree without rules has the API, the problems, the reports and the cost of
  0.4.0: no logic program, the same solver calls, and in a tree the same `eq` constraints as the
  key of its answers.
- Only exported names of other systems. No new dependency outside the stack; `logic-protocol`
  0.10.0 is named in `ui-layout.asd` now that it is used directly.
- Rules are evaluated by logic-protocol. No second evaluator, no `eval`, no reading of text.
- One place decides which constraints apply; layouts, sessions, trees, reports and `layout-why` all
  ask it.
- A tree's kept answers are found by the constraints that apply, not by the facts or the rules; a
  report still names the facts of the update it is about.
- Lisp sources are read and changed only through the `lisp-code` MCP tools.
- README: a section on rules with one runnable example; the version is 0.5.0.
