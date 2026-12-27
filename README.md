# ui-layout

Layout constraints for [ui-protocol](https://github.com/egao1980/ui-protocol), solved through
[optimize-protocol](https://github.com/egao1980/optimize-protocol): slice UY of the UI roadmap
([cl-stack#1134](https://github.com/egao1980/cl-stack/issues/1134)).

The contract is the "UY contract", "UY2 contract" and "Layout rules contract" sections of
[`docs/capabilities/ui.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md)
in egao1980/cl-stack, and the Rove tests in `tests/`. **Status: implemented.** The three systems
pass the contract's tests.

Constraints are data. A layout is solved exactly, and one that cannot hold is reported, not guessed:

```lisp
(use-package :ui-layout)

(let* ((panels '("nav" "main" "side"))
       (layout (make-layout
                :children panels :width 1000 :height 600
                :constraints (append (row panels :gap 8 :within :self)
                                     (align 'top (cons :self panels))
                                     (align 'bottom (cons :self panels))
                                     '((>= (width "main") 400)
                                       (:constraint equal-sides (= (width "nav") (width "side"))
                                        :strength :medium)
                                       (:constraint nav-wide (= (width "nav") 240)
                                        :strength :weak))))))
  (layout-result-rectangles (solve-layout layout))
  ;; => (("nav" 0 0 240 600) ("main" 248 0 504 600) ("side" 760 0 240 600))
  (layout-report-text (check-layout (layout-with layout :width 300))))
  ;; => "infeasible layout: 8 constraints cannot hold together
  ;;       :container-width: (= (width :self) 300)
  ;;       0: (= (left \"nav\") (left :self))
  ;;       ..."
```

In a view, the same constraints are the `:constraints` of a `constrained` container, whose children
are named by their keys. A session (`make-layout-session`, `layout-resize`, `layout-suggest`,
`update-layout`) follows a resize or a drag and answers with the rectangles that moved.

## Containers and trees (0.2.0)

`stack-constraints`, `grid-constraints`, `split-constraints`, `frame-constraints`, `tabs-constraints`
and `form-constraints` answer the constraints of the usual containers, as data. Gaps and paddings are
numbers you give. A layout's `:width` or `:height` may be `:natural` (as small as the contents allow;
`layout-result-size` answers what came out), and a child's size may be *preferred*
(`:preferred-width`, `:preferred-height`): it gives way before a natural one and takes what is left.

A backend with no toolkit describes its window as a tree of boxes and gets every rectangle in window
coordinates, on whole units:

```lisp
(use-package :ui-layout)

(defun measure (text width)             ; a character is 10 wide, a line 20 high
  (let* ((count (length text))
         (columns (if width (max 1 (floor width 10)) (max 1 count))))
    (values (* 10 (min count columns)) (* 20 (max 1 (ceiling count columns))))))

(defvar *window*
  (box "window"
       :constraints (stack-constraints '("card" "ok") :padding 10)
       :children (list (box "card"
                            :constraints (stack-constraints '("text") :padding 5)
                            :children (list (box "text" :measured "twenty characters ok")))
                       (box "ok" :content '(:natural-width 60 :natural-height 28)))))

(defvar *tree* (make-layout-tree *window* :width 120 :height 300 :measure #'measure))

(update-layout-tree *tree*)
(layout-tree-rectangles *tree*)
;; => ((("window") 0 0 120 300)
;;     (("window" "card") 10 10 100 70)
;;     (("window" "card" "text") 15 15 90 60)
;;     (("window" "ok") 10 80 100 28))

(layout-tree-resize *tree* 240 300)
(update-layout-tree *tree*)             ; the text is one line: what moved
;; => ((("window") (0 0 120 300) (0 0 240 300))
;;     (("window" "card") (10 10 100 70) (10 10 220 30))
;;     (("window" "card" "text") (15 15 90 60) (15 15 210 20))
;;     (("window" "ok") (10 80 100 28) (10 40 220 28))), :OPTIMAL
```

`layout-tree-follow` takes the next tree of boxes; what did not change is not measured or solved
again. Nor is a new width, for as long as it is known how the answer moves with it (0.4.0): a tree keeps
that beside each answer, exact, and the rectangles are those a new solve would give. A width at which
something starts to wrap, to shrink or no longer to hold is solved. This needs a backend with the
capability `:ranges`, which the default one has; on any other backend every new width is solved.
A box with `:scroll` lays its content out at its natural size: `layout-tree-scroll` moves it,
`layout-tree-offset` answers where it is and `layout-tree-extent` how large the content is.

**What a pane shows (0.6.0).** In the constraints of a box with `:scroll`, `:self` is the content and
`:viewport` what the pane shows of it: `(height :viewport)` and `(width :viewport)`. So the content can be at
least as high as the pane, in one layout:

```lisp
(box "pane" :scroll :vertical
            :children (list (box "column" :content '(:natural-width 60 :natural-height 50)))
            :constraints (append (stack-constraints '("column"))
                                 '((>= (height "column") (height :viewport)))))
```

It cannot chase itself: the pane reports to its container what it would need with the smallest viewport its
constraints allow, the container gives it a size, and the content is laid out in that. Nothing in the pane
changes its viewport. A required constraint that the viewport is too small for is reported, with
`:viewport-height`. Elsewhere `:viewport` is no subject, and a child with that key stays the child.

**Speed.** Medians of alternating runs on a busy machine, SBCL 2.6.11 on Windows; 50 rows of three
things of 20 by 20, packed to the left, in a column:

| | 0.3.0 | 0.4.0 |
|---|---|---|
| first layout | 153 ms | 66 ms |
| another width | 130 ms | 0.4 ms |
| another height | 53 ms | 12 ms |

**Reading a tree.** `layout-tree-rectangle` answers `(LEFT TOP WIDTH HEIGHT)` of the box at one path,
`layout-tree-status` the last update's status, and `layout-tree-report` its report and the path of the
container when it could not hold. For one layout with a `:natural` size, `layout-result-size` answers
the size of a result and `layout-session-size` that of a session.

**Keys.** A child without a key has a positional one: `(SYMBOL INTEGER)`, such as ui-protocol's
`(text 0)`, is a key like any other. `box-keys` answers the keys that boxes have as siblings, for the
constraints and for paths:

```lisp
(box-keys (list (box "a") (box nil)))   ; => ("a" (BOX 1))
```

So is a run key, `(:run-key NAME)` (0.5.1): `(= (left (:run-key "editor")) 8)`. A node with one can move between a
`constrained` container and another container and stay the same node, with its caret and its undo. Its text
in ids and fact names is `@NAME`. As for a positional key, rules get no `(:part KEY)` for it; in a set with
a parameter, `(width (:run-key ?name))` works.

**Whole pixels.** With `:grid` (default 1) every edge is a multiple of it, in window coordinates, so
boxes that touch still touch. Give the reciprocal of the device's scale factor: `:grid 4/5` at 125
percent, `:grid 2/3` at 150 percent, NIL for exact rationals. The window above, 120 wide:

```lisp
(let ((tree (make-layout-tree *window* :width 120 :height 300 :measure #'measure :grid 4/5)))
  (update-layout-tree tree)
  (layout-tree-rectangle tree '("window" "card")))
;; => (52/5 52/5 100 352/5), which is (13 13 125 88) in pixels
```

What a box reports to its container is rounded up to the grid. A container with a maximum in it, such
as padding around an icon, may not be able to grow by that fraction: it then reports its exact size,
and its edges are still whole pixels. A stated size is always rounded up, so beside a box of the same
size that may not grow, or in a window without a pixel to spare, it can fail at a scale where 100
percent holds. Paddings, gaps and fixed sizes that are multiples of the grid avoid it.

**A tree that cannot hold.** `update-layout-tree` signals `layout-tree-infeasible`; its
`layout-tree-infeasible-path` names the container. The tree keeps its last rectangles. The restart
`continue` returns NIL and `:infeasible`; `remove-constraints` takes a list of names (or positions, for
constraints without a name), removes them from that container and updates again:

```lisp
(handler-bind ((layout-tree-infeasible #'continue))
  (update-layout-tree *tree*))
```

**When space runs out**, preferred sizes give way first, then natural ones, and among equals the last
key first. A shortage is summed over the keys that share a size, and constraints do not know the
sizes of the contents, so three functions cannot always keep that order. State what must hold:

- `form-constraints`: labels give way before fields of the same kind. A `:measured` label is
  preferred, so it wraps before a `:flexible :width` field shrinks. Give the label a `:min-width` in its
  `:content`; for natural labels, preferred fields do as well.
- `tabs-constraints`: a single tab gives way before a pane of natural height. Make the pane
  `:flexible :height`.
- `grid-constraints`: a row in which fewer cells have a height gives way before a later row with more.
  Give a cell of the row that must hold a `:min-height`.

## Rules (0.5.0)

Which constraints apply can depend on the size, on facts and on the children that are there. An element
made by `layout-rules` stands in a list of constraints; its rules, in the notation of
[logic-protocol](https://github.com/egao1980/logic-protocol), derive which of its named sets apply:

```lisp
(use-package :ui-layout)

(defvar *panels*
  (make-layout
   :children '("nav" "main") :width 500 :height 300
   :constraints
   (list (layout-rules
          :breakpoints '((:width (narrow 0) (wide 600 20)))
          :rules '((rule (:apply stacked) :- (:width narrow))
                   (rule (:apply columns) :- (:width wide))
                   (rule (:apply least ?p 100) :- (:part ?p) (not (:closed ?p))))
          :constraints `((stacked ,@(stack-constraints '("nav" "main") :name 'below :fill "main"))
                         (columns ,@(stack-constraints '("nav" "main") :name 'beside
                                                       :direction :horizontal :fill "main"))
                         ((least ?p ?w) (>= (:width ?p) ?w)))))))

(layout-result-rectangles (solve-layout *panels*))
;; => (("nav" 0 0 500 0) ("main" 0 0 500 300))
(layout-result-rectangles (solve-layout (layout-with *panels* :width 800)))
;; => (("nav" 0 0 100 300) ("main" 100 0 700 300))
(layout-why-text *panels* '(:apply columns))
;; => "(:apply columns) does not apply
;;      rule: (rule (:apply columns) :- (:width wide))
;;      fails at: (:width wide)"
(layout-why-text (layout-with *panels* :facts '((:closed "nav"))) '(:apply least "nav" 100))
;; => "(:apply least \"nav\" 100) does not apply
;;      rule: (rule (:apply least ?p 100) :- (:part ?p) (not (:closed ?p)))
;;      fails at: (not (:closed \"nav\"))"
```

- **Classes.** A breakpoint is `(CLASS START [MARGIN])`, for `:width` or `:height`. A larger class is
  entered at its start and left below it; coming from a smaller one it takes the margin too (default 1), so
  an edge that trembles does not switch the arrangement. `layout-with`, a session and a tree remember the
  class they are in. A `:natural` size has no class and is refused.
- **Facts.** Rules read `(:width CLASS)`, `(:height CLASS)`, `(:part KEY)` for each child, the `:facts` of
  the element and those of `make-layout`. In a tree every box reads the classes of the *window* and the
  facts of `make-layout-tree`, which `layout-tree-assume` replaces. `view-facts-layout` adds
  `(:view-fact NAME VALUE)` for the view's other facts.
- **Ids.** A constraint of a set keeps its name, or gets `SET-POSITION` when it has none; in a set with
  parameters the arguments are part of it (`least.nav.100-0`). No two may be
  equal, also in sets that do not apply together, so give each `stack-constraints` a `:name` of its own, not
  that of its set. `layout-ruled-constraints` lists them.
  `remove-constraints` puts such an id in the element's `:except`.
- **Why.** `layout-why` answers as data, and `layout-why-text` as text, which rules and facts a constraint
  or a set rests on, or what is missing. The report of a layout that cannot hold says the same of each ruled
  constraint in it. For a container of a tree, ask `(layout-tree-layout tree path)`.
- **Cost.** Rules are evaluated when a class or a fact changes, not for each width. Without rules there is
  no logic program at all.
- **Agents.** `agent-change-constraints` checks the constraints an agent wants for a `constrained` node and
  sends the program the message its `layout-change-message` makes of them; without a method the program takes
  no change. The `:agent-access` policy decides on the action `:constrain`.

## Views that do not solve (0.7.0)

A view behind a wire has no solver. It reports the sizes it measured, and the run answers with rectangles. Each view of a run has its own layout:

```lisp
(defparameter *layouts*
  (make-view-layouts run (lambda (view commit rectangles)
                           (send-to view commit rectangles))))   ; your transport

;; on the UI thread, after the run handled messages and its frames went out
(update-view-layouts *layouts*)        ; -> the number of views answered
```

- A view reports the `:width` and `:height` of each outermost `constrained` container, and the content sizes of its children, as view facts named by `layout-fact-name` (over [ui-wire](https://github.com/egao1980/ui-wire): the `facts` message).
- RECTANGLES is `((HANDLE LEFT TOP WIDTH HEIGHT) …)`: only what is new to that view, relative to the child's own container. `(repeat-view-layouts layouts view)` owes it everything again.
- A view that says no size is told nothing, and shows a stack.
- Constraints that cannot hold at one view's sizes leave that view its last rectangles; `(view-layouts-problems layouts view)` says why.
- Sizes a view makes up reach no other view. Whatever arrived since the last update is one solve; a size is a rational up to 1000000; a view with more than `:max-facts` facts (4096) waits.
- What a view says of a secret child is not read: the child has `:secret-content`. A secret container stays a stack.

### Over ui-wire

[ui-wire](https://github.com/egao1980/ui-wire) 0.13.0 carries the rectangles in its message `layout` (wire 1.3). ui-layout does not depend on it, and a program that uses both joins them so:

```lisp
(defvar *layouts*)
(defvar *endpoint*
  (ui-wire:make-wire-endpoint
   run :after-turn (lambda (lost)          ; the views that have none of what they were told
                     (dolist (view lost)
                       (repeat-view-layouts *layouts* view))
                     (update-view-layouts *layouts*))))
(setf *layouts*                            ; before the endpoint takes a view
      (make-view-layouts
       run (lambda (view commit rectangles)
             (ui-wire:wire-send-layout *endpoint* view commit rectangles))))
```

The view end is `(ui-wire:make-wire-view :minor 3)`, and `(ui-wire:wire-view-rectangle view key-path)` is `(left top width height)`, or `NIL` when it was told nothing.

- The wire takes integers: leave `:grid` a whole number.
- A view that comes back, or asks for the tree again, is told everything. One of an earlier wire is told nothing and shows a stack.
- A view that reads slowly gets the first and the newest layout of a drag, not those between.
- An impossible layout of a view is logged once, with `stack-log:warn` (0.7.1): the view, the container and the report.

The contract is in [ui.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md), "Layout for a view behind a wire".

## Gallery

`ui-layout/gallery` has two programs that use the `constrained` container, `:workbench` (panels, a wished
width, a panel that comes and goes) and `:dialog` (content sizes, and a width at which they cannot hold).
What records or probes the programs of ui-protocol's gallery takes these by the same names:
`gallery-names`, `gallery-program`, `gallery-script`, `gallery-checks`, `gallery-agent-script`.

A script has one more kind of step than ui-protocol's, `(:view-fact NAME VALUE)`: the display reports a
size (`ui-set-view-fact`). The checks have two more: `(:rectangles RECTANGLES)`, what
`ui-layout/headless:headless-rectangles` answers, and `(:infeasible KEY-PATH IDS)`, the core of a container
that cannot hold.

## Tests

```sh
cl-repo test
```

MIT.
