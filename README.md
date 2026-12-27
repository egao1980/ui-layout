# ui-layout

Layout constraints for [ui-protocol](https://github.com/egao1980/ui-protocol), solved through
[optimize-protocol](https://github.com/egao1980/optimize-protocol): slice UY of the UI roadmap
([cl-stack#1134](https://github.com/egao1980/cl-stack/issues/1134)).

The contract is the "UY contract" and "UY2 contract" sections of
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
