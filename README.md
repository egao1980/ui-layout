# ui-layout

Layout constraints for [ui-protocol](https://github.com/egao1980/ui-protocol), solved through
[optimize-protocol](https://github.com/egao1980/optimize-protocol): slice UY of the UI roadmap
([cl-stack#1134](https://github.com/egao1980/cl-stack/issues/1134)).

The contract is the "UY contract" and "UY2 contract" sections of
[`docs/capabilities/ui.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md)
in egao1980/cl-stack, and the Rove tests in `tests/`. **Status: implemented (0.2.0).** The three systems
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
again. A box with `:scroll` lays its content out at its natural size (`layout-tree-scroll`,
`layout-tree-extent`). A container that cannot hold signals `layout-tree-infeasible` with its path;
the tree keeps its last rectangles.

When space runs out, preferred sizes give way first, then natural ones, and among equals the last key
first. A shortage is summed over the keys that share a size, so in a form whose labels and fields all
have natural widths the labels can give way before the fields: give the fields preferred widths
(`:flexible :width`), or the labels a minimum.
## Tests

```sh
cl-repo test
```

MIT.
