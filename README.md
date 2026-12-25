# ui-layout

Layout constraints for [ui-protocol](https://github.com/egao1980/ui-protocol), solved through
[optimize-protocol](https://github.com/egao1980/optimize-protocol): slice UY of the UI roadmap
([cl-stack#1134](https://github.com/egao1980/cl-stack/issues/1134)).

The contract is the "UY contract" section of
[`docs/capabilities/ui.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md)
in egao1980/cl-stack, and the Rove tests in `tests/`. **Status: contract only.** The exported names
exist as stubs that signal "not implemented".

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

```sh
cl-repo test
```

MIT.
