;;; ui-layout: layout constraints for ui-protocol, solved through
;;; optimize-protocol (slice UY). The contract is the sections "UY contract",
;;; "UY2 contract" and "Layout rules contract" of docs/capabilities/ui.md in
;;; egao1980/cl-stack, and the tests in tests/.
;;;
;;; Rules of this system:
;;; - Only what ui-protocol, optimize-protocol, optimize-protocol/acceptance,
;;;   optimize-backend-cassowary and logic-protocol export is used.
;;; - Which constraint gives way is optimize-protocol's strengths; whether an
;;;   inexact answer is good enough is optimize-protocol/acceptance criteria;
;;;   which constraints apply is logic-protocol's rules.
;;;   No tolerance and no precedence code here.

;;; The variables and the row ids of a layout's problem are interned here, so
;;; a problem prints and reads as data. Nothing else lives in this package.
(defpackage #:ui-layout/variables
  (:use))

(defpackage #:ui-layout
  (:use #:cl)
  (:export
   ;; attributes (recognised by name in any package)
   #:left #:top #:width #:height #:right #:bottom #:center-x #:center-y
   ;; helpers: each returns a fresh list of constraints
   #:row #:column #:equal-widths #:equal-heights #:align #:aspect #:named
   ;; the layout as data
   #:layout #:make-layout #:layout-with
   #:layout-children #:layout-constraints #:layout-width #:layout-height
   #:layout-content #:layout-violation
   #:layout-variable #:layout-content-id #:layout-problem
   ;; the node
   #:constrained #:constrained-constraints #:node-layout
   ;; view facts
   #:layout-fact-name #:view-facts-layout
   ;; solving
   #:*layout-backend* #:solve-layout #:check-layout #:layout-criteria
   #:layout-result #:layout-result-layout #:layout-result-status
   #:layout-result-rectangles #:layout-result-rectangle
   #:layout-result-solution #:layout-result-judgement
   #:layout-result-accepted-p #:layout-result-report
   #:pixel-rectangles
   ;; the report of an infeasible layout
   #:layout-report #:layout-report-layout #:layout-report-ids
   #:layout-report-core #:layout-report-text
   ;; sessions
   #:layout-session #:make-layout-session #:layout-session-layout
   #:layout-session-follow #:layout-resize
   #:layout-add-constraint #:layout-remove-constraint
   #:layout-suggest #:layout-end-suggestion #:layout-session-suggestions
   #:update-layout #:layout-session-status #:layout-session-rectangles
   #:layout-session-report
   ;; conditions and the restart of this system (CONTINUE and USE-VALUE are
   ;; CL's; USE-BACKEND is optimize-protocol's)
   #:layout-error #:layout-syntax-error
   #:layout-syntax-error-form #:layout-syntax-error-reason
   #:layout-infeasible #:layout-infeasible-report
   ;; 0.2.0: the vocabulary's containers as constraint sets
   #:stack-constraints
   #:grid-constraints
   #:split-constraints
   #:frame-constraints
   #:tabs-constraints
   #:form-constraints
   ;; 0.2.0: a container of natural size
   #:layout-result-size
   #:layout-session-size
   ;; 0.2.0: a tree of boxes
   #:box
   #:box-key
   #:box-keys
   #:box-children
   #:box-constraints
   #:box-content
   #:box-measured
   #:box-flexible
   #:box-scroll
   #:layout-tree
   #:make-layout-tree
   #:layout-tree-box
   #:layout-tree-follow
   #:layout-tree-resize
   #:layout-tree-scroll
   #:layout-tree-offset
   #:update-layout-tree
   #:layout-tree-rectangles
   #:layout-tree-rectangle
   #:layout-tree-extent
   #:layout-tree-status
   #:layout-tree-report
   #:layout-tree-infeasible
   #:layout-tree-infeasible-path
   #:remove-constraints
   ;; 0.5.0: rules that say which constraints apply
   #:layout-rules
   #:layout-facts
   #:layout-ruled-constraints
   #:layout-why
   #:layout-why-text
   #:layout-tree-facts
   #:layout-tree-assume
   #:layout-tree-layout
   #:agent-change-constraints
   #:layout-change-message
   #:view-layouts
   #:make-view-layouts
   #:update-view-layouts
   #:repeat-view-layouts
   #:view-layouts-rectangles
   #:view-layouts-problems))
