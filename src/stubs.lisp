(in-package #:ui-layout)

;;; Slice UY, the contract's stubs: every exported name exists with its
;;; signature and signals "not implemented". The implementation replaces this
;;; file (and the :file "stubs" entry of the system) with real sources.
;;; Contract: docs/capabilities/ui.md of cl-stack, "UY contract".

(defun not-implemented (name)
  (error "ui-layout: ~S is not implemented" name))

(defmacro define-stub (name lambda-list)
  "NAME with LAMBDA-LIST, signalling that it is not implemented."
  `(defun ,name ,lambda-list
     (declare (ignore ,@(loop for item in lambda-list
                              unless (member item lambda-list-keywords)
                                collect (if (consp item) (first item) item))))
     (not-implemented ',name)))

;;; ---- classes ----

(defclass layout () ()
  (:documentation "A layout as data: children, constraints, size, content sizes."))

(defclass layout-result () ()
  (:documentation "What SOLVE-LAYOUT answers."))

(defclass layout-report () ()
  (:documentation "Why a layout cannot hold: an irreducible core, as data and as text."))

(defclass layout-session () ()
  (:documentation "A layout that follows changes and answers with deltas."))

(defclass constrained (stack-ui:stack) ()
  (:documentation "A container whose children are placed by constraints. A backend
that does not know the class has a stack."))

(defvar *layout-backend* nil
  "The optimize-protocol backend layouts are solved on when none is given: a
Cassowary backend once implemented.")

;;; ---- helpers: constraints as data ----

(define-stub row (keys &key (gap 0) within))
(define-stub column (keys &key (gap 0) within))
(define-stub equal-widths (keys))
(define-stub equal-heights (keys))
(define-stub align (attribute keys))
(define-stub aspect (key ratio))
(define-stub named (prefix constraints &key strength))

;;; ---- the layout as data ----

(define-stub make-layout (&key children constraints width height content violation))
(define-stub layout-with (layout &key children constraints width height content violation))
(define-stub layout-children (layout))
(define-stub layout-constraints (layout))
(define-stub layout-width (layout))
(define-stub layout-height (layout))
(define-stub layout-content (layout))
(define-stub layout-violation (layout))
(define-stub layout-variable (attribute subject))
(define-stub layout-content-id (kind subject))
(define-stub layout-problem (layout))

;;; ---- the node ----

(define-stub constrained (children &key constraints (gap :m) (direction :vertical)
                                     id attrs key (enabled t) (visible t) a11y
                                     tooltip context-menu busy drag on-drop))
(define-stub constrained-constraints (node))
(define-stub node-layout (node &key width height content violation))

;;; ---- view facts ----

(define-stub layout-fact-name (key-path what))
(define-stub view-facts-layout (constraints children key-path view-facts &key violation))

;;; ---- solving ----

(define-stub solve-layout (layout &key backend criteria))
(define-stub check-layout (layout &key backend))
(define-stub layout-criteria (layout &key (grid 1)))
(define-stub layout-result-layout (result))
(define-stub layout-result-status (result))
(define-stub layout-result-rectangles (result))
(define-stub layout-result-rectangle (result key))
(define-stub layout-result-solution (result))
(define-stub layout-result-judgement (result))
(define-stub layout-result-accepted-p (result))
(define-stub layout-result-report (result))
(define-stub pixel-rectangles (rectangles &key (grid 1)))

;;; ---- the report ----

(define-stub layout-report-layout (report))
(define-stub layout-report-ids (report))
(define-stub layout-report-core (report))
(define-stub layout-report-text (report))

;;; ---- restarts ----

(define-stub remove-constraints (names &optional condition))

;;; ---- sessions ----

(define-stub make-layout-session (layout &key backend))
(define-stub layout-session-layout (session))
(define-stub layout-session-follow (session layout))
(define-stub layout-resize (session width height))
(define-stub layout-add-constraint (session constraint))
(define-stub layout-remove-constraint (session name))
(define-stub layout-suggest (session attribute subject value &optional (strength :strong)))
(define-stub layout-end-suggestion (session attribute subject))
(define-stub layout-session-suggestions (session))
(define-stub update-layout (session))
(define-stub layout-session-status (session))
(define-stub layout-session-rectangles (session))
(define-stub layout-session-report (session))
