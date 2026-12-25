(in-package #:ui-layout/tests)

;;; Shared helpers of the UY contract tests. Brief: cl-stack
;;; docs/capabilities/ui.md, "UY contract", "UY contract decisions", "Tests
;;; (slice UY)". Only exported names are used, of ui-layout and of everything
;;; it stands on.
;;;
;;; Rove traps kept in mind here: a handler that must see a condition is bound
;;; inside the helper that makes the call, never around an OK form; restarts
;;; are invoked inside the handler; a call whose value is unused is stored in
;;; *SINK* so the compiler cannot drop it.

(defvar *sink* nil "Where a test puts a value it only needs computed.")

;;; ---- backends, as fixtures ----

(deffixture cassowary ()
  (yield (make-instance 'optimize-backend-cassowary:cassowary-backend)))

(deffixture qp ()
  (yield (make-instance 'optimize-backend-qp:qp-backend)))

(deffixture osqp ()
  (yield (make-instance 'optimize-backend-osqp:osqp-backend)))

;;; ---- names ----

(defun v (attribute subject)
  (layout-variable attribute subject))

(defun newline-lines (&rest lines)
  "LINES joined by #\\Newline, none after the last."
  (format nil "~{~A~^~%~}" lines))

;;; ---- conditions ----

(defun refusal-reason (thunk)
  "The reason of the LAYOUT-SYNTAX-ERROR THUNK signals; :NONE when it returns."
  (handler-case (progn (setf *sink* (funcall thunk)) :none)
    (layout-syntax-error (c) (layout-syntax-error-reason c))))

(defun infeasible-report (thunk)
  "The report of the LAYOUT-INFEASIBLE THUNK signals; NIL when it returns."
  (handler-case (progn (setf *sink* (funcall thunk)) nil)
    (layout-infeasible (c) (layout-infeasible-report c))))

(defun call-continuing (thunk)
  "THUNK with every LAYOUT-INFEASIBLE answered by CONTINUE.
-> its values as a list, and the reports signalled, oldest first."
  (let ((reports nil))
    (let ((values (multiple-value-list
                   (handler-bind ((layout-infeasible
                                    (lambda (c)
                                      (push (layout-infeasible-report c) reports)
                                      (continue c))))
                     (funcall thunk)))))
      (values values (nreverse reports)))))

(defun call-removing (names thunk)
  "THUNK with the first LAYOUT-INFEASIBLE answered by REMOVE-CONSTRAINTS of NAMES.
-> its values as a list, and how many times the condition was signalled."
  (let ((count 0))
    (let ((values (multiple-value-list
                   (handler-bind ((layout-infeasible
                                    (lambda (c)
                                      (when (= 1 (incf count))
                                        (remove-constraints names c)))))
                     (funcall thunk)))))
      (values values count))))

;;; ---- layouts used by several suites ----

(defparameter +panels+ '("nav" "main" "side"))

(defun full-height (keys)
  "Constraints: every key spans the container from top to bottom."
  (append (align 'top (cons :self keys)) (align 'bottom (cons :self keys))))

(defun workbench-constraints ()
  "The brief's example: three panels in a row with gaps of 8. Positions 0-3 are
the row, 4-9 the heights, 10 the minimum of main."
  (append (row +panels+ :gap 8 :within :self)
          (full-height +panels+)
          '((>= (width "main") 400)
            (:constraint equal-sides (= (width "nav") (width "side")) :strength :medium)
            (:constraint nav-wide (= (width "nav") 240) :strength :weak))))

(defun workbench (width &optional (height 600))
  (make-layout :children +panels+ :constraints (workbench-constraints)
               :width width :height height))

(defun cramped (&optional (width 500))
  "Infeasible at 500 with one irreducible core: the container's width,
MAIN-MIN, NAV-FIXED and the constraint at position 2."
  (make-layout
   :children '("nav" "main") :width width :height 300
   :constraints '((:constraint main-min (>= (width "main") 400))
                  (:constraint nav-fixed (= (width "nav") 240))
                  (<= (+ (width "nav") (width "main")) (width :self))
                  (= (left "nav") 0)
                  (= (left "main") (right "nav"))
                  (= (top "nav") 0)
                  (= (top "main") 0)
                  (= (height "nav") (height :self))
                  (= (height "main") (height :self))
                  (:constraint main-fill (= (right "main") (width :self)) :strength :weak)
                  (:constraint nav-wish (= (width "nav") 240) :strength :weak))))

(defun shares (&key violation (weights '(1 1 1)) extra (width 480))
  "Three panels that fill a row of WIDTH and wish, weakly, to be 100, 200 and
300 wide."
  (let ((keys '("a" "b" "c")))
    (make-layout
     :children keys :width width :height 100 :violation violation
     :constraints (append (row keys :within :self)
                          (full-height keys)
                          (loop for key in keys
                                for wish in '(100 200 300)
                                for weight in weights
                                for name in '(wish-a wish-b wish-c)
                                collect `(:constraint ,name (= (width ,key) ,wish)
                                          :strength (:weak ,weight)))
                          extra))))

;;; ---- a program and a headless run ----

(defclass test-program ()
  ((model :initarg :model :initform nil)
   (view :initarg :view))
  (:documentation "VIEW (model) -> a tree. A message becomes the model."))

(defmethod ui:ui-init ((p test-program))
  (slot-value p 'model))

(defmethod ui:ui-update ((p test-program) model message)
  (declare (ignore model))
  message)

(defmethod ui:ui-view ((p test-program) model)
  (funcall (slot-value p 'view) model))

(defvar *run-counter* 0)

(defun call-with-run (function program)
  "FUNCTION on a headless run of PROGRAM with agent access; UI-STOP on every exit."
  (let ((run (headless:make-headless-ui
              program :agent-access :act
              :name (format nil "ui-layout-test-~D" (incf *run-counter*)))))
    (unwind-protect (funcall function run)
      (ui:ui-stop run))))

(defmacro with-run ((var program) &body body)
  `(call-with-run (lambda (,var) ,@body) ,program))

(defun view-program (view &optional model)
  (make-instance 'test-program :model model :view view))

(defun send-step (run message)
  (ui:ui-send message run)
  (headless:ui-step run))

(defun set-facts (run key-path &rest plist)
  "Report the layout facts of PLIST (what value ...) for the node at KEY-PATH,
as the display."
  (loop for (what value) on plist by #'cddr
        do (ui:ui-set-view-fact run :display (layout-fact-name key-path what) value)))

;;; ---- snapshots: (class key props children) ----

(defun find-snapshot (roots key-path)
  (let ((entry (find (first key-path) roots :key #'second :test #'equal)))
    (cond ((null entry) nil)
          ((null (rest key-path)) entry)
          (t (find-snapshot (fourth entry) (rest key-path))))))

(defun snap (run key-path)
  (find-snapshot (headless:ui-snapshot run) key-path))

(defun snap-prop (run key-path prop)
  (cdr (assoc prop (third (snap run key-path)))))

(defun snap-child-keys (run key-path)
  (mapcar #'second (fourth (snap run key-path))))
