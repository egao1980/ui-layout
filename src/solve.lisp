(in-package #:ui-layout)

;;; Solving a layout (brief: "UY contract", Solving, Criteria, Conditions and
;;; restarts).
;;;
;;; Rules of this file:
;;; - The backend is an argument everywhere; *LAYOUT-BACKEND* is its default.
;;; - There is no numeric tolerance here. An answer is judged by
;;;   OPTIMIZE-PROTOCOL/ACCEPTANCE:ACCEPT with criteria that are data
;;;   (LAYOUT-CRITERIA); ui-layout compares nothing against a limit.
;;; - Conditions of optimize-protocol and their restarts pass unchanged: no
;;;   handler is established here.
;;; - An infeasible layout is LAYOUT-INFEASIBLE with the restarts CONTINUE,
;;;   USE-VALUE and REMOVE-CONSTRAINTS, established around the signal only. No
;;;   rectangle comes out of an infeasible layout.
;;; - PIXEL-RECTANGLES rounds because a caller asks for a grid; nothing else
;;;   rounds.

(defvar *layout-backend* (make-instance 'optimize-backend-cassowary:cassowary-backend)
  "The optimize-protocol backend layouts are solved on when none is given: a
Cassowary backend (exact rationals, strengths, sessions).")

;;; ---- rectangles ----

(defun layout-rectangles (layout value)
  "((KEY LEFT TOP WIDTH HEIGHT) ...) for the children of LAYOUT in child
order, the numbers read with RATIONAL from VALUE, a function of a variable. A
child one of whose variables has no value has no rectangle."
  (loop for key in (layout-children layout)
        for numbers = (loop for attribute in +variable-attributes+
                            collect (funcall value (layout-variable attribute key)))
        when (every #'realp numbers)
          collect (cons key (mapcar #'rational numbers))))

(defun container-size (value)
  "(WIDTH HEIGHT) of the container, the numbers read with RATIONAL from VALUE,
a function of a variable; NIL when one has no value."
  (let ((numbers (loop for attribute in '(width height)
                       collect (funcall value (layout-variable attribute :self)))))
    (when (every #'realp numbers)
      (mapcar #'rational numbers))))

(defun pixel-rectangles (rectangles &key (grid 1))
  "RECTANGLES on a grid: each edge is rounded to the nearest multiple of GRID
with CL:ROUND, and the width and height are the differences, so neighbours
that touched still touch."
  (unless (and (realp grid) (plusp grid))
    (refuse grid :size))
  (flet ((snap (edge) (* grid (round edge grid))))
    (loop for (key left top width height) in rectangles
          for snapped-left = (snap left)
          for snapped-top = (snap top)
          collect (list key snapped-left snapped-top
                        (- (snap (+ left width)) snapped-left)
                        (- (snap (+ top height)) snapped-top)))))

;;; ---- criteria ----

(defun layout-criteria (layout &key (grid 1))
  "Acceptance criteria for an answer to LAYOUT, as data: optimize-protocol's
default criteria and the fact (:accuracy-limit L), L = GRID / (2 max(1, width,
height)). An answer is too coarse when its stated relative accuracy, over the
container's extent, could move an edge by half a grid step. A :NATURAL size
counts as 0."
  (check-type layout layout)
  (unless (and (realp grid) (plusp grid))
    (refuse grid :size))
  (flet ((extent (size) (if (eq size :natural) 0 size)))
    (optimize-protocol/acceptance:extend-criteria
     optimize-protocol/acceptance:*default-criteria*
     :facts (list (list :accuracy-limit
                        (/ (rational grid)
                           (* 2 (max 1 (extent (layout-width layout))
                                     (extent (layout-height layout))))))))))

;;; ---- the result ----

(defclass layout-result ()
  ((layout :initarg :layout :reader layout-result-layout
           :documentation "The layout that was solved.")
   (solution :initarg :solution :reader layout-result-solution
             :documentation "optimize-protocol's solution.")
   (judgement :initarg :judgement :initform nil :reader layout-result-judgement
              :documentation "The acceptance judgement; NIL when infeasible.")
   (report :initarg :report :initform nil :reader layout-result-report
           :documentation "The report when infeasible, else NIL.")
   (size :initarg :size :initform nil :reader result-size
         :documentation "(WIDTH HEIGHT) of the container; NIL when infeasible.")
   (rectangles :initarg :rectangles :initform nil :reader layout-result-rectangles
               :documentation "((KEY LEFT TOP WIDTH HEIGHT) ...) in child order,
relative to the container; NIL when infeasible."))
  (:documentation "What SOLVE-LAYOUT answers."))

(defmethod print-object ((result layout-result) stream)
  (print-unreadable-object (result stream :type t :identity t)
    (format stream "~(~A~)" (layout-result-status result))))

(defun layout-result-status (result)
  "The status of RESULT's solution."
  (optimize-protocol:solution-status (layout-result-solution result)))

(defun layout-result-rectangle (result key)
  "(LEFT TOP WIDTH HEIGHT) of the child KEY in RESULT, or NIL."
  (rest (assoc key (layout-result-rectangles result) :test #'equal)))

(defun layout-result-size (result)
  "(WIDTH HEIGHT) of the container in RESULT, or NIL when it is infeasible.
A fresh list."
  (copy-list (result-size result)))

(defun layout-result-accepted-p (result)
  "True when RESULT's answer was judged and accepted."
  (let ((judgement (layout-result-judgement result)))
    (and judgement
         (optimize-protocol/acceptance:judgement-accepted-p judgement))))

(defun solved-result (layout solution judgement)
  (flet ((value (variable) (optimize-protocol:solution-value solution variable)))
    (make-instance 'layout-result
                   :layout layout :solution solution :judgement judgement
                   :size (container-size #'value)
                   :rectangles (layout-rectangles layout #'value))))

;;; ---- solving ----

(defun read-restart-argument (prompt)
  "One evaluated form read from *QUERY-IO*, as the argument list of a restart."
  (format *query-io* "~&~A: " prompt)
  (finish-output *query-io*)
  (list (eval (read *query-io*))))

(defun solve-layout (layout &key (backend *layout-backend*) criteria)
  "Solve LAYOUT on BACKEND and judge the answer with CRITERIA (default: the
layout's own, LAYOUT-CRITERIA). -> a LAYOUT-RESULT.

A layout whose required constraints cannot hold signals LAYOUT-INFEASIBLE with
the restarts CONTINUE (the infeasible result: no rectangles, the report),
USE-VALUE (solve another layout) and REMOVE-CONSTRAINTS (solve without the
constraints named); a layout that is still infeasible signals again.
optimize-protocol's OPTIMIZE-UNSUPPORTED and OPTIMIZE-NOT-ACCEPTED pass
unchanged, with their restarts."
  (check-type layout layout)
  (loop
    (let* ((problem (layout-solver-problem layout))
           (solution (optimize-protocol:solve problem :backend backend)))
      (if (eq :infeasible (optimize-protocol:solution-status solution))
          (let ((report (make-report
                         layout (optimize-protocol:infeasible-core problem :backend backend))))
            (restart-case (error 'layout-infeasible :report report)
              (continue ()
                :report "Return the infeasible result: no rectangles, the report."
                (return (make-instance 'layout-result
                                       :layout layout :solution solution :report report)))
              (use-value (other)
                :report "Solve another layout instead."
                :interactive (lambda () (read-restart-argument "A layout (evaluated)"))
                (check-type other layout)
                (setf layout other))
              (remove-constraints (names)
                :report "Solve the layout without the constraints named."
                :interactive (lambda ()
                               (read-restart-argument "Names and positions (evaluated)"))
                (setf layout (layout-without layout names)))))
          (multiple-value-bind (answer judgement)
              (optimize-protocol/acceptance:accept
               solution :criteria (or criteria (layout-criteria layout)))
            (return (solved-result layout answer judgement)))))))

(defun check-layout (layout &key (backend *layout-backend*))
  "NIL when the required constraints of LAYOUT can hold, else the report.
Signals nothing and judges nothing: the lint."
  (check-type layout layout)
  (multiple-value-bind (core infeasible-p)
      (optimize-protocol:infeasible-core (layout-solver-problem layout) :backend backend)
    (and infeasible-p (make-report layout core))))

(defun remove-constraints (names &optional condition)
  "Invoke the REMOVE-CONSTRAINTS restart with NAMES, a list of names and of
positions of bare relations: the layout is solved without them. Returns NIL
when no such restart is active, as CL:USE-VALUE does."
  (let ((restart (find-restart 'remove-constraints condition)))
    (when restart
      (invoke-restart restart names))))
