(in-package #:ui-layout)

;;; Sessions (brief: "UY contract", Sessions).
;;;
;;; Rules of this file:
;;; - A session's state is its own: the layout as it stands, the wishes in the
;;;   order first suggested, the rectangles of the last feasible update, the
;;;   last status and report. Nothing is read back from the solver's session
;;;   but the values and the core of an update.
;;; - There is one way to change the layout, RETARGET: the next layout is made
;;;   as data (so every refusal of ui-layout and of MAKE-PROBLEM happens before
;;;   the solver's session is touched), then the solver's session is brought to
;;;   it by the difference of the two layouts' rows, in an order in which a
;;;   variable is never removed while a row or a wish names it. A non-local
;;;   exit on the way undoes what was done: a refused change leaves the
;;;   session as it was.
;;; - Changes do not solve; UPDATE-LAYOUT does. A session's answers are not
;;;   judged: sessions are for the exact default backend.
;;; - An update that cannot hold keeps the rectangles.

(defclass layout-session ()
  ((layout :initarg :layout :accessor session-layout :reader layout-session-layout
           :documentation "The layout as it stands.")
   (solver :initarg :solver :reader session-solver
           :documentation "optimize-protocol's session.")
   (wishes :initform '() :accessor session-wishes
           :documentation "((ATTRIBUTE SUBJECT VALUE STRENGTH) ...), first suggested first.")
   (rectangles :initform '() :accessor session-rectangles
               :documentation "The rectangles of the last feasible update.")
   (size :initform nil :accessor session-size
         :documentation "(WIDTH HEIGHT) of the container after that update.")
   (status :initform nil :accessor session-status :reader layout-session-status
           :documentation "The status of the last update; NIL before the first.")
   (report :initform nil :accessor session-report :reader layout-session-report
           :documentation "The report of the last update when it was infeasible."))
  (:documentation "A layout that follows changes and answers with deltas."))

(defmethod print-object ((session layout-session) stream)
  (print-unreadable-object (session stream :type t :identity t)
    (format stream "~(~A~)" (session-status session))))

(defun make-layout-session (layout &key (backend *layout-backend*))
  "A session that keeps LAYOUT solved on BACKEND while it changes. It does not
solve: UPDATE-LAYOUT does. A backend that refuses the problem refuses here."
  (check-type layout layout)
  (make-instance 'layout-session
                 :layout layout
                 :solver (optimize-protocol:make-session
                          (apply #'optimize-protocol:make-problem (layout-problem layout))
                          :backend backend)))

(defun layout-session-suggestions (session)
  "The wishes of SESSION, ((ATTRIBUTE SUBJECT VALUE STRENGTH) ...), in the
order first suggested. A fresh tree."
  (copy-tree (session-wishes session)))

(defun layout-session-rectangles (session)
  "The rectangles of SESSION's last feasible update, ((KEY LEFT TOP WIDTH
HEIGHT) ...) in child order. A fresh list."
  (mapcar #'copy-list (session-rectangles session)))

(defun layout-session-size (session)
  "(WIDTH HEIGHT) of the container after SESSION's last feasible update, NIL
before the first. A fresh list."
  (copy-list (session-size session)))

;;; ---- bringing the solver's session to another layout ----

(defun variable-form-name (form)
  "The variable of FORM, an element of a problem's :variables."
  (if (consp form) (first form) form))

(defun rows-missing (rows others)
  "The rows of ROWS that are no row of OTHERS: same id, relation and options."
  (let ((present (make-hash-table :test #'equal)))
    (dolist (row others)
      (setf (gethash (row-constraint row) present) t))
    (remove-if (lambda (row) (gethash (row-constraint row) present)) rows)))

(defun wish-variable (wish)
  (layout-variable (first wish) (second wish)))

(defun retarget (session next)
  "Make NEXT, a checked layout, the layout of SESSION by changes to the
solver's session. Wishes and rectangles of children that left are dropped.
A different :violation is refused. -> T"
  (let* ((solver (session-solver session))
         (current (session-layout session))
         (subjects (layout-subjects next))
         (staying (lambda (subject) (member subject subjects :test #'equal)))
         (old-variables (variable-forms (layout-subjects current)))
         (new-variables (variable-forms subjects))
         (undo '())
         (done nil))
    (unless (equal (layout-violation next) (layout-violation current))
      (refuse (layout-violation next) :violation))
    (flet ((act (action inverse)
             (funcall action)
             (push inverse undo)))
      (unwind-protect
           (progn
             ;; wishes of subjects that left
             (dolist (wish (session-wishes session))
               (unless (funcall staying (second wish))
                 (let ((variable (wish-variable wish))
                       (value (third wish))
                       (strength (fourth wish)))
                   (act (lambda ()
                          (optimize-protocol:remove-edit-variable solver variable))
                        (lambda ()
                          (optimize-protocol:add-edit-variable solver variable strength)
                          (optimize-protocol:suggest-value solver variable value))))))
             ;; rows that went
             (dolist (row (rows-missing (layout-rows current) (layout-rows next)))
               (let ((row row))
                 (act (lambda ()
                        (optimize-protocol:remove-constraint solver (row-id row)))
                      (lambda ()
                        (optimize-protocol:add-constraint solver (row-constraint row))))))
             ;; variables that went, then the new ones
             (dolist (form (set-difference old-variables new-variables :test #'equal))
               (let ((form form))
                 (act (lambda ()
                        (optimize-protocol:remove-variable solver (variable-form-name form)))
                      (lambda ()
                        (optimize-protocol:add-variable solver form)))))
             (dolist (form (set-difference new-variables old-variables :test #'equal))
               (let ((form form))
                 (act (lambda ()
                        (optimize-protocol:add-variable solver form))
                      (lambda ()
                        (optimize-protocol:remove-variable solver (variable-form-name form))))))
             ;; rows that came
             (dolist (row (rows-missing (layout-rows next) (layout-rows current)))
               (let ((row row))
                 (act (lambda ()
                        (optimize-protocol:add-constraint solver (row-constraint row)))
                      (lambda ()
                        (optimize-protocol:remove-constraint solver (row-id row))))))
             (setf done t))
        (unless done
          (mapc #'funcall undo))))
    (setf (session-layout session) next
          (session-wishes session) (remove-if-not staying (session-wishes session)
                                                  :key #'second)
          (session-rectangles session) (remove-if-not staying (session-rectangles session)
                                                      :key #'first))
    t))

;;; ---- changes ----

(defun layout-session-follow (session layout)
  "SESSION's layout becomes LAYOUT, by changes to the solver's session:
constraints, content rows and variables that went are removed, new ones
added. Wishes on a child that left are dropped, and so is its rectangle. A class
of a breakpoint is entered from the one SESSION's layout is in. A different
:violation is refused (:violation). -> T"
  (check-type layout layout)
  (retarget session (layout-settled layout (session-layout session))))

(defun layout-resize (session width height)
  "Give SESSION's container the size WIDTH by HEIGHT. -> T"
  (retarget session (layout-with (session-layout session) :width width :height height)))

(defun layout-add-constraint (session constraint)
  "Add CONSTRAINT, (:constraint NAME RELATION [:strength S]), after the others
of SESSION's layout, checked as MAKE-LAYOUT checks. A bare relation is
refused (:form), and so is a name in use (:name). -> the name"
  (unless (named-constraint-p constraint)
    (refuse constraint :form))
  (let ((layout (session-layout session)))
    (retarget session
              (layout-with layout
                           :constraints (append (layout-constraints layout)
                                                (list constraint))))
    (second constraint)))

(defun layout-remove-constraint (session name)
  "Remove the constraint named NAME from SESSION's layout. No such name, or a
position, is refused (:name). -> T"
  (let ((layout (session-layout session)))
    (unless (and (name-p name)
                 (find name (remove-if-not #'named-constraint-p (layout-constraints layout))
                       :key #'second))
      (refuse name :name))
    (retarget session (layout-without layout (list name)))))

;;; ---- wishes ----

(defun find-wish (session attribute subject)
  (find-if (lambda (wish)
             (and (eq attribute (first wish)) (equal subject (second wish))))
           (session-wishes session)))

(defun wish-subject (session attribute subject)
  "-> ui-layout's symbol of ATTRIBUTE and its variable for SUBJECT, a subject
of SESSION's layout; else refused."
  (let ((variable (layout-variable attribute subject)))
    (unless (member subject (layout-subjects (session-layout session)) :test #'equal)
      (refuse subject :subject))
    (values (variable-attribute attribute) variable)))

(defun make-edit-variable (solver variable strength value)
  "Make VARIABLE an edit variable of SOLVER at STRENGTH, wished to be VALUE.
-> the value as the solver took it. On a non-local exit VARIABLE is no edit
variable: a strength or a value that is refused leaves none behind."
  (optimize-protocol:add-edit-variable solver variable strength)
  (let ((done nil))
    (unwind-protect
         (multiple-value-prog1 (optimize-protocol:suggest-value solver variable value)
           (setf done t))
      (unless done
        (optimize-protocol:remove-edit-variable solver variable)))))

(defun layout-suggest (session attribute subject value &optional (strength :strong))
  "Wish the variable of ATTRIBUTE (left, top, width or height) of SUBJECT to be
VALUE, at STRENGTH: optimize-protocol's edit variable. A later wish for the
same variable replaces the value. A wish optimize-protocol refuses (its
strength or its value) leaves SESSION as it was. -> the value as a rational"
  (check-type value real)
  (multiple-value-bind (attribute variable) (wish-subject session attribute subject)
    (let ((solver (session-solver session))
          (wish (find-wish session attribute subject)))
      (cond ((null wish)
             (let ((value (make-edit-variable solver variable strength value)))
               (setf (session-wishes session)
                     (append (session-wishes session)
                             (list (list attribute subject value (copy-tree strength)))))
               value))
            ((equal strength (fourth wish))
             (setf (third wish) (optimize-protocol:suggest-value solver variable value)))
            (t
             ;; another strength: the edit variable is made again; if the
             ;; strength or the value is refused the wish is as it was
             (let ((done nil))
               (optimize-protocol:remove-edit-variable solver variable)
               (unwind-protect
                    (let ((value (make-edit-variable solver variable strength value)))
                      (setf done t
                            (fourth wish) (copy-tree strength)
                            (third wish) value))
                 (unless done
                   (make-edit-variable solver variable (fourth wish) (third wish))))))))))

(defun layout-end-suggestion (session attribute subject)
  "End the wish for ATTRIBUTE of SUBJECT. -> T, or NIL when there was none"
  (multiple-value-bind (attribute variable) (wish-subject session attribute subject)
    (let ((wish (find-wish session attribute subject)))
      (when wish
        (optimize-protocol:remove-edit-variable (session-solver session) variable)
        (setf (session-wishes session) (remove wish (session-wishes session)))
        t))))

;;; ---- updating ----

(defun rectangle-delta (layout old new)
  "((KEY OLD NEW) ...) for the children of LAYOUT, in child order, whose
rectangle in NEW is not the one in OLD; OLD is NIL for a child without one.
The answer shares nothing with OLD and NEW."
  (loop for key in (layout-children layout)
        for before = (rest (assoc key old :test #'equal))
        for after = (rest (assoc key new :test #'equal))
        unless (equal before after)
          collect (list key (copy-list before) (copy-list after))))

(defun settle (session)
  "Take the solver's values as SESSION's rectangles and size. -> the delta"
  (let* ((layout (session-layout session))
         (values (optimize-protocol:session-values (session-solver session)))
         (value (lambda (variable) (cdr (assoc variable values))))
         (new (layout-rectangles layout value))
         (delta (rectangle-delta layout (session-rectangles session) new)))
    (setf (session-size session) (container-size value)
          (session-rectangles session) new
          (session-report session) nil)
    delta))

(defun update-layout (session)
  "Solve SESSION's layout as it stands. -> the delta ((KEY OLD NEW) ...), in
child order, of the rectangles that changed since the last feasible update,
and the status.

An update that cannot hold stores the report, keeps the rectangles and signals
LAYOUT-INFEASIBLE with the restarts CONTINUE (-> NIL and :infeasible) and
REMOVE-CONSTRAINTS (removes the constraints named from the session's layout
and updates again)."
  (loop
    (let* ((solver (session-solver session))
           (status (nth-value 1 (optimize-protocol:update solver))))
      (setf (session-status session) status)
      (case status
        ((:optimal :feasible)
         (return (values (settle session) status)))
        (:infeasible
         (let ((report (make-report (session-layout session)
                                    (optimize-protocol:session-infeasible-core solver))))
           (setf (session-report session) report)
           (restart-case (error 'layout-infeasible :report report)
             (continue ()
               :report "Keep the last rectangles and return NIL and :infeasible."
               (return (values nil :infeasible)))
             (remove-constraints (names)
               :report "Remove the constraints named from the session's layout and update again."
               :interactive (lambda ()
                              (read-restart-argument "Names and positions (evaluated)"))
               (retarget session (layout-without (session-layout session) names))))))
        (t (return (values nil status)))))))
