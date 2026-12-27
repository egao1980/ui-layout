(in-package #:ui-layout/tests)

;;; Shared helpers of the layout rules contract (ui-layout 0.5.0). Brief:
;;; cl-stack docs/capabilities/ui.md, "Layout rules contract".

;;; ---- one responsive layout ----
;;;
;;; Below 600 the panels are stacked; from 600 "side" is under "main", beside
;;; "nav"; from 1000 they are three columns. Each arrangement has one optimum.

(defun stacked-panels ()
  "At W by 600: each panel W by 200, one under the other."
  (append (column +panels+ :within :self)
          (equal-heights +panels+)
          (align 'left (cons :self +panels+))
          (align 'right (cons :self +panels+))))

(defun two-columns ()
  "At W by 600: nav 200 by 600; main and side W-200 by 300 beside it."
  (append (row '("nav" "main") :within :self)
          '((= (width "nav") 200))
          (align 'top '(:self "nav"))
          (align 'bottom '(:self "nav"))
          (column '("main" "side") :within :self)
          (equal-heights '("main" "side"))
          (align 'left '("main" "side"))
          (align 'right '("main" "side"))))

(defun three-columns ()
  "At W by 600: nav 200, main W-400, side 200, all 600 high."
  (append (row +panels+ :within :self)
          '((= (width "nav") 200) (= (width "side") 200))
          (full-height +panels+)))

(defparameter +responsive-rules+
  '((rule (:apply stacked) :- (not (:width :medium)) (not (:width :wide)))
    (rule (:apply two) :- (:width :medium))
    (rule (:apply three) :- (:width :wide))))

(defun width-classes (&optional (margin nil margin-p))
  (let ((rest (when margin-p (list margin))))
    `((:width (:medium 600 ,@rest) (:wide 1000 ,@rest)))))

(defun responsive (&rest options &key (breakpoints (width-classes 0)) &allow-other-keys)
  "The element of the three arrangements; margins of 0 when not said otherwise."
  (apply #'layout-rules
         :breakpoints breakpoints
         :rules +responsive-rules+
         :constraints `((stacked ,@(stacked-panels))
                        (two ,@(two-columns))
                        (three ,@(three-columns)))
         (loop for (key value) on options by #'cddr
               unless (eq key :breakpoints) append (list key value))))

(defun written-out (width)
  "The constraints of the arrangement at WIDTH, with no rules."
  (cond ((< width 600) (stacked-panels))
        ((< width 1000) (two-columns))
        (t (three-columns))))

(defun responsive-layout (width &rest options)
  (make-layout :children +panels+ :width width :height 600
               :constraints (list (apply #'responsive options))))

(defun arranged (width)
  "The rectangles of the arrangement written out at WIDTH, worked out by hand."
  (cond ((< width 600) `(("nav" 0 0 ,width 200) ("main" 0 200 ,width 200)
                         ("side" 0 400 ,width 200)))
        ((< width 1000) `(("nav" 0 0 200 600) ("main" 200 0 ,(- width 200) 300)
                          ("side" 200 300 ,(- width 200) 300)))
        (t `(("nav" 0 0 200 600) ("main" 200 0 ,(- width 400) 600)
             ("side" ,(- width 200) 0 200 600)))))

(defun ruled-ids (layout)
  (mapcar #'second (layout-ruled-constraints layout)))

(defun arrangement (layout)
  "STACKED, TWO or THREE: the set of LAYOUT that applies."
  (cond ((member 'stacked-0 (ruled-ids layout)) 'stacked)
        ((member 'two-0 (ruled-ids layout)) 'two)
        ((member 'three-0 (ruled-ids layout)) 'three)))

(defun flag-rules (&rest rules)
  "An element whose sets A, B and C each hold one wish; RULES say which apply."
  (layout-rules :rules rules
                :constraints '((a (:constraint wish-a (= (width "nav") 1) :strength :weak))
                               (b (:constraint wish-b (= (width "nav") 2) :strength :weak))
                               (c (:constraint wish-c (= (width "nav") 3) :strength :weak)))))

(defun flags (element &rest options)
  "The ids that apply in a layout of the panels with ELEMENT."
  (ruled-ids (apply #'make-layout :constraints (list element)
                                  (append options
                                          (list :children +panels+ :width 100 :height 100)))))

;;; ---- counting what the logic backend is asked ----

(defclass counting-logic (logic-backend-datalog:datalog-backend)
  ((calls :initform 0 :accessor logic-calls))
  (:documentation "The Datalog backend, counting every question and write."))

(macrolet ((counted (&rest functions)
             `(progn
                ,@(loop for (function . arguments) in functions
                        collect `(defmethod ,function :before
                                     ((backend counting-logic) ,@arguments)
                                   (declare (ignore ,@arguments))
                                   (incf (logic-calls backend)))))))
  (counted (logic:backend-make-state)
           (logic:backend-add-rules state rules meter)
           (logic:backend-update state assert retract meter)
           (logic:backend-assume state rules facts meter)
           (logic:backend-query state pattern meter)
           (logic:backend-facts state relation)
           (logic:backend-explain state fact)
           (logic:backend-copy-state state rules)))

(defmacro with-counting-logic ((backend) &body body)
  `(let* ((,backend (make-instance 'counting-logic))
          (logic:*logic-backend* ,backend))
     ,@body))

(defun logic-calls-during (backend thunk)
  (let ((before (logic-calls backend)))
    (funcall thunk)
    (- (logic-calls backend) before)))

;;; ---- what a solver's session is changed by ----

(defvar *changed-rows* :off
  "The rows removed from and added to a solver's session, newest first, or :OFF.")

(defmethod opt:session-change :before ((session opt:session) change)
  (when (and (listp *changed-rows*) (member (first change) '(:add-row :remove-row)))
    (push (list (first change) (second change)) *changed-rows*)))

(defun changed-rows (thunk)
  "-> ((:remove-row ID) or (:add-row ID) ...), sorted, that THUNK does to sessions."
  (let ((*changed-rows* '()))
    (funcall thunk)
    (sort (copy-list *changed-rows*) #'string< :key #'prin1-to-string)))

(defun row-changes (removed added)
  "What CHANGED-ROWS answers for the ids REMOVED and ADDED."
  (sort (append (loop for id in removed collect (list :remove-row id))
                (loop for id in added collect (list :add-row id)))
        #'string< :key #'prin1-to-string))

;;; ---- trees ----

(defun panel-boxes (&optional (keys +panels+))
  (loop for key in keys collect (leaf key 10 10)))

(defun responsive-box (&rest options)
  (box "w" :children (panel-boxes) :constraints (list (apply #'responsive options))))

(defun panel-rectangles (tree &rest path)
  "The rectangles of the panels in the container at PATH of TREE, as a layout has them."
  (loop for key in +panels+
        for rectangle = (layout-tree-rectangle tree (append path (list key)))
        when rectangle collect (cons key rectangle)))

(defun tree-arrangement (tree &rest path)
  (arrangement (layout-tree-layout tree path)))
