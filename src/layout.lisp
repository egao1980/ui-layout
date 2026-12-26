(in-package #:ui-layout)

;;; The layout as data and its problem (brief: "UY contract", The layout as
;;; data, The problem).
;;;
;;; Rules of this file:
;;; - A layout is immutable. MAKE-LAYOUT checks it once, by building its rows;
;;;   LAYOUT-WITH makes another layout.
;;; - The rows are the one list everything else reads: LAYOUT-PROBLEM projects
;;;   them to the plist MAKE-PROBLEM takes, a report filters them, a session
;;;   takes the difference of two layouts' rows. Their order is the problem's
;;;   order: container rows, constraints, content rows; then the bounds of the
;;;   variables, which are rows of a report only.
;;; - Every row has an explicit id, the position of a bare relation included,
;;;   so optimize-protocol never numbers a row itself.
;;; - ui-layout refuses its own reasons; the rest is judged by
;;;   OPTIMIZE-PROTOCOL:MAKE-PROBLEM when the layout is made, and its
;;;   condition passes unchanged.

;;; ---- names of variables and content rows ----

(defun variables-symbol (subject suffix)
  "The symbol TEXT.suffix of ui-layout/variables, SUFFIX in lower case."
  (intern (format nil "~A.~(~A~)" (subject-text subject) (symbol-name suffix))
          '#:ui-layout/variables))

(defun layout-variable (attribute subject)
  "The variable of ATTRIBUTE (left, top, width or height, by name) of SUBJECT
(:self or a key): a symbol named TEXT.attribute in ui-layout/variables."
  (let ((attribute (or (variable-attribute attribute) (refuse attribute :attribute))))
    (unless (subject-p subject)
      (refuse subject :subject))
    (variables-symbol subject attribute)))

(defparameter +content-rows+
  '((:min-width :min-width >= width)
    (:max-width :max-width <= width)
    (:resist-width :natural-width >= width :strength :strong)
    (:hug-width :natural-width <= width :strength :weak)
    (:prefer-width :preferred-width >= width :strength :medium)
    (:ease-width :preferred-width <= width :strength (:weak 1/1000))
    (:min-height :min-height >= height)
    (:max-height :max-height <= height)
    (:resist-height :natural-height >= height :strength :strong)
    (:hug-height :natural-height <= height :strength :weak)
    (:prefer-height :preferred-height >= height :strength :medium)
    (:ease-height :preferred-height <= height :strength (:weak 1/1000)))
  "The rows a child's content sizes give, in the problem's order: the kind of
the row's id, the size it reads, the relation, the attribute, and the row's
options. A minimum and a maximum are required; a natural size is resisted
at :strong and hugged at :weak; a preferred size gives way before a natural
one and takes what is left over before a natural one does.")

(defparameter +content-sizes+
  '(:natural-width :preferred-width :min-width :max-width
    :natural-height :preferred-height :min-height :max-height)
  "The sizes a content entry may state.")

(defun layout-content-id (kind subject)
  "The id of the content row KIND of SUBJECT: a symbol named TEXT.kind in
ui-layout/variables. KIND is one of :min-width :max-width :resist-width
:hug-width :prefer-width :ease-width and the same six for the height."
  (unless (assoc kind +content-rows+)
    (refuse kind :content))
  (unless (subject-p subject)
    (refuse subject :subject))
  (variables-symbol subject kind))

;;; ---- rows ----

(defstruct (problem-row (:conc-name row-)
                        (:constructor make-row (id kind form expanded &optional options))
                        (:copier nil)
                        (:predicate nil))
  "One row of a layout: its ID, its KIND (:container, :constraint, :content
or :bound), its FORM over subjects for a report, its EXPANDED relation over
variables, and the OPTIONS written after the relation (the strength)."
  (id nil :read-only t)
  (kind nil :read-only t)
  (form nil :read-only t)
  (expanded nil :read-only t)
  (options nil :read-only t))

(defun row-constraint (row)
  "ROW as a constraint of the problem: (:constraint ID EXPANDED . OPTIONS)."
  `(:constraint ,(row-id row) ,(row-expanded row) ,@(row-options row)))

(defun term-expansion (term)
  "The variable of a checked TERM, or its shorthand's sum of variables."
  (destructuring-bind (attribute subject) (term-mention term)
    (let ((shorthand (assoc attribute +shorthands+)))
      (if shorthand
          (sublis (loop for variable in +variable-attributes+
                        collect (cons variable (layout-variable variable subject)))
                  (cdr shorthand))
          (layout-variable attribute subject)))))

(defun expand-relation (relation subjects)
  "RELATION with its terms replaced by variables; a term that is not one of
SUBJECTS' is refused."
  (map-terms (lambda (term) (term-expansion (check-term term subjects))) relation))

(defun container-rows (width height)
  "The rows of the container's place and size. A :NATURAL size is a wish to be
small that is weaker than any a program writes without a weight."
  (loop for (id attribute value) in `((:container-left left 0)
                                      (:container-top top 0)
                                      (:container-width width ,width)
                                      (:container-height height ,height))
        for variable = (layout-variable attribute :self)
        collect (if (eq value :natural)
                    (make-row id :container `(<= (,attribute :self) 0) `(<= ,variable 0)
                              '(:strength (:weak 1/1000)))
                    (make-row id :container `(= (,attribute :self) ,value)
                              `(= ,variable ,value)))))

(defun constraint-row (constraint position subjects)
  "The row of CONSTRAINT at POSITION of a layout's list, checked."
  (unless (and (consp constraint) (proper-list-p constraint))
    (refuse constraint :form))
  (if (named-constraint-p constraint)
      (destructuring-bind (&optional (name nil name-p) (relation nil relation-p) &rest options)
          (rest constraint)
        (unless (and name-p relation-p)
          (refuse constraint :form))
        (unless (name-p name)
          (refuse name :name))
        (unless (consp relation)
          (refuse constraint :form))
        (make-row name :constraint relation (expand-relation relation subjects) options))
      (make-row position :constraint constraint (expand-relation constraint subjects))))

(defun constraint-rows (constraints subjects)
  (unless (proper-list-p constraints)
    (refuse constraints :form))
  (let ((names '()))
    (loop for constraint in constraints
          for position from 0
          for row = (constraint-row constraint position subjects)
          when (named-constraint-p constraint)
            do (when (member (row-id row) names)
                 (refuse (row-id row) :name))
               (push (row-id row) names)
          collect row)))

(defun check-content (content children)
  "CONTENT when it is a list of (KEY . plist), one entry per child at most,
the plist over the content sizes with non-negative reals, natural or
preferred in one direction but not both; else refused."
  (unless (proper-list-p content)
    (refuse content :content))
  (let ((keys '()))
    (dolist (entry content content)
      (unless (and (consp entry) (proper-list-p entry) (oddp (length entry)))
        (refuse entry :content))
      (let ((key (first entry)))
        (unless (and (member key children :test #'equal)
                     (not (member key keys :test #'equal)))
          (refuse entry :content))
        (push key keys))
      (loop with sizes = '()
            for (size value) on (rest entry) by #'cddr
            do (unless (and (member size +content-sizes+)
                            (not (member size sizes))
                            (realp value)
                            (not (minusp value)))
                 (refuse entry :content))
               (push size sizes)
            finally (when (or (subsetp '(:natural-width :preferred-width) sizes)
                              (subsetp '(:natural-height :preferred-height) sizes))
                      (refuse entry :content))))))

(defun content-rows (content children)
  "The rows of checked CONTENT: children in child order, each child's rows
in the order of +CONTENT-ROWS+."
  (loop for key in children
        for sizes = (rest (assoc key content :test #'equal))
        append (loop for (kind size relation attribute . options) in +content-rows+
                     for value = (getf sizes size)
                     when value
                       collect (make-row (layout-content-id kind key) :content
                                         `(,relation (,attribute ,key) ,(rational value))
                                         `(,relation ,(layout-variable attribute key)
                                                     ,(rational value))
                                         options))))

(defun bound-rows (subjects)
  "The lower bounds of the variables of SUBJECTS, in the order of the
variables, under the ids optimize-protocol gives them in a core."
  (loop for subject in subjects
        append (loop for attribute in '(width height)
                     collect (make-row `(:lower ,(layout-variable attribute subject)) :bound
                                       `(>= (,attribute ,subject) 0)
                                       nil))))

;;; ---- the layout ----

(defclass layout ()
  ((children :initarg :children :reader layout-children
             :documentation "The children's keys, in order.")
   (constraints :initarg :constraints :reader layout-constraints
                :documentation "The constraints, as given.")
   (width :initarg :width :reader layout-width :type (or (rational 0) (eql :natural))
          :documentation "The container's width, a rational or :NATURAL.")
   (height :initarg :height :reader layout-height :type (or (rational 0) (eql :natural))
           :documentation "The container's height, a rational or :NATURAL.")
   (content :initarg :content :reader layout-content
            :documentation "The content sizes, ((KEY . plist) ...), as given.")
   (violation :initarg :violation :reader layout-violation
              :documentation "optimize-protocol's :violation, or NIL.")
   (rows :initarg :rows :reader layout-rows
         :documentation "The rows of the problem, in the problem's order.")
   (problem :initarg :problem :reader layout-solver-problem
            :documentation "The optimize-protocol problem of LAYOUT-PROBLEM."))
  (:documentation "A layout as data: children, constraints, size, content sizes.
Immutable: LAYOUT-WITH answers another layout."))

(defmethod print-object ((layout layout) stream)
  (print-unreadable-object (layout stream :type t :identity t)
    (format stream "~A x ~A, children ~D, constraints ~D"
            (layout-width layout) (layout-height layout)
            (length (layout-children layout)) (length (layout-constraints layout)))))

(defun layout-subjects (layout)
  "The subjects of LAYOUT: :SELF, then the children in order."
  (cons :self (layout-children layout)))

(defun check-children (children)
  "CHILDREN when it is a list of keys with different texts; else refused."
  (unless (proper-list-p children)
    (refuse children :children))
  (let ((texts (list (subject-text :self))))
    (dolist (key children children)
      (unless (key-p key)
        (refuse key :children))
      (let ((text (subject-text key)))
        (when (member text texts :test #'string=)
          (refuse key :children))
        (push text texts)))))

(defun check-size (size)
  "SIZE as a rational when it is a non-negative real; else refused."
  (unless (and (realp size) (not (minusp size)))
    (refuse size :size))
  (rational size))

(defun check-container-size (size)
  "SIZE when it is :NATURAL, else as CHECK-SIZE has it."
  (if (eq size :natural) size (check-size size)))

(defun variable-forms (subjects)
  "The :variables of the problem: per subject LEFT TOP (WIDTH :lower 0)
(HEIGHT :lower 0)."
  (loop for subject in subjects
        append (list (layout-variable 'left subject)
                     (layout-variable 'top subject)
                     (list (layout-variable 'width subject) :lower 0)
                     (list (layout-variable 'height subject) :lower 0))))

(defun problem-plist (subjects rows violation)
  `(:variables ,(variable-forms subjects)
    :constraints ,(mapcar #'row-constraint rows)
    ,@(when violation `(:violation ,violation))))

(defun make-layout (&key children constraints width height content violation)
  "A layout: CHILDREN the keys in order, CONSTRAINTS in the grammar, WIDTH and
HEIGHT the container's size, each a real or :NATURAL (as small as the contents
allow), CONTENT the content sizes ((KEY . plist) ...), VIOLATION
optimize-protocol's. Signals LAYOUT-SYNTAX-ERROR for what the grammar refuses;
what is left is optimize-protocol's to judge, here."
  (let* ((children (check-children children))
         (subjects (cons :self children))
         (width (check-container-size width))
         (height (check-container-size height))
         (rows (append (container-rows width height)
                       (constraint-rows constraints subjects)
                       (content-rows (check-content content children) children))))
    (make-instance 'layout
                   :children children :constraints constraints
                   :width width :height height
                   :content content :violation violation
                   :rows rows
                   :problem (apply #'optimize-protocol:make-problem
                                   (problem-plist subjects rows violation)))))

(defun layout-with (layout &key (children nil children-p) (constraints nil constraints-p)
                             (width nil width-p) (height nil height-p)
                             (content nil content-p) (violation nil violation-p))
  "A new layout: LAYOUT with the keys given replaced (a key given as NIL
replaces), checked as MAKE-LAYOUT checks. LAYOUT is not changed."
  (check-type layout layout)
  (make-layout :children (if children-p children (layout-children layout))
               :constraints (if constraints-p constraints (layout-constraints layout))
               :width (if width-p width (layout-width layout))
               :height (if height-p height (layout-height layout))
               :content (if content-p content (layout-content layout))
               :violation (if violation-p violation (layout-violation layout))))

(defun layout-problem (layout)
  "The plist OPTIMIZE-PROTOCOL:MAKE-PROBLEM takes for LAYOUT, a pure function
of it: the variables of :self and of each child, then the container rows, the
constraints and the content rows, then :violation when there is one. The
answer is a fresh tree: it shares nothing with LAYOUT or with the constraints
LAYOUT was given, so changing it changes neither."
  (check-type layout layout)
  (copy-tree
   (problem-plist (layout-subjects layout) (layout-rows layout) (layout-violation layout))))

(defun layout-report-rows (layout)
  "Every row a core of LAYOUT can name, in the problem's order: the rows of
the problem, then the bounds of the variables."
  (append (layout-rows layout) (bound-rows (layout-subjects layout))))

(defun constraints-without (constraints names)
  "CONSTRAINTS without those whose id (a name, or the position of a bare
relation) is among NAMES. Other ids are ignored."
  (check-type names list)
  (loop for constraint in constraints
        for position from 0
        unless (member (constraint-id constraint position) names)
          collect constraint))

(defun layout-without (layout names)
  "LAYOUT without the constraints whose id is among NAMES."
  (layout-with layout
               :constraints (constraints-without (layout-constraints layout) names)))
