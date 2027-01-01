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

;;; A program saved without its unused parts (Miser, strip level 3) loses each package that
;;; has no symbol in use, and no variable of a layout is there when it is saved. The symbol
;;; named here is in use as long as this function is, and so is its package.
(defun variables-package ()
  "The package ui-layout/variables."
  (symbol-package 'ui-layout/variables::home))

(defun variables-symbol (subject suffix)
  "The symbol TEXT.suffix of ui-layout/variables, SUFFIX in lower case."
  (intern (format nil "~A.~(~A~)" (subject-text subject) (symbol-name suffix))
          (variables-package)))

(defun layout-variable (attribute subject)
  "The variable of ATTRIBUTE (left, top, width or height, by name) of SUBJECT
(:self or a key): a symbol named TEXT.attribute in ui-layout/variables."
  (let ((attribute (or (variable-attribute attribute) (refuse attribute :attribute))))
    (unless (subject-p subject)
      (refuse subject :subject))
    (variables-symbol subject attribute)))

;;; A box that scrolls has two sizes: :SELF, what it holds, and the viewport, what
;;; it shows. A layout's VIEWPORT is NIL, or (WIDTH HEIGHT) with NIL in a direction
;;; that does not scroll: there the viewport is as large as :SELF.

(defparameter +viewport-text+ ":viewport"
  "The text of the viewport in the names of its variables.")

(defun viewport-term-p (term viewport children)
  "True when TERM, which has one argument, is about VIEWPORT. A child with the name
is the child, as it was before a viewport had a name."
  (and viewport
       (eq :viewport (second term))
       (notany (lambda (key) (or (eq :viewport key) (equal +viewport-text+ (subject-text key))))
               children)))

(defun viewport-size-in (attribute viewport)
  "What VIEWPORT says of ATTRIBUTE, width or height."
  (ecase attribute (width (first viewport)) (height (second viewport))))

(defun viewport-variable (attribute viewport)
  "The variable of the ATTRIBUTE, width or height, of VIEWPORT."
  (if (viewport-size-in attribute viewport)
      (variables-symbol +viewport-text+ attribute)
      (layout-variable attribute :self)))

(defun viewport-expansion (term viewport)
  "The variable of TERM, which is about VIEWPORT. Where the viewport stands is no
matter of the layout in it."
  (let ((attribute (first (term-mention term))))
    (unless (member attribute '(width height))
      (refuse term :attribute))
    (viewport-variable attribute viewport)))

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

(defun expand-relation (relation subjects viewport)
  "RELATION with its terms replaced by variables; a term that is not one of
SUBJECTS', :SELF and the children, or VIEWPORT's is refused."
  (map-terms (lambda (term)
               (if (viewport-term-p (check-term-form term) viewport (rest subjects))
                   (viewport-expansion term viewport)
                   (term-expansion (check-term term subjects))))
             relation))

(defun size-row (id attribute subject variable value)
  "The row that gives VARIABLE, the ATTRIBUTE of SUBJECT, its VALUE. A :NATURAL
size is a wish to be small that is weaker than any a program writes without a
weight."
  (if (eq value :natural)
      (make-row id :container `(<= (,attribute ,subject) 0) `(<= ,variable 0)
                '(:strength (:weak 1/1000)))
      (make-row id :container `(= (,attribute ,subject) ,value) `(= ,variable ,value))))

(defun container-rows (width height viewport)
  "The rows of the container's place and size, and of VIEWPORT's size."
  (append (loop for (id attribute value) in `((:container-left left 0)
                                              (:container-top top 0)
                                              (:container-width width ,width)
                                              (:container-height height ,height))
                collect (size-row id attribute :self (layout-variable attribute :self) value))
          (loop for (id attribute) in '((:viewport-width width) (:viewport-height height))
                for value = (viewport-size-in attribute viewport)
                when value
                  collect (size-row id attribute :viewport
                                    (viewport-variable attribute viewport) value))))

(defun constraint-row (constraint position subjects viewport)
  "The row of CONSTRAINT at POSITION of a layout's list, checked."
  (multiple-value-bind (name relation options) (constraint-parts constraint)
    (make-row (or name position) :constraint relation
              (expand-relation relation subjects viewport) options)))

(defun constraint-rows (decision subjects viewport)
  "The rows of the constraints that apply by DECISION, in their places."
  (let ((names '()))
    (prog1 (loop for (position . constraint) in (decided-constraints decision)
                 for row = (constraint-row constraint position subjects viewport)
                 when (named-constraint-p constraint)
                   do (when (member (row-id row) names)
                        (refuse (row-id row) :name))
                      (push (row-id row) names)
                 collect row)
      (when (decision-rulesets decision)
        (check-ids decision)))))

(defun reads-viewport-p (decision children)
  "True when a constraint that applies by DECISION has a term about the viewport."
  (loop for (nil . constraint) in (decided-constraints decision)
        for relation = (nth-value 1 (constraint-parts constraint))
        thereis (some (lambda (term) (viewport-term-p term '(nil nil) children))
                      (relation-mentions relation))))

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

(defun bound-rows (subjects viewport)
  "The lower bounds of the variables of SUBJECTS and of VIEWPORT, in the order of
the variables, under the ids optimize-protocol gives them in a core."
  (flet ((bound-row (attribute subject variable)
           (make-row `(:lower ,variable) :bound `(>= (,attribute ,subject) 0) nil)))
    (append (loop for subject in subjects
                  append (loop for attribute in '(width height)
                               collect (bound-row attribute subject
                                                  (layout-variable attribute subject))))
            (loop for attribute in '(width height)
                  when (viewport-size-in attribute viewport)
                    collect (bound-row attribute :viewport
                                       (viewport-variable attribute viewport))))))

;;; ---- the layout ----

(defclass layout ()
  ((children :initarg :children :reader layout-children
             :documentation "The children's keys, in order.")
   (decision :initarg :decision :reader layout-decision
             :documentation "The constraints and facts, as given, and which apply.")
   (width :initarg :width :reader layout-width :type (or (rational 0) (eql :natural))
          :documentation "The container's width, a rational or :NATURAL.")
   (height :initarg :height :reader layout-height :type (or (rational 0) (eql :natural))
           :documentation "The container's height, a rational or :NATURAL.")
   (content :initarg :content :reader layout-content
            :documentation "The content sizes, ((KEY . plist) ...), as given.")
   (violation :initarg :violation :reader layout-violation
              :documentation "optimize-protocol's :violation, or NIL.")
   (viewport :initarg :viewport :reader layout-viewport
             :documentation "What a scrolling box shows, (WIDTH HEIGHT), when its
constraints read it; else NIL.")
   (rows :initarg :rows :reader layout-rows
         :documentation "The rows of the problem, in the problem's order.")
   (problem :initarg :problem :reader layout-solver-problem
            :documentation "The optimize-protocol problem of LAYOUT-PROBLEM."))
  (:documentation "A layout as data: children, constraints, size, content sizes.
Immutable: LAYOUT-WITH answers another layout."))

(defun layout-constraints (layout)
  "The constraints of LAYOUT as given, elements of rules included."
  (decision-constraints (layout-decision layout)))

(defun layout-facts (layout)
  "The facts LAYOUT was given for its rules, a float as its rational. A fresh list."
  (fresh (decision-facts (layout-decision layout))))

(defun layout-ruled-constraints (layout)
  "The constraints the rules of LAYOUT give, ((:constraint ID RELATION [:strength
S]) ...), in their order in the layout. A fresh list."
  (fresh (loop for ruling in (decision-rulings (layout-decision layout))
               append (ruling-constraints ruling))))

(defmethod print-object ((layout layout) stream)
  (print-unreadable-object (layout stream :type t :identity t)
    (format stream "~A x ~A, children ~D, constraints ~D"
            (layout-width layout) (layout-height layout)
            (length (layout-children layout)) (length (layout-constraints layout)))))

(defun layout-subjects (layout)
  "The subjects of LAYOUT: :SELF, then the children in order."
  (cons :self (layout-children layout)))

(defun layout-variables (layout)
  "The :variables of LAYOUT's problem."
  (variable-forms (layout-subjects layout) (layout-viewport layout)))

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

(defun variable-forms (subjects viewport)
  "The :variables of the problem: per subject LEFT TOP (WIDTH :lower 0)
(HEIGHT :lower 0), then the sizes VIEWPORT has of its own."
  (append (loop for subject in subjects
                append (list (layout-variable 'left subject)
                             (layout-variable 'top subject)
                             (list (layout-variable 'width subject) :lower 0)
                             (list (layout-variable 'height subject) :lower 0)))
          (loop for attribute in '(width height)
                when (viewport-size-in attribute viewport)
                  collect (list (viewport-variable attribute viewport) :lower 0))))

(defun problem-plist (variables rows violation)
  `(:variables ,variables
    :constraints ,(mapcar #'row-constraint rows)
               ,@(when violation `(:violation ,violation))))

(defun build-layout (decision children width height content violation &optional viewport)
  "The layout of checked CHILDREN with the constraints that apply by DECISION.
VIEWPORT is given for what a scrolling box holds."
  (let* ((subjects (cons :self children))
         (rows (append (container-rows width height viewport)
                       (constraint-rows decision subjects viewport)
                       (content-rows (check-content content children) children))))
    (make-instance 'layout
                   :children children :decision decision
                   :width width :height height
                   :content content :violation violation
                   :viewport viewport
                   :rows rows
                   :problem (apply #'optimize-protocol:make-problem
                                   (problem-plist (variable-forms subjects viewport)
                                                  rows violation)))))

(defun make-layout (&key children constraints width height content violation facts)
  "A layout: CHILDREN the keys in order, CONSTRAINTS in the grammar, WIDTH and
HEIGHT the container's size, each a real or :NATURAL (as small as the contents
allow), CONTENT the content sizes ((KEY . plist) ...), VIOLATION
optimize-protocol's, FACTS ground facts for the rules among CONSTRAINTS
(LAYOUT-RULES). Signals LAYOUT-SYNTAX-ERROR for what the grammar refuses; what
is left is optimize-protocol's and logic-protocol's to judge, here."
  (let* ((children (check-children children))
         (width (check-container-size width))
         (height (check-container-size height)))
    (build-layout (decide constraints (parse-elements constraints) children
                          (check-facts facts) (list width height))
                  children width height content violation)))

(defun check-constraints (constraints children &optional viewport)
  "Refuse what a layout of CHILDREN refuses of CONSTRAINTS before a size and facts
are known. -> the rulesets of the elements"
  (let* ((children (check-children children))
         (rulesets (parse-elements constraints)))
    (build-layout (decide constraints rulesets children '() nil) children 0 0 '() nil
                  viewport)
    rulesets))

(defun layout-with (layout &key (children nil children-p) (constraints nil constraints-p)
                             (width nil width-p) (height nil height-p)
                             (content nil content-p) (violation nil violation-p)
                             (facts nil facts-p))
  "A new layout: LAYOUT with the keys given replaced (a key given as NIL
replaces), checked as MAKE-LAYOUT checks. A class of a breakpoint is entered from
the one LAYOUT is in. The classes of a layout LAYOUT-TREE-LAYOUT answered are the
window's, until a size is given: that one is the layout's own. LAYOUT is not
changed."
  (check-type layout layout)
  (let* ((decision (layout-decision layout))
         (children (if children-p (check-children children) (layout-children layout)))
         (width (if width-p (check-container-size width) (layout-width layout)))
         (height (if height-p (check-container-size height) (layout-height layout)))
         ;; the classes of a container of a tree are the window's: they stay
         ;; in a direction in which no size is given
         (sizes (list (if width-p width (size-in :width (decision-sizes decision)))
                      (if height-p height (size-in :height (decision-sizes decision))))))
    (multiple-value-bind (constraints rulesets)
        (if constraints-p
            (values constraints (parse-elements constraints))
            (values (decision-constraints decision) (decision-rulesets decision)))
      (build-layout (decide constraints rulesets children
                            (if facts-p (check-facts facts) (decision-facts decision))
                            sizes
                            :before (decision-classes decision)
                            :pool (decision-rulings decision))
                    children width height
                    (if content-p content (layout-content layout))
                    (if violation-p violation (layout-violation layout))
                    (layout-viewport layout)))))

(defun layout-settled (layout before)
  "LAYOUT with its classes entered from those of the layout BEFORE; LAYOUT itself
when they are the same."
  (let* ((own (layout-decision layout))
         (last (layout-decision before))
         (decision (decide (decision-constraints own) (decision-rulesets own)
                           (layout-children layout) (decision-facts own)
                           (decision-sizes own)
                           :before (append (decision-classes last) (decision-classes own))
                           :pool (append (decision-rulings own) (decision-rulings last)))))
    (if (equal (decision-classes decision) (decision-classes own))
        layout
        (build-layout decision (layout-children layout)
                      (layout-width layout) (layout-height layout)
                      (layout-content layout) (layout-violation layout) (layout-viewport layout)))))

(defun layout-deciding (layout decision)
  "LAYOUT with DECISION, which has the same key as its own: other facts or rules
give the same constraints, so the rows and the problem are the same."
  (make-instance 'layout
                 :children (layout-children layout) :decision decision
                 :width (layout-width layout) :height (layout-height layout)
                 :content (layout-content layout) :violation (layout-violation layout)
                 :viewport (layout-viewport layout)
                 :rows (layout-rows layout) :problem (layout-solver-problem layout)))

(defun layout-problem (layout)
  "The plist OPTIMIZE-PROTOCOL:MAKE-PROBLEM takes for LAYOUT, a pure function
of it: the variables of :self and of each child, then the container rows, the
constraints and the content rows, then :violation when there is one. The
answer is a fresh tree: it shares nothing with LAYOUT or with the constraints
LAYOUT was given, so changing it changes neither."
  (check-type layout layout)
  (copy-tree (problem-plist (layout-variables layout) (layout-rows layout)
                            (layout-violation layout))))

(defun layout-report-rows (layout)
  "Every row a core of LAYOUT can name, in the problem's order: the rows of
the problem, then the bounds of the variables."
  (append (layout-rows layout)
          (bound-rows (layout-subjects layout) (layout-viewport layout))))

(defun layout-without (layout names)
  "LAYOUT without the constraints whose id is among NAMES."
  (layout-with layout
               :constraints (constraints-without (layout-decision layout) names)))

(defun layout-why (layout what)
  "Why the constraint WHAT, an id, or the set WHAT, (:apply SET ARGUMENT ...),
applies in LAYOUT or does not: a fresh plist (:id WHAT :status STATUS ...).

:STATED: it is written in the layout itself. :APPLIES: :set (SET ARGUMENT ...)
:rules FORMS :facts FACTS :absent FACTS, the rules of the proof, the facts it rests
on and those whose absence it needed. :ABSENT: :set and :reasons ((FORM LITERAL)
...), for each rule of the set the literal that does not hold. :EXCEPTED: :set.
What LAYOUT does not know is refused (:name)."
  (check-type layout layout)
  (fresh (why (layout-decision layout) what)))

(defun layout-why-text (layout what)
  "LAYOUT-WHY as text for a person and an agent. No newline at the end."
  (let ((why (layout-why layout what)))
    (with-output-to-string (stream)
      (write-datum what stream)
      (ecase (getf why :status)
        (:stated (write-string " is stated in the layout" stream))
        (:excepted (write-string " is excepted" stream))
        (:applies (write-string " applies" stream)
                  (write-grounds why 2 stream))
        (:absent (write-string " does not apply" stream)
                 (loop for (rule literal) in (getf why :reasons)
                       do (write-datum-lines "rule" (list rule) 2 stream)
                          (write-datum-lines "fails at" (list literal) 2 stream)))))))
