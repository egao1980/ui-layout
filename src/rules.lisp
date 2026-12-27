(in-package #:ui-layout)

;;; Rules that say which constraints apply (brief: "Layout rules contract").
;;;
;;; Rules of this file:
;;; - An element (:rules ...) of a list of constraints is parsed once, to a
;;;   RULESET. Every refusal that needs no size and no facts is made there.
;;; - Which constraints apply is decided in one place, DECIDE: a function of the
;;;   constraints, the children, the facts, the sizes and the classes before.
;;;   Its answer, a DECISION, is immutable. A layout holds one, a tree makes one
;;;   for each container; reports and LAYOUT-WHY read it.
;;; - The logic is logic-protocol's. It sees classes, never sizes, so nothing is
;;;   evaluated again while the facts of an element stay the same: a RULING of
;;;   an earlier decision is taken over.
;;; - Without elements there is no ruling and no logic program, and the key of a
;;;   decision is the list of constraints it was given.

;;; ---- the element ----

(defparameter +element-keys+ '(:breakpoints :facts :rules :constraints :except)
  "The keys of an element, in the order LAYOUT-RULES writes them.")

(defstruct (constraint-set (:conc-name set-)
                           (:constructor make-constraint-set (name parameters constraints))
                           (:copier nil)
                           (:predicate nil))
  "A checked set: its NAME, its PARAMETERS and its CONSTRAINTS, each
(NAME RELATION . OPTIONS), NAME NIL for a bare relation."
  (name nil :read-only t)
  (parameters '() :read-only t)
  (constraints '() :read-only t))

(defstruct (ruleset (:constructor make-ruleset (source breakpoints facts sets rules except))
                    (:copier nil)
                    (:predicate nil))
  "A checked element. SOURCE is the element as written; BREAKPOINTS have every
margin, ((DIRECTION (CLASS START MARGIN) ...) ...); SETS are constraint sets and
RULES logic-protocol's."
  (source nil :read-only t)
  (breakpoints '() :read-only t)
  (facts '() :read-only t)
  (sets '() :read-only t)
  (rules '() :read-only t)
  (except '() :read-only t))

(defun element-p (constraint)
  "True when CONSTRAINT is written (:rules ...)."
  (and (consp constraint) (eq :rules (first constraint))))

(defun check-classes (classes)
  "CLASSES of one direction, ((CLASS START [MARGIN]) ...), with every margin."
  (let ((names '())
        (last nil))
    (flet ((extent-p (object)
             (and (realp object) (not (minusp object)))))
      (loop for entry in classes
            do (unless (and (consp entry) (proper-list-p entry) (<= 2 (length entry) 3))
                 (refuse entry :breakpoints))
            collect (destructuring-bind (class start &optional (margin 1)) entry
                      (unless (and (symbolp class) (logic-protocol:logic-constant-p class)
                                   (not (member class names))
                                   (extent-p start) (extent-p margin)
                                   (or (null last) (< last start)))
                        (refuse entry :breakpoints))
                      (push class names)
                      (setf last start)
                      (list class (rational start) (rational margin)))))))

(defun check-breakpoints (breakpoints)
  (let ((directions '()))
    (loop for entry in breakpoints
          do (unless (and (consp entry) (proper-list-p entry) (rest entry)
                          (member (first entry) '(:width :height))
                          (not (member (first entry) directions)))
               (refuse entry :breakpoints))
             (push (first entry) directions)
          collect (cons (first entry) (check-classes (rest entry))))))

(defun check-facts (facts)
  "FACTS, fresh and with the rational of each float, when it is a list of ground
facts a program may state; else refused."
  (unless (proper-list-p facts)
    (refuse facts :facts))
  (loop for fact in facts
        for exact = (fresh (logic-protocol:exact-form fact))
        when (or (not (logic-protocol:ground-atom-p exact))
                 (member (logic-protocol:atom-relation exact) '(:width :height :part :apply)))
          do (refuse fact :facts)
        collect exact))

(defun check-variables (form parameters)
  "Refuse a logic variable in FORM that is not among PARAMETERS."
  (cond ((consp form)
         (check-variables (car form) parameters)
         (check-variables (cdr form) parameters))
        ((and (logic-protocol:logic-variable-p form) (not (member form parameters)))
         (refuse form :set))))

(defun check-set (set)
  "SET, (NAME CONSTRAINT ...) or ((NAME ?PARAMETER ...) CONSTRAINT ...), as a
CONSTRAINT-SET. Its subjects are not checked: that is for when it applies."
  (unless (and (consp set) (proper-list-p set))
    (refuse set :set))
  (let ((head (if (consp (first set)) (first set) (list (first set)))))
    (unless (and (proper-list-p head)
                 (name-p (first head))
                 (not (logic-protocol:logic-variable-p (first head)))
                 (every #'logic-protocol:logic-variable-p (rest head))
                 (= (length head) (length (remove-duplicates head))))
      (refuse set :set))
    (make-constraint-set
     (first head) (rest head)
     (loop for constraint in (rest set)
           collect (multiple-value-bind (name relation options) (constraint-parts constraint)
                     (when (element-p constraint)
                       (refuse constraint :form))
                     (when (logic-protocol:logic-variable-p name)
                       (refuse name :name))
                     (check-variables constraint (rest head))
                     (map-terms #'check-term-form relation)
                     (list* name relation options))))))

(defun check-sets (sets)
  (let ((names '())
        (ids '()))
    (loop for form in sets
          for set = (check-set form)
          do (when (member (set-name set) names)
               (refuse form :set))
             (push (set-name set) names)
             ;; with parameters, ids of two sets are known when both apply
             (let ((own (if (set-parameters set)
                            (remove nil (mapcar #'first (set-constraints set)))
                            (set-ids set '()))))
               (loop for (id . more) on own
                     do (when (member id more)
                          (refuse id :name)))
               (unless (set-parameters set)
                 (dolist (id own)
                   (when (member id ids)
                     (refuse id :name)))
                 (setf ids (append own ids))))
          collect set)))

(defun find-application-set (application sets)
  "The set among SETS that APPLICATION, (NAME ARGUMENT ...), makes apply, or NIL."
  (let ((set (find (first application) sets :key #'set-name)))
    (and set
         (= (length (rest application)) (length (set-parameters set)))
         set)))

(defun check-rule (form breakpoints sets)
  "The rule of logic-protocol FORM is, checked against the BREAKPOINTS and SETS of
its element."
  (unless (listp form)
    (refuse form :rule))
  (let ((rule (logic-protocol:parse-rule form)))
    (unless (eq :normal (logic-protocol:rule-kind rule))
      (refuse form :rule))
    (let ((head (logic-protocol:rule-head rule)))
      (case (logic-protocol:atom-relation head)
        ((:width :height :part :view-fact) (refuse form :rule))
        (:apply (unless (find-application-set (logic-protocol:atom-args head) sets)
                  (refuse form :set)))))
    (dolist (literal (logic-protocol:rule-body rule) rule)
      (let ((atom (if (and (symbolp (first literal)) (string= '#:not (first literal)))
                      (second literal)
                      literal)))
        (when (member (first atom) '(:width :height))
          (dolist (class (rest atom))
            (unless (or (logic-protocol:logic-variable-p class)
                        (assoc class (rest (assoc (first atom) breakpoints))))
              (refuse form :rule))))))))

(defun check-rules (forms breakpoints sets)
  "The rules FORMS are. logic-protocol says what is unsafe and what depends on its
own negation, when it makes a program of them."
  (let ((rules (loop for form in forms collect (check-rule form breakpoints sets))))
    (when rules
      (logic-protocol:program-rules (logic-protocol:make-program :rules rules)))))

(defun parse-element (element)
  "The ruleset of ELEMENT, (:rules KEY VALUE ...), checked."
  (let* ((options (rest element))
         (keys (and (proper-list-p options)
                    (loop for (key) on options by #'cddr collect key))))
    (unless (and (proper-list-p options)
                 (evenp (length options))
                 (subsetp keys +element-keys+)
                 (= (length keys) (length (remove-duplicates keys)))
                 (loop for (nil value) on options by #'cddr always (proper-list-p value)))
      (refuse element :rules))
    (destructuring-bind (&key breakpoints facts rules constraints except) options
      (let ((breakpoints (check-breakpoints breakpoints))
            (facts (check-facts facts))
            (sets (check-sets constraints)))
        (make-ruleset element breakpoints facts sets
                      (check-rules rules breakpoints sets)
                      except)))))

(defun parse-elements (constraints)
  "The rulesets of the elements in CONSTRAINTS, in order."
  (unless (proper-list-p constraints)
    (refuse constraints :form))
  (loop for constraint in constraints
        when (element-p constraint) collect (parse-element constraint)))

(defun element (&rest options)
  "(:rules KEY VALUE ...) of OPTIONS, in the contract's order, without the keys
whose value is NIL."
  (cons :rules (loop for key in +element-keys+
                     for value = (getf options key)
                     when value append (list key value))))

(defun layout-rules (&rest options &key breakpoints facts rules constraints except)
  "An element for a list of constraints: which sets of CONSTRAINTS apply is what
RULES derive.

BREAKPOINTS ((:width (CLASS START [MARGIN]) ...) ...) give the facts (:width CLASS)
and (:height CLASS); FACTS are ground facts beside them, and (:part KEY) holds for
each child. RULES are logic-protocol's, (rule (:apply SET ARGUMENT ...) :- ...).
CONSTRAINTS are sets, (NAME CONSTRAINT ...) or ((NAME ?PARAMETER ...) CONSTRAINT
...). EXCEPT are ids of their constraints that never apply. The answer is fresh
data, checked: LAYOUT-SYNTAX-ERROR, or logic-protocol's condition."
  (declare (ignore breakpoints facts rules constraints except))
  (let ((element (apply #'element options)))
    (parse-element element)
    (copy-tree element)))

;;; ---- the constraints of a set ----

(defun ruled-id (set position name arguments)
  "The id of the constraint at POSITION of SET, named NAME or NIL, when SET
applies with ARGUMENTS."
  (if (and name (null arguments))
      name
      (let* ((base (or name (set-name set)))
             (package (symbol-package base))
             (text (flet ((text (argument)
                            (if (symbolp argument) (symbol-name argument) argument)))
                     (with-standard-io-syntax
                         (format nil "~A~{.~A~}~@[-~D~]" (symbol-name base)
                                 (mapcar #'text arguments) (if name nil position))))))
        (flet ((in-variables ()
                 (values (intern text '#:ui-layout/variables))))
          (if (or (null package) (eq package (find-package '#:common-lisp)))
              (in-variables)
              ;; a package may refuse new symbols, as SBCL's locked ones do
              (handler-case (values (intern text package))
                (package-error () (in-variables))))))))

(defun set-ids (set arguments)
  (loop for (name) in (set-constraints set)
        for position from 0
        collect (ruled-id set position name arguments)))

(defun applied-constraints (set arguments)
  "The constraints of SET with ARGUMENTS for its parameters, each with its id."
  (let ((bindings (mapcar #'cons (set-parameters set) arguments)))
    (loop for (nil relation . options) in (set-constraints set)
          for id in (set-ids set arguments)
          collect `(:constraint ,id ,(sublis bindings relation)
                                ,@(sublis bindings options)))))

(defun static-ids (ruleset)
  "The ids known before a rule is asked: those of the sets without parameters."
  (loop for set in (ruleset-sets ruleset)
        unless (set-parameters set) append (set-ids set '())))

;;; ---- classes ----

(defun known-class (direction entries classes)
  "The index of the class of the breakpoints ENTRIES of DIRECTION in CLASSES,
((DIRECTION ENTRIES INDEX) ...); -1 below the first; NIL when it is not known."
  (third (find-if (lambda (known)
                    (and (eq direction (first known)) (equal entries (second known))))
                  classes)))

(defun settled-class (entries size before)
  "The index of the class of SIZE among ENTRIES, ((CLASS START MARGIN) ...), or
-1. BEFORE is the class it had, or NIL: one that starts higher is entered only at
its start and its margin."
  (let ((reached (or (position size entries :key #'second :test #'>= :from-end t) -1)))
    (if (or (null before) (<= reached before))
        reached
        (or (position-if (lambda (entry) (<= (+ (second entry) (third entry)) size)) entries
                         :start (1+ before) :end (1+ reached) :from-end t)
            before))))

(defun size-in (direction sizes)
  (ecase direction
    (:width (first sizes))
    (:height (second sizes))))

(defun check-classed-sizes (rulesets sizes)
  "Refuse a :NATURAL size in a direction for which one of RULESETS has breakpoints."
  (dolist (ruleset rulesets)
    (loop for (direction) in (ruleset-breakpoints ruleset)
          do (when (eq :natural (size-in direction sizes))
               (refuse :natural :natural)))))

(defun settled-classes (rulesets sizes before)
  "The classes of SIZES for the breakpoints of RULESETS, each breakpoints once."
  (let ((classes '()))
    (dolist (ruleset rulesets (nreverse classes))
      (loop for (direction . entries) in (ruleset-breakpoints ruleset)
            unless (known-class direction entries classes)
              do (push (list direction entries
                             (settled-class entries (size-in direction sizes)
                                            (known-class direction entries before)))
                       classes)))))

;;; ---- which constraints apply ----

(defstruct (ruling (:constructor make-ruling (ruleset facts program applications))
                   (:copier nil)
                   (:predicate nil))
  "A ruleset evaluated with FACTS, those beside its own. APPLICATIONS are
(((SET ARGUMENT ...) CONSTRAINT ...) ...) in the element's order, the excepted
constraints among them; PROGRAM explains them, NIL when there is no rule."
  (ruleset nil :read-only t)
  (facts '() :read-only t)
  (program nil :read-only t)
  (applications '() :read-only t))

(defstruct (decision (:constructor make-decision
                         (constraints rulesets facts sizes classes rulings key))
                     (:copier nil)
                     (:predicate nil))
  "Which constraints apply, and why. CONSTRAINTS and FACTS are as given, SIZES are
those the CLASSES are of, (WIDTH HEIGHT), or NIL when none is known yet: then
nothing applies and there are no RULINGS. KEY says which constraints stand in the
layout, and is all a solver's answer depends on: CONSTRAINTS itself when there is
no element, else ((POSITION . CONSTRAINT) ...), POSITION NIL for a named one."
  (constraints '() :read-only t)
  (rulesets '() :read-only t)
  (facts '() :read-only t)
  (sizes nil :read-only t)
  (classes '() :read-only t)
  (rulings '() :read-only t)
  (key '() :read-only t))

(defun stated-facts (ruleset children facts classes)
  "What RULESET reads beside its own facts: FACTS, its classes and the parts."
  (append facts
          (loop for (direction . entries) in (ruleset-breakpoints ruleset)
                for index = (known-class direction entries classes)
                unless (minusp index)
                  collect (list direction (first (nth index entries))))
          (loop for key in children
                when (logic-protocol:logic-constant-p key)
                  collect (list :part key))))

(defun ruling (ruleset facts pool)
  "The ruling of RULESET with FACTS: one of POOL when it is about the same, else
logic-protocol is asked."
  (or (find-if (lambda (ruling)
                 (and (equal facts (ruling-facts ruling))
                      (equal (ruleset-source ruleset)
                             (ruleset-source (ruling-ruleset ruling)))))
               pool)
      (let* ((rules (ruleset-rules ruleset))
             (program (and rules
                           (logic-protocol:make-program
                            :rules rules :facts (append (ruleset-facts ruleset) facts))))
             (applied (and program (logic-protocol:program-facts program :relation :apply))))
        (make-ruling ruleset facts program
                     (loop for set in (ruleset-sets ruleset)
                           append (loop for (nil . application) in applied
                                        when (eq (set-name set) (first application))
                                          collect (cons application
                                                        (applied-constraints
                                                         set (rest application)))))))))

(defun ruling-constraints (ruling &key parametrized)
  "The constraints RULING puts in the place of its element; PARAMETRIZED: only
those of sets with parameters."
  (let ((except (ruleset-except (ruling-ruleset ruling))))
    (loop for ((nil . arguments) . constraints) in (ruling-applications ruling)
          when (or arguments (not parametrized))
            append (remove-if (lambda (constraint) (member (second constraint) except))
                              constraints))))

(defun constraints-in-place (constraints rulings)
  "((POSITION . CONSTRAINT) ...): CONSTRAINTS with those of RULINGS, one for each
element, or none, in the places of the elements."
  (loop for constraint in constraints
        for position from 0
        if (element-p constraint)
          append (let ((ruling (pop rulings)))
                   (when ruling
                     (loop for ruled in (ruling-constraints ruling) collect (cons nil ruled))))
        else
          collect (cons (if (named-constraint-p constraint) nil position) constraint)))

(defun decide (constraints rulesets children facts sizes &key before pool)
  "-> the DECISION which of CONSTRAINTS, whose elements are RULESETS, apply for
CHILDREN and FACTS in SIZES, (WIDTH HEIGHT) or NIL. BEFORE are the classes of the
decision before, POOL the rulings that may be taken over."
  (when sizes
    (check-classed-sizes rulesets sizes))
  (let* ((classes (and sizes (settled-classes rulesets sizes before)))
         (rulings (and sizes
                       (loop for ruleset in rulesets
                             collect (ruling ruleset
                                             (stated-facts ruleset children facts classes)
                                             pool)))))
    (make-decision constraints rulesets facts sizes classes rulings
                   (if rulesets (constraints-in-place constraints rulings) constraints))))

(defun decided-constraints (decision)
  "((POSITION . CONSTRAINT) ...), the constraints of DECISION in place."
  (if (decision-rulesets decision)
      (decision-key decision)
      (constraints-in-place (decision-constraints decision) '())))

(defun check-ids (decision)
  "Refuse a name that two constraints have: stated ones, those of sets without
parameters whether they apply or not, and those that apply with parameters."
  (let ((ids '()))
    (flet ((note (id)
             (when (member id ids)
               (refuse id :name))
             (push id ids)))
      (dolist (constraint (decision-constraints decision))
        (when (named-constraint-p constraint)
          (note (second constraint))))
      (dolist (ruleset (decision-rulesets decision))
        (mapc #'note (static-ids ruleset)))
      (dolist (ruling (decision-rulings decision))
        (dolist (constraint (ruling-constraints ruling :parametrized t))
          (note (second constraint)))))))

(defun element-without (element ruling names)
  "ELEMENT, which RULING is of, with those of NAMES that are ids of its
constraints among the excepted ones. The other ids stay as they are."
  (let* ((ruleset (ruling-ruleset ruling))
         (except (ruleset-except ruleset))
         (ids (append (static-ids ruleset) (mapcar #'second (ruling-constraints ruling))))
         (new (remove-duplicates (remove-if-not (lambda (name)
                                                  (and (member name ids)
                                                       (not (member name except))))
                                                names)
                                 :from-end t)))
    (if new
        (apply #'element :except (append except new) (rest element))
        element)))

(defun constraints-without (decision names)
  "The constraints of DECISION without those whose id (a name, or the position of a
bare relation) is among NAMES. One that rules gave is excepted in its element.
Other ids are ignored."
  (check-type names list)
  (loop with rulings = (decision-rulings decision)
        for constraint in (decision-constraints decision)
        for position from 0
        if (element-p constraint)
          collect (element-without constraint (pop rulings) names)
        else unless (member (constraint-id constraint position) names)
               collect constraint))

;;; ---- why ----

(defun proof-absences (proof)
  "The facts whose absence PROOF needed, sorted."
  (let ((seen (make-hash-table :test #'eq))
        (absent '()))
    (labels ((walk (proof)
               (unless (gethash proof seen)
                 (setf (gethash proof seen) t
                       absent (append (logic-protocol:proof-negated proof) absent))
                 (mapc #'walk (logic-protocol:proof-premises proof)))))
      (walk proof))
    (logic-protocol:sort-facts absent)))

(defun grounds (ruling application)
  "(:set APPLICATION :rules FORMS :facts FACTS :absent FACTS), what APPLICATION of
RULING rests on."
  (let ((proof (logic-protocol:explain (ruling-program ruling) (cons :apply application))))
    (list :set application
          :rules (mapcar #'logic-protocol:rule-form (logic-protocol:proof-rules proof))
          :facts (logic-protocol:proof-base-facts proof)
          :absent (proof-absences proof))))

(defun ruled-grounds (decision id)
  "The GROUNDS of the constraint ID when a rule of DECISION gave it, else NIL."
  (dolist (ruling (decision-rulings decision))
    (loop for (application . constraints) in (ruling-applications ruling)
          do (when (and (find id constraints :key #'second)
                        (not (member id (ruleset-except (ruling-ruleset ruling)))))
               (return-from ruled-grounds (grounds ruling application))))))

(defun reasons-against (ruling application)
  "((FORM LITERAL) ...): for each rule of the set of APPLICATION, which does not
apply in RULING, the literal that does not hold."
  (when (ruling-program ruling)
    (loop for reason in (logic-protocol:why-not-reasons
                         (logic-protocol:explain (ruling-program ruling)
                                                 (cons :apply application)))
          collect (list (logic-protocol:rule-form (logic-protocol:reason-rule reason))
                        (logic-protocol:reason-literal reason)))))

(defun why-application (decision application)
  "The status of APPLICATION, (SET ARGUMENT ...), in DECISION and what follows it
in a why; NIL when no element has such a set."
  (or (dolist (ruling (decision-rulings decision))
        (when (assoc application (ruling-applications ruling) :test #'equal)
          (return (list* :status :applies (grounds ruling application)))))
      (let ((rulings (remove-if-not (lambda (ruling)
                                      (find-application-set
                                       application (ruleset-sets (ruling-ruleset ruling))))
                                    (decision-rulings decision))))
        (when rulings
          (list :status :absent :set application
                :reasons (loop for ruling in rulings
                               append (reasons-against ruling application)))))))

(defun why-ruled (decision id)
  "As WHY-APPLICATION, for the constraint ID of a set."
  (let ((grounds (ruled-grounds decision id)))
    (if grounds
        (list* :status :applies grounds)
        (dolist (ruling (decision-rulings decision))
          (let* ((ruleset (ruling-ruleset ruling))
                 (application
                   (or (first (find-if (lambda (constraints) (find id constraints :key #'second))
                                       (ruling-applications ruling) :key #'rest))
                       (let ((set (find-if (lambda (set)
                                             (and (null (set-parameters set))
                                                  (member id (set-ids set '()))))
                                           (ruleset-sets ruleset))))
                         (and set (list (set-name set)))))))
            (when application
              (return (if (member id (ruleset-except ruleset))
                          (list :status :excepted :set application)
                          (list :status :absent :set application
                                :reasons (reasons-against ruling application))))))))))

(defun stated-p (decision id)
  "True when ID is the id of a constraint written in the list of DECISION itself."
  (loop for constraint in (decision-constraints decision)
        for position from 0
        thereis (and (not (element-p constraint))
                     (eql id (constraint-id constraint position)))))

(defun why (decision what)
  "The plist of LAYOUT-WHY for WHAT; not fresh."
  (list* :id what
         (or (and (stated-p decision what) (list :status :stated))
             (if (logic-protocol:ground-atom-p (logic-protocol:exact-form what))
                 (and (eq :apply (first what))
                      (why-application decision (rest (logic-protocol:exact-form what))))
                 (why-ruled decision what))
             (refuse what :name))))

(defun write-datum-lines (label data indent stream)
  "A new line `LABEL: DATUM' for each of DATA, INDENT spaces in."
  (dolist (datum data)
    (format stream "~%~v@T~A: " indent label)
    (write-datum datum stream)))

(defun write-grounds (grounds indent stream)
  "The lines of GROUNDS, a plist with :rules, :facts and :absent."
  (write-datum-lines "rule" (getf grounds :rules) indent stream)
  (write-datum-lines "fact" (getf grounds :facts) indent stream)
  (write-datum-lines "absent" (getf grounds :absent) indent stream))
