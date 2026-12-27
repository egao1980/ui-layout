(in-package #:ui-layout)

;;; The constraint grammar (brief: "UY contract", The grammar, Helpers).
;;;
;;; Rules of this file:
;;; - Constraints are data. Nothing here evaluates, solves or keeps state.
;;; - An attribute is recognised by its symbol's name, in any package; what
;;;   this file writes carries ui-layout's own eight symbols.
;;; - A relation is recognised in one place, MAP-TERMS: the expansion to
;;;   variables and the mentions of a report are both calls of it.
;;; - A refusal is LAYOUT-SYNTAX-ERROR with the datum refused and one of the
;;;   contract's reasons. What is not in this grammar is optimize-protocol's to
;;;   judge, and is passed on as written.
;;; - Helpers return fresh lists of bare relations.

(defun refuse (form reason)
  "Signal LAYOUT-SYNTAX-ERROR for FORM with REASON."
  (error 'layout-syntax-error :form form :reason reason))

(defun proper-list-p (object)
  "True when OBJECT is a list that ends in NIL. Layout data is not circular."
  (and (listp object) (null (cdr (last object)))))

(defun fresh (datum)
  "DATUM copied, its conses and its strings: changing one changes not the other."
  (typecase datum
    (cons (cons (fresh (car datum)) (fresh (cdr datum))))
    (string (copy-seq datum))
    (t datum)))

;;; ---- attributes ----

(defparameter +variable-attributes+ '(left top width height)
  "The attributes that are variables of the problem, in the problem's order.")

(defparameter +shorthands+
  '((right . (+ left width))
    (bottom . (+ top height))
    (center-x . (+ left (/ width 2)))
    (center-y . (+ top (/ height 2))))
  "Each shorthand attribute with its expansion over the variable attributes.")

(defparameter +attributes+ (append +variable-attributes+ (mapcar #'car +shorthands+))
  "The eight attributes of the grammar, as ui-layout's symbols.")

(defun attribute-named (object)
  "ui-layout's attribute symbol with the name of the symbol OBJECT, or NIL."
  (and (symbolp object)
       (find (symbol-name object) +attributes+ :key #'symbol-name :test #'string=)))

(defun variable-attribute (object)
  "ui-layout's symbol when OBJECT names one of the four variables, or NIL."
  (find (attribute-named object) +variable-attributes+))

;;; ---- subjects ----

(defun positional-key-p (object)
  "True when OBJECT is (SYMBOL INTEGER), the effective key ui-protocol gives a
child without a key: SYMBOL not NIL and not a keyword, INTEGER not negative."
  (and (proper-list-p object)
       (= 2 (length object))
       (destructuring-bind (class position) object
         (and (symbolp class) class (not (keywordp class))
              (typep position '(integer 0))))))

(defun key-p (object)
  "True when OBJECT can be a child's key: a string, an integer, a symbol that
is not NIL and not :SELF, a positional key or a run key."
  (or (stringp object)
      (integerp object)
      (and (symbolp object) object (not (eq object :self)))
      (and (consp object)
           (or (positional-key-p object) (ui-protocol:run-key-p object)))))

(defun subject-p (object)
  "True when OBJECT is :SELF or can be a child's key."
  (or (eq object :self) (key-p object)))

(defun subject-text (subject)
  "The text of SUBJECT in the names of variables and rows. A run key's is @NAME,
as UI-PATH-STRING marks it."
  (etypecase subject
    ((eql :self) "self")
    (string subject)
    (symbol (symbol-name subject))
    (rational (with-standard-io-syntax (princ-to-string subject)))
    (cons (if (ui-protocol:run-key-p subject)
              (format nil "@~A" (subject-text (ui-protocol:run-key-name subject)))
              (with-standard-io-syntax
                  (format nil "~A#~D" (symbol-name (first subject)) (second subject)))))))

;;; ---- terms and relations ----

(defun map-terms (function form)
  "FORM rebuilt, each term (ATTRIBUTE ...) replaced by what FUNCTION answers
for it, left to right. Everything else is kept as written."
  (cond ((atom form) form)
        ((attribute-named (first form)) (funcall function form))
        ((proper-list-p form)
         (cons (first form)
               (mapcar (lambda (part) (map-terms function part)) (rest form))))
        (t form)))

(defun check-term-form (term)
  "TERM when it has exactly one argument; else refused."
  (unless (and (proper-list-p term) (= 2 (length term)))
    (refuse term :attribute))
  term)

(defun check-term (term subjects)
  "TERM when it has exactly one argument, a member of SUBJECTS; else refused."
  (check-term-form term)
  (unless (member (second term) subjects :test #'equal)
    (refuse term :subject))
  term)

(defun term-mention (term)
  "TERM as a report names it: with ui-layout's attribute symbol."
  (cons (attribute-named (first term)) (rest term)))

(defun relation-mentions (relation)
  "The terms of RELATION in order of first appearance, each once."
  (let ((mentions '()))
    (map-terms (lambda (term)
                 (pushnew (term-mention term) mentions :test #'equal)
                 term)
               relation)
    (nreverse mentions)))

;;; ---- names ----

(defun name-p (object)
  "True when OBJECT can name a constraint: a symbol, not NIL, not a keyword."
  (and (symbolp object) object (not (keywordp object))))

(defun named-constraint-p (constraint)
  "True when CONSTRAINT is written (:constraint ...)."
  (and (consp constraint) (eq :constraint (first constraint))))

(defun constraint-id (constraint position)
  "The id of CONSTRAINT at POSITION of a layout's list: its name, or POSITION
for a bare relation."
  (if (named-constraint-p constraint) (second constraint) position))

(defun constraint-parts (constraint)
  "-> the name of CONSTRAINT (NIL for a bare relation), its relation and its
options; refused when it is not of the form of a constraint."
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
        (values name relation options))
      (values nil constraint '())))

;;; ---- helpers: constraints as data ----

(defun chain (start end keys gap within)
  "KEYS one after another from the START edge to the END edge."
  (when keys
    `(,@(when within `((= (,start ,(first keys)) (,start ,within))))
      ,@(loop for (before . more) on keys
              while more
              collect `(= (,start ,(first more)) (+ (,end ,before) ,gap)))
      ,@(when within `((= (,end ,(car (last keys))) (,end ,within)))))))

(defun row (keys &key (gap 0) within)
  "Relations placing KEYS left to right with GAP between neighbours; with
WITHIN, a subject, the first starts at its left and the last ends at its
right. No keys: NIL."
  (chain 'left 'right keys gap within))

(defun column (keys &key (gap 0) within)
  "Relations placing KEYS top to bottom with GAP between neighbours; with
WITHIN, a subject, the first starts at its top and the last ends at its
bottom. No keys: NIL."
  (chain 'top 'bottom keys gap within))

(defun align (attribute keys)
  "Relations giving every key after the first the first key's ATTRIBUTE, one
of the eight by name (else refused, :attribute)."
  (let ((attribute (or (attribute-named attribute) (refuse attribute :attribute))))
    (loop with first = (first keys)
          for key in (rest keys)
          collect `(= (,attribute ,key) (,attribute ,first)))))

(defun equal-widths (keys)
  "Relations giving every key after the first the first key's width."
  (align 'width keys))

(defun equal-heights (keys)
  "Relations giving every key after the first the first key's height."
  (align 'height keys))

(defun aspect (key ratio)
  "One relation: the width of KEY is RATIO times its height."
  `((= (width ,key) (* ,ratio (height ,key)))))

(defun named (prefix relations &key (strength nil strength-p))
  "Each of RELATIONS as (:constraint PREFIX-i RELATION [:strength STRENGTH]),
i from 0, the name in PREFIX's package. PREFIX that is not a name is refused
(:name), and so is an element that is already (:constraint ...) (:form)."
  (unless (name-p prefix)
    (refuse prefix :name))
  (loop for relation in relations
        for index from 0
        for text = (with-standard-io-syntax
                     (format nil "~A-~D" (symbol-name prefix) index))
        for name = (if (symbol-package prefix)
                       (intern text (symbol-package prefix))
                       (make-symbol text))
        when (named-constraint-p relation)
          do (refuse relation :form)
        collect `(:constraint ,name ,relation
                  ,@(when (and strength-p strength) `(:strength ,strength)))))

;;; ---- the text of a datum ----

(defun write-datum (datum stream)
  "Write DATUM to STREAM as a report's text has it: symbols in lower case
without a package, keywords with their colon, strings in double quotes, lists
in parentheses with single spaces."
  (typecase datum
    (keyword (write-char #\: stream)
     (write-string (string-downcase (symbol-name datum)) stream))
    (symbol (write-string (string-downcase (symbol-name datum)) stream))
    (cons (write-char #\( stream)
     (loop for (item . more) on datum
           do (write-datum item stream)
              (cond ((consp more) (write-char #\Space stream))
                    (more (write-string " . " stream)
                          (write-datum more stream))))
     (write-char #\) stream))
    (t (with-standard-io-syntax (prin1 datum stream))))
  datum)
