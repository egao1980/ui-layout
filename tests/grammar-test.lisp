(in-package #:ui-layout/tests)

;;; Slice UY, contract tests: the constraint grammar, the helpers, the layout
;;; as data and its optimize-protocol problem. Brief: "UY contract" (The
;;; grammar, The layout as data, The problem).

;;; ---- helpers return constraints as data ----

(deftest-parametrize helper-expansion
    ((constraints expected)
     :ids ("row" "row-gap" "row-within" "row-one" "row-none" "column" "column-within"
           "equal-widths" "equal-heights" "align" "align-shorthand" "align-by-name"
           "aspect" "named" "named-strength")
     ((row '("a" "b" "c"))
      '((= (left "b") (+ (right "a") 0))
        (= (left "c") (+ (right "b") 0))))
     ((row '("a" "b") :gap 8)
      '((= (left "b") (+ (right "a") 8))))
     ((row '("a" "b") :gap 8 :within :self)
      '((= (left "a") (left :self))
        (= (left "b") (+ (right "a") 8))
        (= (right "b") (right :self))))
     ((row '("a") :within "box")
      '((= (left "a") (left "box"))
        (= (right "a") (right "box"))))
     ((row '() :within :self)
      '())
     ((column '("a" "b") :gap 4)
      '((= (top "b") (+ (bottom "a") 4))))
     ((column '("a" "b") :within :self)
      '((= (top "a") (top :self))
        (= (top "b") (+ (bottom "a") 0))
        (= (bottom "b") (bottom :self))))
     ((equal-widths '("a" "b" "c"))
      '((= (width "b") (width "a"))
        (= (width "c") (width "a"))))
     ((equal-heights '("a" "b"))
      '((= (height "b") (height "a"))))
     ((align 'left '("a" "b" "c"))
      '((= (left "b") (left "a"))
        (= (left "c") (left "a"))))
     ((align 'center-y '(:self "a"))
      '((= (center-y "a") (center-y :self))))
     ((align :bottom '("a" "b"))
      '((= (bottom "b") (bottom "a"))))
     ((aspect "pic" 16/9)
      '((= (width "pic") (* 16/9 (height "pic")))))
     ((named 'gap (row '("a" "b" "c") :gap 4))
      '((:constraint gap-0 (= (left "b") (+ (right "a") 4)))
        (:constraint gap-1 (= (left "c") (+ (right "b") 4)))))
     ((named 'same (equal-widths '("a" "b")) :strength :medium)
      '((:constraint same-0 (= (width "b") (width "a")) :strength :medium))))
  (ok (equal constraints expected)))

(deftest helper-refusals
  (ok (eq :attribute (refusal-reason (lambda () (align 'middle '("a" "b"))))))
  (ok (eq :name (refusal-reason (lambda () (named :gap (row '("a" "b")))))))
  (ok (eq :form (refusal-reason
                 (lambda () (named 'gap '((:constraint x (= (left "a") 0)))))))
      "NAMED takes bare relations"))

;;; ---- names of variables and rows ----

(deftest-parametrize variable-names
    ((attribute subject name)
     :ids ("left" "top" "self-width" "self-height" "symbol" "integer" "keyword-attribute"
           "other-package")
     ('left "nav" "nav.left")
     ('top "nav" "nav.top")
     ('width :self "self.width")
     ('height :self "self.height")
     ('left 'nav "NAV.left")
     ('width 3 "3.width")
     (:left "nav" "nav.left")
     ('cl-user::height "a b" "a b.height"))
  (let ((variable (layout-variable attribute subject)))
    (ok (symbolp variable))
    (ok (string= name (symbol-name variable)))
    (ok (eq (find-package "UI-LAYOUT/VARIABLES") (symbol-package variable)))
    (ok (eq variable (layout-variable attribute subject)) "the same symbol each time")))

(deftest variables-need-no-package-name
  ;; A saved program may lose what is only looked up by name (#23). That their package is
  ;; kept at all is shown with a stripped world of Miser, not here.
  (let* ((package (find-package '#:ui-layout/variables)) (name (package-name package))
         (before (layout-variable 'left :self)))
    (rename-package package '#:ui-layout/variables-renamed)
    (unwind-protect
         (progn
           (ok (eq before (layout-variable 'left :self)))
           (ok (eq package (symbol-package (layout-variable 'width "never named before")))))
      (rename-package package name))
    (ok (eq package (find-package '#:ui-layout/variables)))))

(deftest variable-refusals
  (ok (eq :attribute (refusal-reason (lambda () (layout-variable 'right "nav"))))
      "a shorthand is no variable")
  (ok (eq :attribute (refusal-reason (lambda () (layout-variable 'colour "nav")))))
  (ok (eq :subject (refusal-reason (lambda () (layout-variable 'left nil)))))
  (ok (eq :subject (refusal-reason (lambda () (layout-variable 'left '("a")))))))

(deftest-parametrize content-id-names
    ((kind subject name)
     (:min-width "nav" "nav.min-width")
     (:max-width "nav" "nav.max-width")
     (:resist-width "nav" "nav.resist-width")
     (:hug-width "nav" "nav.hug-width")
     (:min-height "nav" "nav.min-height")
     (:max-height "nav" "nav.max-height")
     (:resist-height "nav" "nav.resist-height")
     (:hug-height 'nav "NAV.hug-height"))
  (let ((id (layout-content-id kind subject)))
    (ok (string= name (symbol-name id)))
    (ok (eq (find-package "UI-LAYOUT/VARIABLES") (symbol-package id)))))

(deftest content-id-refusals
  (ok (eq :content (refusal-reason (lambda () (layout-content-id :natural-width "nav"))))
      "a natural size gives two rows, resist and hug: it is no row id")
  (ok (eq :subject (refusal-reason (lambda () (layout-content-id :min-width nil))))))

;;; ---- the layout as data ----

(deftest layout-readers
  (let* ((constraints '((= (left "a") 0)
                        (:constraint wide (= (width "a") 120) :strength :weak)))
         (content '(("a" :min-width 50)))
         (layout (make-layout :children '("a" "b") :constraints constraints
                              :width 300.0 :height 5/2 :content content
                              :violation :squared)))
    (ok (typep layout 'layout))
    (ok (equal '("a" "b") (layout-children layout)))
    (ok (equal constraints (layout-constraints layout)) "as given, not expanded")
    (ok (eql 300 (layout-width layout)) "a float is read as a rational")
    (ok (eql 5/2 (layout-height layout)))
    (ok (equal content (layout-content layout)))
    (ok (eq :squared (layout-violation layout)))))

(deftest layout-defaults
  (let ((layout (make-layout :width 10 :height 20)))
    (ok (null (layout-children layout)))
    (ok (null (layout-constraints layout)))
    (ok (null (layout-content layout)))
    (ok (null (layout-violation layout)))))

(deftest layout-with-replaces-what-is-given
  (let* ((layout (make-layout :children '("a") :constraints '((= (left "a") 0))
                              :width 100 :height 50 :content '(("a" :min-width 5))))
         (wider (layout-with layout :width 2.5))
         (bare (layout-with layout :constraints nil :content nil)))
    (ok (eql 5/2 (layout-width wider)))
    (ok (eql 50 (layout-height wider)))
    (ok (equal '((= (left "a") 0)) (layout-constraints wider)))
    (ok (equal '(("a" :min-width 5)) (layout-content wider)))
    (ok (eql 100 (layout-width layout)) "the layout given is not changed")
    (ok (null (layout-constraints bare)) "NIL given replaces")
    (ok (null (layout-content bare)))
    (ok (equal '("a") (layout-children bare)))
    (ok (eq :subject (refusal-reason (lambda () (layout-with layout :children '("b")))))
        "the result is checked as MAKE-LAYOUT checks")))

;;; ---- the problem ----

(defun self-variables ()
  (list (v 'left :self) (v 'top :self)
        (list (v 'width :self) :lower 0) (list (v 'height :self) :lower 0)))

(defun child-variables (key)
  (list (v 'left key) (v 'top key)
        (list (v 'width key) :lower 0) (list (v 'height key) :lower 0)))

(defun container-rows (width height)
  `((:constraint :container-left (= ,(v 'left :self) 0))
    (:constraint :container-top (= ,(v 'top :self) 0))
    (:constraint :container-width (= ,(v 'width :self) ,width))
    (:constraint :container-height (= ,(v 'height :self) ,height))))

(deftest problem-of-an-empty-layout
  (ok (equal (layout-problem (make-layout :width 300 :height 100))
             `(:variables ,(self-variables)
               :constraints ,(container-rows 300 100)))))

(deftest problem-golden
  (let ((layout (make-layout
                 :children '("a" "b") :width 300 :height 100
                 :constraints '((= (left "a") 0)
                                (:constraint gap (= (left "b") (+ (right "a") 8)))
                                (:constraint wide (= (width "a") 120) :strength (:weak 2))
                                (<= (center-x "b") (bottom :self)))
                 :content '(("b" :min-width 50 :natural-height 20))
                 :violation '((:weak :squared)))))
    (ok (equal (layout-problem layout)
               `(:variables (,@(self-variables) ,@(child-variables "a") ,@(child-variables "b"))
                 :constraints
                 (,@(container-rows 300 100)
                  (:constraint 0 (= ,(v 'left "a") 0))
                  (:constraint gap (= ,(v 'left "b") (+ (+ ,(v 'left "a") ,(v 'width "a")) 8)))
                  (:constraint wide (= ,(v 'width "a") 120) :strength (:weak 2))
                  (:constraint 3 (<= (+ ,(v 'left "b") (/ ,(v 'width "b") 2))
                                     (+ ,(v 'top :self) ,(v 'height :self))))
                  (:constraint ,(layout-content-id :min-width "b") (>= ,(v 'width "b") 50))
                  (:constraint ,(layout-content-id :resist-height "b")
                   (>= ,(v 'height "b") 20) :strength :strong)
                  (:constraint ,(layout-content-id :hug-height "b")
                   (<= ,(v 'height "b") 20) :strength :weak))
                 :violation ((:weak :squared)))))
    (ok (= 12 (length (opt:problem-variables (apply #'opt:make-problem (layout-problem layout)))))
        "the plist is what MAKE-PROBLEM takes")
    (ok (equal (opt:problem-requirements (apply #'opt:make-problem (layout-problem layout)))
               '(:linear :strengths :quadratic)))))

(deftest-parametrize shorthand-expansion
    ((term expansion)
     :ids ("left" "top" "width" "height" "right" "bottom" "center-x" "center-y"
           "by-name" "nested")
     ('(left "a") (v 'left "a"))
     ('(top "a") (v 'top "a"))
     ('(width "a") (v 'width "a"))
     ('(height "a") (v 'height "a"))
     ('(right "a") `(+ ,(v 'left "a") ,(v 'width "a")))
     ('(bottom "a") `(+ ,(v 'top "a") ,(v 'height "a")))
     ('(center-x "a") `(+ ,(v 'left "a") (/ ,(v 'width "a") 2)))
     ('(center-y "a") `(+ ,(v 'top "a") (/ ,(v 'height "a") 2)))
     ('(cl-user::right "a") `(+ ,(v 'left "a") ,(v 'width "a")))
     ('(- (* 2 (right "a")) (width :self))
      `(- (* 2 (+ ,(v 'left "a") ,(v 'width "a"))) ,(v 'width :self))))
  (let* ((layout (make-layout :children '("a") :width 10 :height 10
                              :constraints (list (list '= term 1))))
         (row (fifth (getf (layout-problem layout) :constraints))))
    (ok (equal row `(:constraint 0 (= ,expansion 1))))))

(deftest content-rows-in-order
  (let* ((layout (make-layout
                  :children '("a" "b") :width 10 :height 10
                  :content '(("b" :natural-width 7)
                             ("a" :max-height 9 :natural-height 4 :min-height 1
                              :max-width 8 :natural-width 3 :min-width 2))))
         (rows (nthcdr 4 (getf (layout-problem layout) :constraints))))
    (ok (equal rows
               `((:constraint ,(layout-content-id :min-width "a") (>= ,(v 'width "a") 2))
                 (:constraint ,(layout-content-id :max-width "a") (<= ,(v 'width "a") 8))
                 (:constraint ,(layout-content-id :resist-width "a")
                  (>= ,(v 'width "a") 3) :strength :strong)
                 (:constraint ,(layout-content-id :hug-width "a")
                  (<= ,(v 'width "a") 3) :strength :weak)
                 (:constraint ,(layout-content-id :min-height "a") (>= ,(v 'height "a") 1))
                 (:constraint ,(layout-content-id :max-height "a") (<= ,(v 'height "a") 9))
                 (:constraint ,(layout-content-id :resist-height "a")
                  (>= ,(v 'height "a") 4) :strength :strong)
                 (:constraint ,(layout-content-id :hug-height "a")
                  (<= ,(v 'height "a") 4) :strength :weak)
                 (:constraint ,(layout-content-id :resist-width "b")
                  (>= ,(v 'width "b") 7) :strength :strong)
                 (:constraint ,(layout-content-id :hug-width "b")
                  (<= ,(v 'width "b") 7) :strength :weak)))
        "children in child order, each child's rows in the fixed order")))

(deftest problem-without-violation-has-no-key
  (let ((problem (layout-problem (make-layout :children '("a") :width 1 :height 1))))
    (ok (equal '(:variables :constraints)
               (loop for key in problem by #'cddr collect key)))))

;;; ---- what MAKE-LAYOUT refuses ----

(deftest-parametrize layout-refusals
    ((reason arguments)
     :ids ("children-atom" "children-twice" "children-self" "children-nil"
           "children-text" "children-list-key"
           "width-missing" "width-negative" "height-string"
           "constraints-atom" "constraint-atom" "constraint-short" "relation-atom"
           "name-keyword" "name-nil" "name-integer" "name-twice"
           "attribute-two" "attribute-none"
           "subject-unknown" "subject-unknown-helper"
           "content-unknown-key" "content-negative" "content-kind" "content-twice"
           "content-odd" "content-atom")
     (:children '(:children "a"))
     (:children '(:children ("a" "a")))
     (:children '(:children (:self)))
     (:children '(:children (nil)))
     (:children '(:children ("NAV" nav)))
     (:children '(:children (("a"))))
     (:size '(:children ("a") :width nil :height 10))
     (:size '(:children ("a") :width -1 :height 10))
     (:size '(:children ("a") :width 10 :height "x"))
     (:form '(:children ("a") :constraints 42))
     (:form '(:children ("a") :constraints (42)))
     (:form '(:children ("a") :constraints ((:constraint only-a-name))))
     (:form '(:children ("a") :constraints ((:constraint n 5))))
     (:name '(:children ("a") :constraints ((:constraint :kw (= (left "a") 0)))))
     (:name '(:children ("a") :constraints ((:constraint nil (= (left "a") 0)))))
     (:name '(:children ("a") :constraints ((:constraint 3 (= (left "a") 0)))))
     (:name '(:children ("a") :constraints ((:constraint n (= (left "a") 0))
                                            (:constraint n (= (top "a") 0)))))
     (:attribute '(:children ("a") :constraints ((= (left "a" "a") 0))))
     (:attribute '(:children ("a") :constraints ((= (left) 0))))
     (:subject '(:children ("a") :constraints ((= (left "zz") 0))))
     (:subject '(:children ("a") :constraints ((= (left "a") (+ (right "zz") 8)))))
     (:content '(:children ("a") :content (("zz" :min-width 1))))
     (:content '(:children ("a") :content (("a" :min-width -1))))
     (:content '(:children ("a") :content (("a" :bogus 1))))
     (:content '(:children ("a") :content (("a" :min-width 1) ("a" :max-width 2))))
     (:content '(:children ("a") :content (("a" :min-width))))
     (:content '(:children ("a") :content ("a"))))
  (ok (eq reason
          (refusal-reason
           (lambda ()
             (apply #'make-layout
                    (append arguments
                            (unless (member :width arguments)
                              (list :width 100 :height 100)))))))))

(deftest refusal-carries-the-form
  (let ((condition (handler-case (make-layout :children '("a") :width 1 :height 1
                                              :constraints '((= (left "zz") 0)))
                     (layout-syntax-error (c) c))))
    (ok (typep condition 'layout-error))
    (ok (equal '(left "zz") (layout-syntax-error-form condition)) "the offending term")
    (ok (eq :subject (layout-syntax-error-reason condition)))
    (ok (stringp (princ-to-string condition)))))

(deftest-parametrize optimize-protocol-refuses-the-rest
    ((arguments)
     :ids ("product" "unknown-level" "violation" "undeclared")
     ('(:constraints ((= (* (width "a") (width "a")) 1))))
     ('(:constraints ((:constraint n (= (left "a") 0) :strength :huge))))
     ('(:violation :cubed))
     ('(:constraints ((= some-symbol 1)))))
  (ok (signals (setf *sink* (apply #'make-layout :children '("a") :width 100 :height 100
                                   arguments))
               'opt:optimize-syntax-error)
      "what is not ui-layout's to judge is optimize-protocol's own condition"))
