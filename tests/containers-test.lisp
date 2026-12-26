(in-package #:ui-layout/tests)

;;; Slice UY2, contract tests: the vocabulary's containers as constraint sets.
;;; What is checked is the geometry the constraints give. Brief: "UY2 contract",
;;; Containers as constraint sets.

(defparameter +ab+ (list (natural "a" 30 20) (natural "b" 50 40)))

(defun ab (width height &rest options)
  "The rectangles of a stack of \"a\" (30 by 20) and \"b\" (50 by 40)."
  (apply #'solved '("a" "b") (apply #'stack-constraints '("a" "b") options)
         width height +ab+))

;;; ---- stack ----

(deftest stack-vertical
  ;; children are as wide as the padding leaves; what is left over is at the end
  (ok (equal '(("a" 10 10 80 20) ("b" 10 38 80 40))
             (ab 100 200 :gap 8 :padding 10))))

(deftest stack-horizontal
  (ok (equal '(("a" 10 10 30 180) ("b" 48 10 50 180))
             (ab 200 200 :direction :horizontal :gap 8 :padding 10))))

(deftest stack-defaults
  ;; vertical, no gap, no padding, stretched
  (ok (equal '(("a" 0 0 100 20) ("b" 0 20 100 40)) (ab 100 200))))

(deftest-parametrize stack-padding
    ((padding expected) :ids ("number" "two" "four")
     (10 '(("a" 10 10 80 20) ("b" 10 30 80 40)))
     ('(5 10) '(("a" 10 5 80 20) ("b" 10 25 80 40)))
     ;; top right bottom left
     ('(1 2 3 4) '(("a" 4 1 94 20) ("b" 4 21 94 40))))
  (ok (equal expected (ab 100 200 :padding padding))))

(deftest-parametrize stack-align
    ((align a b) :ids ("start" "center" "end" "stretch")
     (:start '(10 30) '(10 50))
     (:center '(35 30) '(25 50))
     (:end '(60 30) '(40 50))
     (:stretch '(10 80) '(10 80)))
  (let ((rectangles (ab 100 200 :align align :padding 10)))
    (ok (equal (list a b)
               (loop for (nil left nil width) in rectangles collect (list left width))))))

(deftest stack-fill
  ;; the filling child reaches the end: 200 - 10 - 38
  (ok (equal '(("a" 10 10 80 20) ("b" 10 38 80 152))
             (solved '("a" "b") (stack-constraints '("a" "b") :gap 8 :padding 10 :fill "b")
                     100 200 (natural "a" 30 20) '("b" :preferred-height 40))))
  ;; and need not be the last
  (ok (equal '(("a" 0 0 100 160) ("b" 0 160 100 40))
             (solved '("a" "b") (stack-constraints '("a" "b") :fill "a")
                     100 200 '("a" :preferred-height 20) (natural "b" 50 40)))))

(deftest stack-that-is-too-short-shrinks-the-last-first
  (flet ((widths (width a b)
           (mapcar #'fourth (solved '("a" "b")
                                    (stack-constraints '("a" "b") :direction :horizontal)
                                    width 10 (cons "a" a) (cons "b" b)))))
    (ok (equal '(60 40) (widths 100 '(:natural-width 60) '(:natural-width 60))))
    (ok (equal '(60 0) (widths 60 '(:natural-width 60) '(:natural-width 60))))
    ;; a minimum holds, and the one before gives way
    (ok (equal '(50 50) (widths 100 '(:natural-width 60) '(:natural-width 60 :min-width 50))))
    ;; a preferred size gives way before a natural one
    (ok (equal '(40 60) (widths 100 '(:preferred-width 60) '(:natural-width 60))))))

(deftest stack-filling-child-gives-way-and-grows
  (flet ((widths (width)
           (mapcar #'fourth (solved '("side" "main" "end")
                                    (stack-constraints '("side" "main" "end")
                                                       :direction :horizontal :fill "main")
                                    width 10
                                    '("side" :natural-width 50)
                                    '("main" :preferred-width 300)
                                    '("end" :natural-width 60)))))
    (ok (equal '(50 90 60) (widths 200)))
    (ok (equal '(50 390 60) (widths 500)))))

(deftest stack-of-natural-size
  ;; 10 + 50 + 10 wide, 10 + 20 + 8 + 40 + 10 high
  (ok (equal '(70 88)
             (apply #'solved-size '("a" "b")
                    (stack-constraints '("a" "b") :gap 8 :padding 10) +ab+)))
  (ok (equal '(108 60)
             (apply #'solved-size '("a" "b")
                    (stack-constraints '("a" "b") :direction :horizontal :gap 8 :padding 10)
                    +ab+))))

(deftest stack-of-one-and-of-none
  (ok (null (stack-constraints '() :gap 8 :padding 10)))
  (ok (equal '(("a" 10 10 80 20))
             (solved '("a") (stack-constraints '("a") :gap 8 :padding 10) 100 100
                     (natural "a" 30 20)))))

(deftest stack-of-unkeyed-children
  (let ((keys '((ui:text 0) (ui:button 1))))
    (ok (equal '(((ui:text 0) 0 0 100 20) ((ui:button 1) 0 24 100 28))
               (solved keys (stack-constraints keys :gap 4) 100 100
                       (natural '(ui:text 0) 30 20) (natural '(ui:button 1) 40 28))))))

;;; ---- grid ----

(deftest grid-places-row-by-row
  ;; a column is (100 - 5 - 5 - 10) / 2 = 40; a row is as high as its highest
  (ok (equal '(("a" 5 5 40 30) ("b" 55 5 40 30) ("c" 5 39 40 10))
             (solved '("a" "b" "c")
                     (grid-constraints '("a" "b" "c") :columns 2 :gap 10 :row-gap 4 :padding 5)
                     100 200
                     (natural "a" 20 20) (natural "b" 35 30) (natural "c" 10 10)))))

(deftest grid-columns-do-not-depend-on-the-number-of-children
  (ok (equal '(("a" 0 0 30 20))
             (solved '("a") (grid-constraints '("a") :columns 3 :gap 5) 100 200
                     (natural "a" 20 20)))))

(deftest grid-row-gap-defaults-to-the-gap
  (ok (equal '(("a" 0 0 100 20) ("b" 0 27 100 40))
             (apply #'solved '("a" "b") (grid-constraints '("a" "b") :gap 7) 100 200 +ab+))))

(deftest grid-of-natural-size
  ;; two columns of the widest child: 5 + 35 + 10 + 35 + 5
  (ok (equal '(90 54)
             (solved-size '("a" "b" "c")
                          (grid-constraints '("a" "b" "c") :columns 2 :gap 10 :row-gap 4
                                                           :padding 5)
                          (natural "a" 20 20) (natural "b" 35 30) (natural "c" 10 10))))
  (ok (null (grid-constraints '() :columns 2))))

;;; ---- split ----

(deftest-parametrize split-position
    ((direction width height expected) :ids ("horizontal" "vertical")
     ;; 30 percent of 208 - 8
     (:horizontal 208 50 '(("a" 0 0 60 50) ("b" 68 0 140 50)))
     (:vertical 50 208 '(("a" 0 0 50 60) ("b" 0 68 50 140))))
  ;; natural sizes do not move the divider
  (ok (equal expected
             (solved '("a" "b")
                     (split-constraints "a" "b" :direction direction :position 30 :divider 8)
                     width height (natural "a" 500 500) (natural "b" 10 10)))))

(deftest split-stops-at-a-minimum
  (flet ((widths (a b)
           (mapcar #'fourth (solved '("a" "b")
                                    (split-constraints "a" "b" :position 30) 200 10
                                    (cons "a" a) (cons "b" b)))))
    (ok (equal '(100 100) (widths '(:min-width 100) '(:natural-width 10))))
    (ok (equal '(20 180) (widths '(:natural-width 90) '(:min-width 180))))))

(deftest split-defaults-to-the-middle
  (ok (equal '(50 50) (mapcar #'fourth (solved '("a" "b") (split-constraints "a" "b")
                                               100 10)))))

;;; ---- frame: card, fieldset, dialog ----

(deftest frame-with-header-and-footer
  ;; the body gets 200 - 10 - 20 - 5 - 5 - 30 - 10
  (ok (equal '(("title" 10 10 80 20) ("body" 10 35 80 120) ("foot" 10 160 80 30))
             (solved '("title" "body" "foot")
                     (frame-constraints "body" :header "title" :footer "foot"
                                               :gap 5 :padding 10)
                     100 200
                     (natural "title" 40 20) '("body" :preferred-height 40)
                     (natural "foot" 40 30)))))

(deftest frame-with-a-body-only
  (ok (equal '(("body" 10 10 80 180))
             (solved '("body") (frame-constraints "body" :gap 5 :padding 10) 100 200
                     (natural "body" 40 20))))
  (ok (equal '(60 40) (solved-size '("body") (frame-constraints "body" :gap 5 :padding 10)
                                   (natural "body" 40 20)))))

;;; ---- tabs ----

(deftest tabs-strip-and-pane
  ;; the strip is as high as its highest tab
  (ok (equal '(("one" 0 0 40 24) ("two" 42 0 60 24) ("pane" 0 30 300 170))
             (solved '("one" "two" "pane")
                     (tabs-constraints '("one" "two") "pane" :gap 6 :tab-gap 2)
                     300 200
                     (natural "one" 40 24) (natural "two" 60 20)
                     '("pane" :preferred-height 10)))))

(deftest tabs-padding-and-no-tabs
  (ok (equal '(("one" 5 5 40 24) ("pane" 5 35 290 160))
             (solved '("one" "pane") (tabs-constraints '("one") "pane" :gap 6 :padding 5)
                     300 200 (natural "one" 40 24) '("pane" :preferred-height 10))))
  (ok (equal '(("pane" 5 5 290 190))
             (solved '("pane") (tabs-constraints '() "pane" :gap 6 :padding 5) 300 200))))

;;; ---- form ----

(defparameter +form-content+
  (list (natural "l1" 40 16) (natural "f1" 100 28)
        (natural "l2" 60 16) (natural "f2" 100 28) (natural "ok" 50 30)))

(deftest form-aligns-labels-and-fields
  ;; the label column is the widest label; a row of one key spans both
  (ok (equal '(("l1" 10 10 60 28) ("f1" 78 10 212 28)
               ("l2" 10 44 60 28) ("f2" 78 44 212 28)
               ("ok" 10 78 280 30))
             (apply #'solved '("l1" "f1" "l2" "f2" "ok")
                    (form-constraints '(("l1" "f1") ("l2" "f2") ("ok"))
                                      :column-gap 8 :row-gap 6 :padding 10)
                    300 300 +form-content+))))

(deftest form-row-without-a-label-keeps-the-column
  (ok (equal '(("l1" 0 0 40 28) ("f1" 48 0 252 28) ("f2" 48 28 252 28))
             (solved '("l1" "f1" "f2")
                     (form-constraints '(("l1" "f1") (nil "f2")) :column-gap 8)
                     300 300
                     (natural "l1" 40 16) (natural "f1" 100 28) (natural "f2" 100 28)))))

(deftest form-of-natural-size
  ;; 10 + 60 + 8 + 100 + 10 wide, 10 + 28 + 6 + 28 + 6 + 30 + 10 high
  (ok (equal '(188 118)
             (apply #'solved-size '("l1" "f1" "l2" "f2" "ok")
                    (form-constraints '(("l1" "f1") ("l2" "f2") ("ok"))
                                      :column-gap 8 :row-gap 6 :padding 10)
                    +form-content+)))
  (ok (null (form-constraints '()))))

;;; ---- as data ----

(defun constraint-names (constraints)
  (loop for constraint in constraints
        when (eq :constraint (first constraint)) collect (second constraint)))

(deftest container-constraints-are-data
  ;; two sets in one layout: their names are PREFIX-i, as NAMED's
  (let ((left (stack-constraints '("a" "b") :name 'left-side))
        (right (stack-constraints '("c" "d") :name 'right-side)))
    (ok (make-layout :children '("a" "b" "c" "d") :width 1 :height 1
                     :constraints (append left right)))
    (ok (every (lambda (name)
                 (and (eq (symbol-package 'left-side) (symbol-package name))
                      (eql 0 (search "LEFT-SIDE-" (symbol-name name)))))
               (constraint-names left)))
    (ok (equal left (stack-constraints '("a" "b") :name 'left-side))))
  (ok (eq :name (refusal-reason
                 (lambda ()
                   (make-layout :children '("a" "b" "c" "d") :width 1 :height 1
                                :constraints (append (stack-constraints '("a" "b"))
                                                     (stack-constraints '("c" "d")))))))))

(deftest-parametrize container-refusals
    ((reason function arguments)
     :ids ("gap-negative" "gap-token" "padding-token" "padding-three" "direction" "align"
           "fill-unknown" "name-keyword" "columns-zero" "row-gap" "position-over" "position-nil"
           "divider" "split-direction" "frame-padding" "tab-gap" "row-atom" "row-empty"
           "row-three" "row-no-field" "column-gap")
     (:gap 'stack-constraints '(("a") :gap -1))
     (:gap 'stack-constraints '(("a") :gap :m))
     (:padding 'stack-constraints '(("a") :padding :m))
     (:padding 'stack-constraints '(("a") :padding (1 2 3)))
     (:direction 'stack-constraints '(("a") :direction :diagonal))
     (:align 'stack-constraints '(("a") :align :middle))
     (:subject 'stack-constraints '(("a") :fill "zz"))
     (:name 'stack-constraints '(("a") :name :stack))
     (:columns 'grid-constraints '(("a") :columns 0))
     (:gap 'grid-constraints '(("a") :row-gap -1))
     (:position 'split-constraints '("a" "b" :position 101))
     (:position 'split-constraints '("a" "b" :position nil))
     (:gap 'split-constraints '("a" "b" :divider -1))
     (:direction 'split-constraints '("a" "b" :direction nil))
     (:padding 'frame-constraints '("a" :padding -1))
     (:gap 'tabs-constraints '(("a") "b" :tab-gap -1))
     (:row 'form-constraints '(("a")))
     (:row 'form-constraints '((())))
     (:row 'form-constraints '((("a" "b" "c"))))
     (:row 'form-constraints '((("a" nil))))
     (:gap 'form-constraints '((("a")) :column-gap -1)))
  (ok (eq reason (refusal-reason (lambda () (apply function arguments))))))
