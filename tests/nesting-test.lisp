(in-package #:ui-layout/tests)

;;; Slice UY2, contract tests: natural sizes and minima go up, and a height
;;; depends on a width. Characters are 10 wide, lines 20 high (tree-support).
;;; Brief: "UY2 contract", What a box reports, Height that depends on width.

;;; ---- natural sizes and minima ----

(deftest a-container-reports-its-natural-size
  ;; the card: 60 + 2 * 10 wide, 10 + 16 + 4 + 28 + 10 = 68 high
  (let ((rectangles (tree-rects
                     (stacked "w" (list (stacked "card" (list (leaf "a" 40 16) (leaf "b" 60 28))
                                                 :gap 4 :padding 10)
                                        (leaf "next" 10 10))
                              :align :start)
                     400 300)))
    (ok (equal '(0 0 80 68) (rect rectangles "w" "card")))
    (ok (equal '(0 68 10 10) (rect rectangles "w" "next")))))

(deftest a-window-of-natural-size
  (ok (equal '(0 0 100 88)
             (rect (tree-rects (stacked "w" (list (stacked "card" (list (leaf "a" 40 16)
                                                                        (leaf "b" 60 28))
                                                           :gap 4 :padding 10))
                                        :padding 10)
                               :natural :natural)
                   "w")))
  ;; a given width and the height that comes of it: 100 wide holds 10 characters
  (ok (equal '(0 0 100 60)
             (rect (tree-rects (stacked "w" (list (box "t" :measured (characters 25))))
                               100 :natural)
                   "w"))))

(deftest stated-sizes-take-the-place-of-computed-ones
  (flet ((card-size (&rest content)
           (nthcdr 2 (rect (tree-rects
                            (stacked "w" (list (box "card" :content content
                                                           :children (list (leaf "a" 60 28))
                                                           :constraints
                                                           (stack-constraints '("a"))))
                                     :align :start)
                            400 300)
                           "w" "card"))))
    (ok (equal '(60 28) (card-size)))
    (ok (equal '(200 28) (card-size :min-width 200)))
    (ok (equal '(90 100) (card-size :natural-width 90 :natural-height 100)))
    (ok (equal '(50 28) (card-size :max-width 50))))
  ;; at the root as well
  (ok (equal '(0 0 200 28)
             (rect (tree-rects (box "w" :content '(:min-width 200)
                                        :children (list (leaf "a" 60 28))
                                        :constraints (stack-constraints '("a")))
                               :natural :natural)
                   "w"))))

(deftest a-container-reports-its-minimum
  ;; the card cannot be narrower than its button and padding, 80; so the leaf
  ;; gives way, although the last child is the first to give way
  (let ((rectangles (tree-rects
                     (stacked "w" (list (leaf "side" 60 10)
                                        (stacked "card" (list (rigid "ok" 60 28)) :padding 10))
                              :direction :horizontal)
                     100 100)))
    (ok (equal '(0 0 20 100) (rect rectangles "w" "side")))
    (ok (equal '(20 0 80 100) (rect rectangles "w" "card")))
    (ok (equal '(30 10 60 28) (rect rectangles "w" "card" "ok")))))

(deftest a-container-reports-its-minimum-height
  (let ((rectangles (tree-rects
                     (stacked "w" (list (leaf "top" 60 60)
                                        (stacked "card" (list (rigid "ok" 60 28)) :padding 10)))
                     100 100)))
    (ok (equal '(0 0 100 52) (rect rectangles "w" "top")))
    (ok (equal '(0 52 100 48) (rect rectangles "w" "card")))))

(deftest a-minimum-is-what-is-required
  ;; the split wishes its first pane at a tenth; that is no part of its
  ;; minimum, 20 + 20
  (let ((rectangles (tree-rects
                     (stacked "w"
                              (list (leaf "side" 100 10)
                                    (box "split"
                                         :children (list (box "a" :content '(:min-width 20))
                                                         (box "b" :content '(:min-width 20)))
                                         :constraints (split-constraints "a" "b" :position 10)))
                              :direction :horizontal)
                     100 100)))
    (ok (equal '(0 0 60 100) (rect rectangles "w" "side")))
    (ok (equal '(60 0 20 100) (rect rectangles "w" "split" "a")))
    (ok (equal '(80 0 20 100) (rect rectangles "w" "split" "b")))))

(deftest a-flexible-box-gives-way-first-and-fills
  (flet ((widths (width)
           (let ((rectangles
                   (tree-rects (stacked "w" (list (stacked "side" (list (leaf "s" 100 10)))
                                                  (box "main" :flexible :width
                                                              :children (list (leaf "m" 300 10))
                                                              :constraints
                                                              (stack-constraints '("m"))))
                                        :direction :horizontal :fill "main")
                               width 100)))
             (list (third (rect rectangles "w" "side"))
                   (third (rect rectangles "w" "main"))))))
    (ok (equal '(100 400) (widths 500)))
    (ok (equal '(100 100) (widths 200)))))

;;; ---- height that depends on width ----

(defun card-with-text (count)
  (stacked "w" (list (stacked "card" (list (box "text" :measured (characters count)))
                              :padding 5)
                     (leaf "ok" 60 28))
           :padding 10))

(deftest-parametrize a-text-wraps-where-its-width-says
    ((width text card ok-top) :ids ("three-lines" "one-line")
     ;; 120 - 20 - 10 = 90: nine characters a line, 20 of them on three lines
     (120 '(15 15 90 60) '(10 10 100 70) 80)
     (240 '(15 15 210 20) '(10 10 220 30) 40))
  (let ((rectangles (tree-rects (card-with-text 20) width 300)))
    (ok (equal text (rect rectangles "w" "card" "text")))
    (ok (equal card (rect rectangles "w" "card")))
    (ok (equal ok-top (second (rect rectangles "w" "ok"))))))

(deftest a-text-beside-a-button
  ;; the text wraps before the button is squeezed: 160 - 60 = 100, two lines
  (let ((rectangles (tree-rects
                     (stacked "w" (list (stacked "row" (list (box "text" :measured (characters 20))
                                                             (leaf "ok" 60 28))
                                                 :direction :horizontal)))
                     160 300)))
    (ok (equal '(0 0 100 40) (rect rectangles "w" "row" "text")))
    (ok (equal '(100 0 60 40) (rect rectangles "w" "row" "ok")))))

(deftest a-text-in-a-grid
  ;; two columns of 100: 20 characters take two lines, and the row is as high
  (let ((rectangles (tree-rects
                     (stacked "w"
                              (list (box "grid" :children (list (box "a" :measured (characters 20))
                                                                (box "b" :measured (characters 5)))
                                                :constraints
                                                (grid-constraints '("a" "b") :columns 2))))
                     200 300)))
    (ok (equal '(0 0 200 40) (rect rectangles "w" "grid")))
    (ok (equal '(100 0 100 40) (rect rectangles "w" "grid" "b")))))

(deftest a-written-constraint-that-couples-the-axes
  ;; the image is as wide as twice the height it states
  (ok (equal '(0 0 180 90)
             (rect (tree-rects (box "w" :children (list (box "img" :content '(:natural-height 90)))
                                        :constraints '((= (left "img") 0) (= (top "img") 0)
                                                       (= (width "img") (* 2 (height "img")))))
                               400 300)
                   "w" "img"))))

(deftest-parametrize a-measurer-that-answers-no-size
    ((reason width height) :ids ("sizes" "nothing" "negative" "no-height")
     (:none 1 1) (:measure nil nil) (:measure -1 20) (:measure 10 nil))
  (ok (eq reason
          (refusal-reason
           (lambda ()
             (update-layout-tree
              (make-layout-tree (stacked "w" (list (box "t" :measured "x")))
                                :width 10 :height 10
                                :measure (lambda (text at)
                                           (declare (ignore text at))
                                           (values width height)))))))))
