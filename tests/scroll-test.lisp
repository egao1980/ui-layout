(in-package #:ui-layout/tests)

;;; Slice UY2, contract tests: scrolling content and whole pixels. Brief: "UY2
;;; contract", Scrolling, Whole pixels.

;;; ---- scrolling ----

(defun scrolling-list (direction &optional (count 3))
  "A window with a scrolled list of COUNT rows, 120 by 50 each, and a status line."
  (let ((rows (loop for i below count collect (leaf i 120 50))))
    (stacked "w"
             (list (box "scroll" :scroll direction :children rows
                                 :constraints (stack-constraints (box-keys rows)))
                   (leaf "status" 100 20))
             :fill "scroll")))

(deftest scrolling-content-has-its-natural-height
  (let ((tree (make-tree (scrolling-list :vertical) 100 100)))
    (update-layout-tree tree)
    ;; the viewport gives way, the status line does not
    (ok (equal '((("w") 0 0 100 100)
                 (("w" "scroll") 0 0 100 80)
                 (("w" "scroll" 0) 0 0 100 50)
                 (("w" "scroll" 1) 0 50 100 50)
                 (("w" "scroll" 2) 0 100 100 50)
                 (("w" "status") 0 80 100 20))
               (layout-tree-rectangles tree)))
    (ok (equal '(100 150) (layout-tree-extent tree '("w" "scroll"))))
    (ok (null (layout-tree-extent tree '("w"))))))

(deftest-parametrize scrolling-directions
    ((direction extent row) :ids ("none" "vertical" "horizontal" "both")
     ;; one row, 120 by 50, in a window of 100 by 40
     (nil nil '(0 0 100 40))
     (:vertical '(100 50) '(0 0 100 50))
     (:horizontal '(120 40) '(0 0 120 40))
     (:both '(120 50) '(0 0 120 50)))
  (let ((tree (make-tree (box "w" :scroll direction :children (list (leaf "row" 120 50))
                                  :constraints (stack-constraints '("row")))
                         100 40)))
    (update-layout-tree tree)
    (ok (equal '(0 0 100 40) (layout-tree-rectangle tree '("w"))))
    (ok (equal extent (layout-tree-extent tree '("w"))))
    (ok (equal row (layout-tree-rectangle tree '("w" "row"))))))

(deftest a-text-in-a-scroll-wraps-only-where-it-is-bounded
  (flet ((text (direction)
           (nthcdr 2 (rect (tree-rects
                            (box "w" :scroll direction
                                     :children (list (box "t" :measured (characters 30)))
                                     :constraints (stack-constraints '("t")))
                            100 40)
                           "w" "t"))))
    (ok (equal '(100 60) (text :vertical)))
    (ok (equal '(300 20) (text :horizontal)))
    (ok (equal '(300 20) (text :both)))))

(deftest a-scroll-reports-its-contents-size
  ;; nothing limits the window: no need to scroll
  (ok (equal '(0 0 120 150)
             (rect (tree-rects (scrolling-list :vertical) :natural :natural) "w" "scroll"))))

(deftest a-scroll-has-no-minimum-in-its-direction
  (let ((rectangles (tree-rects
                     (stacked "w" (list (box "scroll" :scroll :vertical
                                                      :children (list (rigid "row" 50 500))
                                                      :constraints (stack-constraints '("row")))
                                        (rigid "ok" 50 28))
                              :fill "scroll")
                     100 100)))
    (ok (equal '(0 0 100 72) (rect rectangles "w" "scroll")))
    (ok (equal '(0 0 100 500) (rect rectangles "w" "scroll" "row")))))

(deftest a-scroll-offset-moves-the-content
  (let ((tree (make-tree (scrolling-list :vertical) 100 100)))
    (update-layout-tree tree)
    (ok (equal '(0 0) (layout-tree-offset tree '("w" "scroll"))))
    (ok (eq t (layout-tree-scroll tree '("w" "scroll") 0 30)))
    (ok (equal '(0 30) (layout-tree-offset tree '("w" "scroll"))))
    (ok (equal '((("w" "scroll" 0) (0 0 100 50) (0 -30 100 50))
                 (("w" "scroll" 1) (0 50 100 50) (0 20 100 50))
                 (("w" "scroll" 2) (0 100 100 50) (0 70 100 50)))
               (update-layout-tree tree)))))

(deftest a-scroll-offset-stays-while-the-box-scrolls
  (let ((tree (make-tree (scrolling-list :vertical) 100 100)))
    (layout-tree-scroll tree '("w" "scroll") 0 30)
    (layout-tree-follow tree (scrolling-list :vertical 4))
    (update-layout-tree tree)
    (ok (equal '(0 120 100 50) (layout-tree-rectangle tree '("w" "scroll" 3))))
    (layout-tree-follow tree (scrolling-list nil))
    (ok (null (layout-tree-offset tree '("w" "scroll"))))
    (layout-tree-follow tree (scrolling-list :vertical))
    (ok (equal '(0 0) (layout-tree-offset tree '("w" "scroll"))))))

(deftest scroll-refusals
  (let ((tree (make-tree (scrolling-list :vertical) 100 100)))
    (ok (eq :scroll (refusal-reason (lambda () (layout-tree-scroll tree '("w") 0 1)))))
    (ok (eq :scroll (refusal-reason (lambda () (layout-tree-scroll tree '("zz") 0 1)))))
    (ok (eq :offset (refusal-reason
                     (lambda () (layout-tree-scroll tree '("w" "scroll") 0 nil)))))
    (ok (null (layout-tree-offset tree '("w"))))))

;;; ---- whole pixels ----

(defun thirds (key &optional (children (list (box "a") (box "b") (box "c"))))
  "Three equal columns, 10 high."
  (box key :children children
           :constraints (append (grid-constraints '("a" "b" "c") :columns 3)
                                '((= (height "a") 10)))))

(defun columns (width &rest options)
  (mapcar #'rest (rest (apply #'tree-rects (thirds "w") width 20 options))))

(deftest rectangles-are-on-whole-units
  ;; edges at 0, 33 1/3, 66 2/3, 100
  (ok (equal '((0 0 33 10) (33 0 34 10) (67 0 33 10)) (columns 100))))

(deftest rectangles-can-be-exact
  (ok (equal '((0 0 100/3 10) (100/3 0 100/3 10) (200/3 0 100/3 10))
             (columns 100 :grid nil))))

(deftest rectangles-on-another-grid
  ;; a scale factor of 3/2: a physical pixel is 2/3 of a unit. 102 units are 153
  ;; pixels, edges at 0, 51, 102, 153; 104 are 156. 100 units are 150 pixels
  (ok (equal '((0 0 100/3 10) (100/3 0 100/3 10) (200/3 0 100/3 10))
             (columns 100 :grid 2/3)))
  ;; 70 units are 105 pixels, 35 a column, which is 23 1/3 units
  (ok (equal '((0 0 70/3 10) (70/3 0 70/3 10) (140/3 0 70/3 10))
             (columns 70 :grid 2/3)))
  ;; 72 are 108 pixels: 24 units a column on either grid; 62 are 93
  (ok (equal '(62/3 62/3 62/3) (mapcar #'third (columns 62 :grid 2/3))))
  (ok (equal '(21 20 21) (mapcar #'third (columns 62)))))

(deftest neighbours-tile-at-every-size
  ;; two panes at 37 percent, three columns in each: no gap, no overlap, and
  ;; the outermost edges meet the window's, whatever the width
  (let ((tree (make-tree (box "w" :children (list (thirds "left") (thirds "right"))
                                  :constraints (split-constraints "left" "right" :position 37))
                         100 20)))
    (ok (loop for width from 100 to 112
              always (let ((edge 0))
                       (layout-tree-resize tree width 20)
                       (update-layout-tree tree)
                       (loop for (path left nil w) in (layout-tree-rectangles tree)
                             when (= 3 (length path))
                               do (unless (and (integerp left) (integerp w) (= left edge))
                                    (return nil))
                                  (setf edge (+ left w))
                             finally (return (= edge width))))))))

(deftest a-size-does-not-depend-on-the-place
  ;; 1 wide in the middle of 4 and of 6 is at 3/2 and at 5/2: 1 wide in both
  (flet ((middle (width)
           (rect (tree-rects (stacked "w" (list (leaf "a" 1 1)) :align :center) width 4)
                 "w" "a")))
    (ok (equal '(2 0 1 1) (middle 4)))
    (ok (equal '(3 0 1 1) (middle 6)))))

(deftest natural-sizes-are-rounded-up
  ;; a text of 40.3 gets 41, or it would not fit
  (let ((rectangles (tree-rects (stacked "w" (list (leaf "a" 403/10 101/10) (leaf "b" 10 10))
                                         :align :start)
                                100 100)))
    (ok (equal '(0 0 41 11) (rect rectangles "w" "a")))
    (ok (equal '(0 11 10 10) (rect rectangles "w" "b")))))

(deftest a-text-is-measured-at-a-width-it-will-have
  ;; 33 1/3 wide: drawn 33 or 34 wide, measured at 33
  (let ((*measured* '()))
    (tree-rects (stacked "w" (list (box "g" :children (list (box "a" :measured "xx")
                                                            (box "b") (box "c"))
                                            :constraints
                                            (grid-constraints '("a" "b" "c") :columns 3))))
                100 60 :measure #'recording-measure)
    (ok (member '("xx" 33) *measured* :test #'equal))
    (ok (every (lambda (call) (typep (second call) '(or null integer))) *measured*))))
