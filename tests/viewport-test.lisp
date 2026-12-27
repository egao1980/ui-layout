(in-package #:ui-layout/tests)

;;; The size of a scrolling box's viewport as a term, (height :viewport) and
;;; (width :viewport), in the constraints of that box (ui-layout#16). :SELF is the
;;; extent there. What the box reports does not depend on the viewport it gets, and
;;; the viewport does not depend on the extent: one pass, no loop.

(defun filled-pane (count &rest options)
  "A window with a pane that scrolls down over a column of COUNT rows of 50, at
least as high as the pane shows, and a status line of 20."
  (let ((rows (loop for i below count collect (leaf i 60 50))))
    (stacked "w"
             (list (apply #'box "pane" :scroll :vertical
                                       :children (list (stacked "column" rows))
                                       :constraints
                                       (append (stack-constraints '("column"))
                                               '((>= (height "column") (height :viewport))))
                                       options)
                   (leaf "status" 100 20))
             :fill "pane")))

(deftest-parametrize what-a-pane-holds-is-as-high-as-it-shows
    ((count height column extent) :ids ("lower" "equal" "higher")
     (1 100 80 80) (2 120 100 100) (3 100 150 150))
  (let ((tree (make-tree (filled-pane count) 100 height)))
    (update-layout-tree tree)
    (ok (equal (list 0 0 100 (- height 20)) (layout-tree-rectangle tree '("w" "pane"))))
    (ok (equal (list 0 0 100 column) (layout-tree-rectangle tree '("w" "pane" "column"))))
    (ok (equal (list 100 extent) (layout-tree-extent tree '("w" "pane"))))))

(deftest a-pane-reports-what-it-holds-and-not-its-viewport
  ;; a window that opens at its contents' size
  (ok (equal '(0 0 100 70) (rect (tree-rects (filled-pane 1) :natural :natural) "w")))
  (ok (equal '(0 0 100 170) (rect (tree-rects (filled-pane 3) :natural :natural) "w"))))

(deftest a-viewport-follows-the-window-in-one-pass
  (let* ((backend (make-instance 'counting-backend))
         (tree (make-tree (filled-pane 1) 100 100 :backend backend)))
    (update-layout-tree tree)
    (layout-tree-resize tree 100 200)
    (ok (equal '((("w") (0 0 100 100) (0 0 100 200))
                 (("w" "pane") (0 0 100 80) (0 0 100 180))
                 (("w" "pane" "column") (0 0 100 80) (0 0 100 180))
                 (("w" "status") (0 80 100 20) (0 180 100 20)))
               (update-layout-tree tree)))
    (ok (zerop (solves-during backend (lambda () (update-layout-tree tree))))
        "nothing is left to do: the layout does not chase itself")
    (layout-tree-resize tree 100 100)
    (update-layout-tree tree)
    (ok (equal '(0 0 100 80) (layout-tree-rectangle tree '("w" "pane" "column"))))))

(deftest a-pane-without-the-term-asks-the-solver-nothing-new
  (flet ((resizing (constraints)
           (let* ((backend (make-instance 'counting-backend))
                  (tree (make-tree
                         (stacked "w" (list (box "pane" :scroll :vertical
                                                        :children (list (leaf "a" 60 50))
                                                        :constraints constraints))
                                  :fill "pane")
                         100 100 :backend backend)))
             (update-layout-tree tree)
             (layout-tree-resize tree 100 90)
             (solves-during backend (lambda () (update-layout-tree tree))))))
    (let ((stack (stack-constraints '("a"))))
      (ok (< (resizing stack)
             (resizing (append stack '((>= (height "a") (height :viewport))))))
          "only a pane that reads its viewport is solved for another one"))))

(deftest a-part-can-be-as-high-as-the-viewport
  ;; a first page as high as the window shows, more below it
  (let ((rectangles (tree-rects
                     (box "w" :scroll :vertical
                              :children (list (leaf "cover" 60 30) (leaf "more" 60 40))
                              :constraints
                              (append (stack-constraints '("cover" "more"))
                                      '((= (height "cover") (height :viewport)))))
                     100 80)))
    (ok (equal '(0 0 100 80) (rect rectangles "w" "cover")))
    (ok (equal '(0 80 100 40) (rect rectangles "w" "more")))))

(deftest-parametrize a-viewport-has-both-sizes
    ((scroll width) :ids ("across" "both" "down")
     ;; in a direction that does not scroll the viewport is as large as :SELF
     (:horizontal 100) (:both 100) (:vertical 100))
  (let ((rectangles (tree-rects
                     (box "w" :scroll scroll
                              :children (list (leaf "a" 60 30))
                              :constraints '((= (left "a") 0) (= (top "a") 0)
                                             (= (width "a") (width :viewport))
                                             (= (height "a") (/ (height :viewport) 2))))
                     100 80)))
    (ok (equal (list 0 0 width 40) (rect rectangles "w" "a")))))

(deftest a-width-is-moved-with-the-viewport
  ;; answers kept for another width are not used for another viewport
  (let* ((box (box "w" :scroll :both
                       :children (list (leaf "a" 60 30))
                       :constraints '((= (left "a") 0) (= (top "a") 0)
                                      (>= (width "a") (width :viewport))
                                      (>= (width :self) (width "a"))
                                      (>= (height "a") (height :viewport)))))
         (tree (make-tree box 100 80)))
    (loop for (width height) in '((100 80) (50 80) (70 20) (200 20) (100 80))
          do (layout-tree-resize tree width height)
             (update-layout-tree tree)
             (ok (equal (tree-rects box width height) (layout-tree-rectangles tree)))
             (ok (equal (list 0 0 (max 60 width) (max 30 height))
                        (layout-tree-rectangle tree '("w" "a")))))))

(deftest what-fills-a-viewport-does-not-scroll-at-any-scale
  ;; a viewport between two pixels: what is as high as it is no pixel higher
  (loop for grid in '(1 4/5 2/3 1/2)
        do (loop for height from 60 to 75 by 7/3
                 for tree = (make-tree (filled-pane 1) 100 height :grid grid)
                 do (update-layout-tree tree)
                    (when (<= 50 (- height 20) )
                      (ok (equal (last (layout-tree-rectangle tree '("w" "pane")))
                                 (last (layout-tree-extent tree '("w" "pane"))))
                          (format nil "~A at ~A" height grid))))))

(deftest a-viewport-too-small-is-reported
  (let ((tree (make-tree (box "w" :scroll :vertical
                                  :children (list (rigid "a" 60 50))
                                  :constraints
                                  '((:constraint shown (<= (height "a") (height :viewport)))))
                         100 30)))
    (ok (equal (newline-lines "infeasible layout: 3 constraints cannot hold together"
                              "  :viewport-height: (= (height :viewport) 30)"
                              "  shown: (<= (height \"a\") (height :viewport))"
                              "  a.min-height: (>= (height \"a\") 50)")
               (layout-report-text
                (infeasible-report (lambda () (update-layout-tree tree))))))))

(deftest the-layout-of-a-pane-knows-its-viewport
  (let ((tree (make-tree (filled-pane 1) 100 100)))
    (update-layout-tree tree)
    (let ((layout (layout-tree-layout tree '("w" "pane"))))
      (ok (equal '(("column" 0 0 100 80)) (layout-result-rectangles (solve-layout layout))))
      (ok (equal '(("column" 0 0 50 80))
                 (layout-result-rectangles (solve-layout (layout-with layout :width 50)))))
      (let ((session (make-layout-session layout)))
        (update-layout session)
        (layout-resize session 70 80)
        (ok (equal '(("column" (0 0 100 80) (0 0 70 80))) (update-layout session)))))))

(deftest a-rule-can-name-the-viewport
  (let ((box (box "w" :scroll :vertical
                      :children (list (leaf "a" 60 30))
                      :constraints
                      (append (stack-constraints '("a"))
                              (list (layout-rules
                                     :breakpoints '((:width (:wide 200)))
                                     :rules '((rule (:apply full) :- (:width :wide)))
                                     :constraints
                                     '((full (= (height "a") (height :viewport))))))))))
    (ok (equal '(0 0 100 30) (rect (tree-rects box 100 80) "w" "a")))
    (ok (equal '(0 0 200 80) (rect (tree-rects box 200 80) "w" "a")))))

(deftest-parametrize viewport-refusals
    ((reason thunk)
     :ids ("layout" "node" "box-that-does-not-scroll" "left" "right")
     (:subject (lambda ()
                 (make-layout :children '("a") :width 1 :height 1
                              :constraints '((= (height "a") (height :viewport))))))
     (:subject (lambda () (pair-node :constraints '((= (height "a") (height :viewport))))))
     (:subject (lambda ()
                 (box "w" :children (list (leaf "a" 1 1))
                          :constraints '((= (height "a") (height :viewport))))))
     (:attribute (lambda ()
                   (box "w" :scroll :vertical :children (list (leaf "a" 1 1))
                            :constraints '((= (left "a") (left :viewport))))))
     (:attribute (lambda ()
                   (box "w" :scroll :vertical :children (list (leaf "a" 1 1))
                            :constraints '((= (right "a") (right :viewport)))))))
  (ok (eq reason (refusal-reason thunk))))

(deftest a-child-with-that-name-stays-the-child
  (let ((rectangles (tree-rects
                     (box "w" :scroll :vertical
                              :children (list (leaf :viewport 60 30) (leaf "viewport" 60 30))
                              :constraints (append (stack-constraints '(:viewport "viewport"))
                                                   '((= (height "viewport") (height :viewport)))))
                     100 80)))
    (ok (equal '(0 0 100 30) (rect rectangles "w" :viewport)))
    (ok (equal '(0 30 100 30) (rect rectangles "w" "viewport")))))
