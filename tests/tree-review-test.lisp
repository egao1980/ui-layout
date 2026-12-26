(in-package :ui-layout/tests)

;;; Slice UY2, regression tests of the review: a container that cannot be laid
;;; out at its size rounded up to the grid reports its exact size.

;;; ---- boxes that may not grow ----

(defun icon (key size)
  "A box that is SIZE by SIZE and nothing else."
  (box key :content (list :natural-width size :min-width size :max-width size
                          :natural-height size :min-height size :max-height size)))

(defun framed-icon (key padding)
  "A container that is an icon of 20 with PADDING around it and nothing else."
  (stacked key (list (icon "i" 20)) :padding padding))

(defun on-grid-p (rectangles grid)
  (loop for (nil . rectangle) in rectangles
        always (every (lambda (number) (integerp (/ number grid))) rectangle)))

;;; ---- the exact size where the rounded one cannot be laid out ----

(deftest a-window-around-an-icon-opens-at-125-percent
  ;; the edges 0, 5, 25 and 30 are 0, 6.25, 31.25 and 37.5 pixels
  (ok (equal '((("w") 0 0 152/5 152/5) (("w" "i") 24/5 24/5 20 20))
             (tree-rects (framed-icon "w" 5) :natural :natural :grid 4/5)))
  (ok (equal '((("w") 0 0 30 30) (("w" "i") 5 5 20 20))
             (tree-rects (framed-icon "w" 5) :natural :natural))))

(deftest a-window-around-an-icon-opens-at-150-percent
  ;; the edges 0, 2.5, 22.5 and 25 are 0, 3.75, 33.75 and 37.5 pixels
  (ok (equal '((("w") 0 0 76/3 76/3) (("w" "i") 8/3 8/3 20 20))
             (tree-rects (framed-icon "w" 5/2) :natural :natural :grid 2/3))))

(deftest a-window-with-only-a-maximum-in-it
  (ok (equal '(("w") 0 0 152/5 152/5)
             (first (tree-rects
                     (stacked "w" (list (box "i" :content '(:min-width 20 :max-width 20
                                                            :natural-height 20)))
                              :padding 5)
                     :natural :natural :grid 4/5)))))

(deftest a-container-around-an-icon-in-a-window-with-room
  (let ((rectangles (tree-rects (stacked "w" (list (framed-icon "c" 5)) :align :start)
                                300 200 :grid 4/5)))
    (ok (equal '(0 0 152/5 152/5) (rect rectangles "w" "c")))
    (ok (equal '(24/5 24/5 20 20) (rect rectangles "w" "c" "i")))))

(deftest a-container-stretched-by-a-window-that-hugs-it
  ;; the window is 36, 45 pixels; at 33 it is 41.25 pixels, and the container
  ;; inside may not take up the rest
  (loop for padding in '(3 3/2)
        for rectangles = (tree-rects (stacked "w" (list (framed-icon "c" 5)) :padding padding)
                                     :natural :natural :grid 4/5)
        do (ok (= 3 (length rectangles)) (format nil "padding ~A" padding))
           (ok (on-grid-p rectangles 4/5) "on the grid")))

(deftest a-grid-of-icons-with-a-gap-of-6
  (let* ((icons (loop for key in '("a" "b" "c" "d") collect (icon key 20)))
         (rectangles (tree-rects (box "w" :children icons
                                          :constraints (grid-constraints (box-keys icons)
                                                                         :columns 2 :gap 6))
                                 :natural :natural :grid 4/5)))
    ;; 46 is 57.5 pixels
    (ok (equal '(0 0 232/5 232/5) (rect rectangles "w")))
    (ok (on-grid-p rectangles 4/5))))

(deftest a-required-fraction-at-100-percent
  (let ((box (box "w" :children (list (box "a"))
                      :constraints '((= (left "a") 0) (= (top "a") 0)
                                     (= (width "a") 100/3) (= (height "a") 10)
                                     (= (right "a") (right :self))
                                     (= (bottom "a") (bottom :self))))))
    (ok (equal '((("w") 0 0 33 10) (("w" "a") 0 0 33 10))
               (tree-rects box :natural :natural)))))

(deftest the-content-of-a-scroll-around-an-icon
  (let ((tree (make-tree (box "s" :scroll :both :children (list (icon "i" 20))
                                  :constraints (stack-constraints '("i") :padding 5))
                         100 100 :grid 4/5)))
    (update-layout-tree tree)
    (ok (equal '(24/5 24/5 20 20) (layout-tree-rectangle tree '("s" "i"))))
    (ok (equal '(152/5 152/5) (layout-tree-extent tree '("s"))))))

(deftest a-size-that-can-grow-is-still-rounded-up
  ;; 24.2 is 30.25 pixels: rounded up 31, which 24.2 as it is would not give
  (ok (equal '(0 0 124/5 124/5)
             (rect (tree-rects (stacked "w" (list (rigid "i" 20 20)) :padding 21/10)
                               :natural :natural :grid 4/5)
                   "w"))))

(deftest a-container-that-cannot-hold-is-still-named
  (let ((tree (make-tree (stacked "w" (list (framed-icon "c" 5))) 100 100 :grid 4/5)))
    (ok (equal '("w" "c")
               (handler-case (update-layout-tree tree)
                 (layout-tree-infeasible (c) (layout-tree-infeasible-path c)))))
    (ok (eq :infeasible (layout-tree-status tree)))
    (ok (search "i.max-width" (layout-report-text (layout-tree-report tree))))))

(deftest an-exact-size-is-not-asked-for-again
  (let* ((backend (make-instance 'counting-backend))
         (tree (make-tree (framed-icon "w" 5) :natural :natural :grid 4/5 :backend backend)))
    (update-layout-tree tree)
    (ok (zerop (solves-during backend (lambda () (update-layout-tree tree)))))
    (layout-tree-follow tree (framed-icon "w" 5))
    (ok (zerop (solves-during backend (lambda () (update-layout-tree tree)))))
    ;; what the tree answers after a change is what a new tree answers
    (layout-tree-follow tree (framed-icon "w" 5/2))
    (update-layout-tree tree)
    (ok (equal (tree-rects (framed-icon "w" 5/2) :natural :natural :grid 4/5)
               (layout-tree-rectangles tree)))))
