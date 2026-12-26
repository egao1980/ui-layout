(in-package #:ui-layout/tests)

;;; Slice UY2, contract tests: boxes, a tree of them, its rectangles in window
;;; coordinates and the sizes that go up. Characters are 10 wide, lines 20 high
;;; (tree-support). Brief: "UY2 contract", Boxes, The tree.

;;; ---- boxes ----

(deftest box-readers
  (let* ((child (leaf "a" 30 20))
         (constraints (stack-constraints '("a")))
         (box (box "card" :children (list child) :constraints constraints
                          :content '(:min-width 100) :flexible :width :scroll :vertical)))
    (ok (equal "card" (box-key box)))
    (ok (equal (list child) (box-children box)))
    (ok (equal constraints (box-constraints box)))
    (ok (equal '(:min-width 100) (box-content box)))
    (ok (eq :width (box-flexible box)))
    (ok (eq :vertical (box-scroll box)))
    (ok (null (box-measured box)))
    (ok (equal '("text" 1) (box-measured (box "t" :measured '("text" 1)))))))

(deftest box-keys-name-the-unkeyed-by-position
  (ok (equal '("a" (box 1) (ui:text 2) k)
             (box-keys (list (box "a") (box nil) (box '(ui:text 2)) (box 'k))))))

(deftest-parametrize box-refusals
    ((reason arguments)
     :ids ("key-self" "key-list" "children-atom" "children-not-boxes" "children-twice"
           "constraint-subject" "constraint-form" "content-kind" "content-odd" "flexible"
           "scroll" "measured-with-children" "measured-with-scroll")
     (:key '(:self))
     (:key '(("a")))
     (:children '("b" :children 42))
     (:children '("b" :children ("a")))
     (:children (list "b" :children (list (box "a") (box "a"))))
     (:subject '("b" :constraints ((= (left "zz") 0))))
     (:form '("b" :constraints (42)))
     (:content '("b" :content (:bogus 1)))
     (:content '("b" :content (:min-width)))
     (:flexible '("b" :flexible t))
     (:scroll '("b" :scroll t))
     (:measured (list "b" :measured "x" :children (list (box "a"))))
     (:measured '("b" :measured "x" :scroll :vertical)))
  (ok (eq reason (refusal-reason (lambda () (apply #'box arguments))))))

(deftest-parametrize tree-refusals
    ((reason arguments)
     :ids ("no-measurer" "no-measurer-below" "width-negative" "height-nil" "grid-zero")
     (:measure (list (box "t" :measured "x")))
     (:measure (list (stacked "w" (list (box "t" :measured "x")))))
     (:size (list (box "w") :width -1))
     (:size (list (box "w") :height nil))
     (:size (list (box "w") :grid 0)))
  (ok (eq reason (refusal-reason (lambda () (apply #'make-layout-tree arguments))))))

;;; ---- paths, order, window coordinates ----

(defun two-cards ()
  "A window with a header and two cards side by side."
  (stacked "w"
           (list (leaf "head" 100 20)
                 (stacked "body"
                          (list (stacked "left" (list (leaf "a" 40 16) (leaf "b" 60 28))
                                         :gap 4 :padding 10)
                                (stacked "right" (list (leaf nil 40 16))
                                         :padding '(5 7)))
                          :direction :horizontal :gap 10 :fill "right"))
           :gap 8 :padding 12 :fill "body"))

(deftest a-tree-before-its-first-update
  (let ((tree (make-tree (two-cards) 400 300)))
    (ok (null (layout-tree-rectangles tree)))
    (ok (null (layout-tree-status tree)))
    (ok (null (layout-tree-report tree)))))

(deftest rectangles-are-in-window-coordinates
  ;; the body starts at 12 + 20 + 8 = 40; the left card is 60 + 20 wide
  (ok (equal '((("w") 0 0 400 300)
               (("w" "head") 12 12 376 20)
               (("w" "body") 12 40 376 248)
               (("w" "body" "left") 12 40 80 248)
               (("w" "body" "left" "a") 22 50 60 16)
               (("w" "body" "left" "b") 22 70 60 28)
               (("w" "body" "right") 102 40 286 248)
               (("w" "body" "right" (box 0)) 109 45 272 16))
             (tree-rects (two-cards) 400 300))))

(deftest one-rectangle-by-path
  (let ((tree (make-tree (two-cards) 400 300)))
    (update-layout-tree tree)
    (ok (equal '(22 70 60 28) (layout-tree-rectangle tree '("w" "body" "left" "b"))))
    (ok (null (layout-tree-rectangle tree '("w" "zz"))))
    (ok (eq :optimal (layout-tree-status tree)))))

(deftest a-root-without-a-key
  (ok (equal '((((box 0)) 0 0 10 10)) (tree-rects (box nil) 10 10))))

(deftest a-mounted-tree
  ;; the consumer makes boxes from a run's nodes, with the keys ui-protocol
  ;; computed; the paths are the nodes' key paths
  (with-run (run (view-program
                  (lambda (model)
                    (declare (ignore model))
                    (ui:window (list "Name"
                                     (ui:stack (list (ui:button "Save")
                                                     (ui:button "Stop" :key "stop"))
                                               :direction :horizontal))
                               :title "T" :key "main"))))
    (labels ((prop (entry name) (cdr (assoc name (third entry))))
             (node-box (entry)
               (destructuring-bind (class key props children) entry
                 (declare (ignore props))
                 (let ((boxes (mapcar #'node-box children)))
                   (ecase class
                     (ui:text (box key :measured (prop entry :string)))
                     (ui:button (leaf key 60 28))
                     (ui:window (stacked key boxes :padding 10 :gap 5))
                     (ui:stack (stacked key boxes :direction (prop entry :direction)
                                                  :gap 5)))))))
      (ok (equal '((("main") 0 0 200 100)
                   (("main" (ui:text 0)) 10 10 180 20)
                   (("main" (ui:stack 1)) 10 35 180 28)
                   (("main" (ui:stack 1) (ui:button 0)) 10 35 60 28)
                   (("main" (ui:stack 1) "stop") 75 35 60 28))
                 (tree-rects (node-box (first (headless:ui-snapshot run))) 200 100))))))
