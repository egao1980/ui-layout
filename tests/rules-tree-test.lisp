(in-package #:ui-layout/tests)

;;; Layout rules (ui-layout 0.5.0) in a tree of boxes: the rules read the
;;; window, a crossing solves the containers whose constraints changed, and a new
;;; width within a class is answered as without rules.

(defun updated (tree)
  (update-layout-tree tree)
  tree)

(deftest a-tree-arranged-by-rules
  (let ((tree (make-tree (responsive-box) 700 600)))
    (dolist (width '(700 500 1200 999 1000 300))
      (layout-tree-resize tree width 600)
      (update-layout-tree tree)
      (ok (equal (arranged width) (panel-rectangles tree "w"))))))

(deftest a-new-width-in-a-class-costs-what-it-costs-without-rules
  (loop for (from to) in '((300 400) (700 800) (1100 1300))
        do (testing (format nil "~D to ~D" from to)
             (flet ((solves-of (box)
                      (let* ((backend (make-instance 'counting-backend))
                             (tree (updated (make-tree box from 600 :backend backend))))
                        (solves-during backend
                                       (lambda ()
                                         (layout-tree-resize tree to 600)
                                         (update-layout-tree tree))))))
               (ok (= 0 (solves-of (responsive-box))))
               (ok (= 0 (solves-of (box "w" :children (panel-boxes)
                                            :constraints (written-out from)))))))))

(deftest a-new-width-in-a-class-asks-no-rule
  (with-counting-logic (logic)
    (let ((tree (updated (make-tree (responsive-box) 700 600))))
      (ok (= 0 (logic-calls-during logic (lambda ()
                                           (loop for width from 701 to 720
                                                 do (layout-tree-resize tree width 600)
                                                    (update-layout-tree tree))))))
      (ok (plusp (logic-calls-during logic (lambda ()
                                             (layout-tree-resize tree 1000 600)
                                             (update-layout-tree tree))))))))

(defun nested-box (&optional written)
  "In a window of any width: WIDE's constraints depend on the class, FIXED has no
rules, SAME has rules that give the same in both. WRITTEN: the same box with no
rules, WIDE's child as wide as that."
  (let ((classes '((:width (:wide 500 0)))))
    (flet ((part (key &rest constraints)
             (box key :children (list (leaf "a" 10 10))
                      :content '(:natural-width 100 :natural-height 20)
                      :constraints (append '((= (left "a") 0) (= (top "a") 0)) constraints))))
      (box "w" :children (list (part "wide"
                                     (if written
                                         `(= (width "a") ,written)
                                         (layout-rules
                                          :breakpoints classes
                                          :rules '((rule (:apply n) :- (not (:width :wide)))
                                                   (rule (:apply w) :- (:width :wide)))
                                          :constraints '((n (= (width "a") 20))
                                                         (w (= (width "a") 60))))))
                               (part "fixed" '(= (width "a") 30))
                               (part "same"
                                     (if written
                                         '(= (width "a") 40)
                                         (layout-rules
                                          :breakpoints classes
                                          :rules '((rule (:apply s) :- (:width :wide))
                                                   (rule (:apply s) :- (not (:width :wide))))
                                          :constraints '((s (= (width "a") 40)))))))
               :constraints '((= (left "wide") 0) (= (left "fixed") 0) (= (left "same") 0)
                              (= (width "wide") 100) (= (width "fixed") 100) (= (width "same") 100)
                              (= (top "wide") 0) (= (top "fixed") 20) (= (top "same") 40)
                              (= (height "wide") 20) (= (height "fixed") 20)
                              (= (height "same") 20))))))

(deftest a-crossing-solves-the-containers-that-changed
  (let* ((delta '())
         (by-hand (make-instance 'counting-backend))
         (written (updated (make-tree (nested-box 20) 499 100 :backend by-hand)))
         (one-container (solves-during by-hand (lambda ()
                                                 (layout-tree-resize written 500 100)
                                                 (layout-tree-follow written (nested-box 60))
                                                 (update-layout-tree written))))
         (backend (make-instance 'counting-backend))
         (tree (updated (make-tree (nested-box) 499 100 :backend backend))))
    (ok (equal '(20 30 40)
               (loop for key in '("wide" "fixed" "same")
                     collect (third (layout-tree-rectangle tree (list "w" key "a"))))))
    (testing "as many solves as when that one container is changed by hand"
      (ok (plusp one-container))
      (ok (= one-container (solves-during backend (lambda ()
                                                    (layout-tree-resize tree 500 100)
                                                    (setf delta (update-layout-tree tree)))))))
    (testing "the delta: the window and that container's child"
      (ok (equal '((("w") (0 0 499 100) (0 0 500 100))
                   (("w" "wide" "a") (0 0 20 10) (0 0 60 10)))
                 delta)))))

(deftest a-part-brings-its-rules
  (flet ((picture (label)
           (box label :children (list (leaf "a" 10 10))
                      :constraints (list '(= (left "a") 0) '(= (top "a") 0)
                                         (layout-rules
                                          :breakpoints '((:width (:wide 500 0)))
                                          :rules '((rule (:apply big) :- (:width :wide)))
                                          :constraints '((big (= (width "a") 77))))))))
    (let ((tree (make-tree (box "w" :children (list (picture "p"))
                                    :constraints '((= (left "p") 0) (= (top "p") 0)))
                           600 100)))
      (update-layout-tree tree)
      (ok (eql 77 (third (layout-tree-rectangle tree '("w" "p" "a")))))
      (layout-tree-follow tree (box "w" :children (list (picture "q") (picture "p"))
                                        :constraints (row '("q" "p") :within :self)))
      (update-layout-tree tree)
      (ok (eql 77 (third (layout-tree-rectangle tree '("w" "q" "a")))))
      (ok (eql 77 (third (layout-tree-rectangle tree '("w" "p" "a"))))))))

(deftest a-tree-has-facts
  (let* ((element (layout-rules :rules '((rule (:apply hidden ?p) :- (:closed ?p) (:part ?p)))
                                :constraints '(((hidden ?p) (= (height ?p) 0)))))
         (tree (make-tree (box "w" :children (panel-boxes)
                                   :constraints (append (column +panels+)
                                                        (list '(= (top "nav") 0) element)))
                          100 100 :facts '((:closed "nav") (:closed "zz")))))
    (flet ((heights ()
             (update-layout-tree tree)
             (loop for (nil nil nil nil height) in (panel-rectangles tree "w") collect height)))
      (ok (equal '((:closed "nav") (:closed "zz")) (layout-tree-facts tree)))
      (ok (equal '(0 10 10) (heights)))
      (ok (eq t (layout-tree-assume tree '((:closed "side")))))
      (ok (equal '((:closed "side")) (layout-tree-facts tree)))
      (ok (equal '(10 10 0) (heights)))
      (ok (eq :facts (refusal-reason (lambda () (layout-tree-assume tree '((:width :wide)))))))
      (ok (equal '((:closed "side")) (layout-tree-facts tree)) "a refused change changes nothing"))))

(deftest the-layout-of-a-container
  (let ((tree (make-tree (responsive-box) 700 600 :facts '((:mode :list)))))
    (ok (null (layout-tree-layout tree '("w"))) "not before the first update")
    (update-layout-tree tree)
    (let ((layout (layout-tree-layout tree '("w"))))
      (ok (equal '(700 600) (list (layout-width layout) (layout-height layout))))
      (ok (equal +panels+ (layout-children layout)))
      (ok (equal '((:mode :list)) (layout-facts layout)))
      (ok (eq 'two (arrangement layout)))
      (ok (equal (arranged 700) (layout-result-rectangles (solve-layout layout))))
      (ok (eq :applies (getf (layout-why layout 'two-0) :status))))
    (layout-tree-resize tree 1200 600)
    (ok (eq 'two (tree-arrangement tree "w")) "of the last update")
    (ok (null (layout-tree-layout tree '("w" "nav"))) "a leaf has none")
    (ok (null (layout-tree-layout tree '("zz"))))))

(deftest a-window-of-natural-size-has-no-class
  (flet ((reason (thunk) (refusal-reason thunk)))
    (ok (eq :natural (reason (lambda () (make-layout-tree (responsive-box) :height 600)))))
    (ok (eq :none (reason (lambda () (make-layout-tree (responsive-box) :width 600)))))
    (testing "also deep in the tree"
      (ok (eq :natural (reason (lambda ()
                                 (make-layout-tree (box "o" :children (list (responsive-box)))
                                                   :height 600))))))
    (testing "a refused change changes nothing"
      (let ((tree (updated (make-tree (responsive-box) 700 600))))
        (ok (eq :natural (reason (lambda () (layout-tree-resize tree :natural 600)))))
        (ok (equal '() (update-layout-tree tree)))
        (ok (equal (arranged 700) (panel-rectangles tree "w")))))
    (let ((tree (make-tree (leaf "w" 10 10) :natural :natural)))
      (ok (eq :natural (reason (lambda () (layout-tree-follow tree (responsive-box))))))
      (ok (equal "w" (box-key (layout-tree-box tree))))
      (ok (null (box-children (layout-tree-box tree)))))))

(defun cramped-box ()
  "BIG applies from 500 on and holds in no window; its rules differ by class."
  (box "w" :children (list (leaf "a" 10 10))
           :constraints
           (list '(= (left "a") 0)
                 (layout-rules :breakpoints '((:width (:medium 500 0) (:wide 1000 0)))
                               :rules '((rule (:apply big) :- (:width :medium))
                                        (rule (:apply big) :- (:width :wide)))
                               :constraints '((big (= (width "a") 5000)
                                                   (<= (width "a") (width :self))))))))

(deftest an-infeasible-tree-names-the-rules
  (let ((tree (updated (make-tree (cramped-box) 400 100))))
    (flet ((facts-at (width)
             (layout-tree-resize tree width 100)
             (ok (equal '(nil :infeasible)
                        (handler-bind ((layout-tree-infeasible #'continue))
                          (multiple-value-list (update-layout-tree tree)))))
             (loop for entry in (layout-report-core (layout-tree-report tree))
                   when (eq 'big-0 (getf entry :id)) return (getf entry :facts))))
      (ok (equal '((:width :medium)) (facts-at 600)))
      (ok (equal '((:width :wide)) (facts-at 1100))
          "the facts of this update, although the constraints are the same"))
    (testing "REMOVE-CONSTRAINTS excepts it in the tree's box"
      (let ((count 0))
        (handler-bind ((layout-tree-infeasible (lambda (c)
                                                 (when (= 1 (incf count))
                                                   (remove-constraints '(big-0) c)))))
          (update-layout-tree tree)))
      (ok (equal '(big-1) (ruled-ids (layout-tree-layout tree '("w")))))
      (ok (eql 10 (third (layout-tree-rectangle tree '("w" "a"))))))))

(deftest a-class-counts-from-the-last-feasible-update
  (let ((tree (updated (make-tree (box "w" :children (list (leaf "a" 10 10))
                                           :constraints
                                           (list '(= (left "a") 0)
                                                 (layout-rules
                                                  :breakpoints '((:width (:wide 500 100)))
                                                  :rules '((rule (:apply big) :- (:width :wide)))
                                                  :constraints '((big (= (width "a") 5000)
                                                                      (<= (width "a") (width :self)))))))
                                  400 100))))
    (handler-bind ((layout-tree-infeasible #'continue))
      (layout-tree-resize tree 600 100)
      (update-layout-tree tree))
    (layout-tree-resize tree 550 100)
    (update-layout-tree tree)
    (ok (eq :optimal (layout-tree-status tree)) "550 is entered from 400, not from 600")
    (ok (equal '() (ruled-ids (layout-tree-layout tree '("w")))))))
