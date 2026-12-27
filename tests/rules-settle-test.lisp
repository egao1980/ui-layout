(in-package #:ui-layout/tests)

;;; Layout rules (ui-layout 0.5.0): a layout does not jump back and forth
;;; ("Settled, not flickering").

(defun walked (widths change arrangement)
  "The arrangement after each of WIDTHS: CHANGE is called with the width."
  (loop for width in widths
        do (funcall change width)
        collect (funcall arrangement)))

(defparameter +trembling-widths+
  '(1000 985 1000 1019 1020 1000 999 1019 600 599 619 620 1500 599 1500)
  "Around both starts, with margins of 20.")

(defparameter +settled+
  '(three two two two three three two two two stacked stacked two three stacked three))

(deftest a-class-is-entered-at-its-start-and-its-margin
  (testing "a layout that changes"
    (let ((layout (responsive-layout 1000 :breakpoints (width-classes 20))))
      (ok (equal +settled+
                 (walked +trembling-widths+
                         (lambda (width) (setf layout (layout-with layout :width width)))
                         (lambda () (arrangement layout)))))))
  (testing "a session"
    (let ((session (make-layout-session
                    (responsive-layout 1000 :breakpoints (width-classes 20)))))
      (ok (equal +settled+
                 (walked +trembling-widths+
                         (lambda (width)
                           (layout-resize session width 600)
                           (update-layout session))
                         (lambda () (arrangement (layout-session-layout session))))))))
  (testing "a session that follows layouts made anew"
    (let ((session (make-layout-session
                    (responsive-layout 1000 :breakpoints (width-classes 20)))))
      (ok (equal +settled+
                 (walked +trembling-widths+
                         (lambda (width)
                           (layout-session-follow
                            session (responsive-layout width :breakpoints (width-classes 20)))
                           (update-layout session))
                         (lambda () (arrangement (layout-session-layout session))))))))
  (testing "a tree"
    (let ((tree (make-tree (responsive-box :breakpoints (width-classes 20)) 1000 600)))
      (ok (equal +settled+
                 (walked +trembling-widths+
                         (lambda (width)
                           (layout-tree-resize tree width 600)
                           (update-layout-tree tree))
                         (lambda () (tree-arrangement tree "w"))))))))

(deftest a-new-layout-remembers-nothing
  (loop for (width name) in '((599 stacked) (600 two) (999 two) (1000 three))
        do (ok (eq name (arrangement
                         (responsive-layout width :breakpoints (width-classes 500)))))))

(deftest a-margin-is-1-when-not-given
  (flet ((after (width)
           (arrangement (layout-with (responsive-layout 999 :breakpoints (width-classes))
                                     :width width))))
    (ok (eq 'two (after 1000)))
    (ok (eq 'two (after 2001/2)))
    (ok (eq 'three (after 1001)))))

(deftest a-class-between-is-entered-when-the-next-waits
  (let ((layout (responsive-layout 100 :breakpoints '((:width (:medium 600 5) (:wide 1000 50))))))
    (ok (eq 'two (arrangement (layout-with layout :width 1010))))
    (ok (eq 'three (arrangement (layout-with layout :width 1050))))))

(deftest other-breakpoints-start-anew
  (let ((layout (responsive-layout 999 :breakpoints (width-classes 20))))
    (ok (eq 'two (arrangement (layout-with layout :width 1000)))
        "the same ones remember")
    (ok (eq 'three (arrangement
                    (layout-with layout :width 1000
                                        :constraints (list (responsive
                                                            :breakpoints (width-classes 21)))))))))

;;; ---- a scroll bar that takes the width it depends on ----

(defun changes-in (list)
  (loop for (a b) on list count (and b (not (eq a b)))))

(deftest a-width-the-layout-changes-itself
  ;; a view 1000 wide; three columns are too high there and get a bar 15 wide,
  ;; two are not: the bar takes the width that decides whether there is a bar
  (flet ((updates (margin)
           (let ((layout (responsive-layout 1000 :breakpoints (width-classes margin))))
             (loop repeat 12
                   collect (arrangement layout)
                   do (setf layout (layout-with layout
                                                :width (if (eq 'three (arrangement layout))
                                                           985
                                                           1000)))))))
    (testing "without a margin the layout jumps with every update"
      (ok (= 11 (changes-in (updates 0)))))
    (testing "with a margin above the bar's width it settles after one"
      (ok (= 1 (changes-in (updates 16)))))))

;;; ---- a rule cannot change what it reads ----

(deftest a-rule-cannot-change-what-it-reads
  (dolist (rule '((rule (:width :medium) :- (:apply a))
                  (rule (:part "nav") :- (:apply a))
                  (rule (:height ?c) :- (:width ?c))))
    (ok (eq :rule (refusal-reason
                   (lambda ()
                     (layout-rules :breakpoints '((:width (:medium 1)))
                                   :rules (list rule)
                                   :constraints '((a (= (left "nav") 0)))))))))
  (ok (signals (layout-rules :rules '((rule (:apply a) :- (not (:apply b)))
                                      (rule (:apply b) :- (not (:apply a))))
                             :constraints '((a (= (left "nav") 0)) (b (= (left "nav") 1))))
               'logic:logic-unstratifiable)
      "one that applies when the other does not, and the other way round"))

(deftest a-tree-reads-the-window-and-not-the-box
  ;; the rules make the box narrow; if they read the box, they would no
  ;; longer hold, and it would be wide again
  (let* ((inner (box "inner" :children (list (leaf "a" 10 10))
                             :constraints '((= (left "a") 0))))
         (outer (box "w" :children (list inner)
                         :constraints
                         (list '(= (left "inner") 0) '(= (top "inner") 0)
                               '(= (height "inner") 10)
                               (layout-rules :breakpoints '((:width (:wide 500 0)))
                                             :rules '((rule (:apply narrow) :- (:width :wide))
                                                      (rule (:apply full) :- (not (:width :wide))))
                                             :constraints '((narrow (= (width "inner") 100))
                                                            (full (= (width "inner") (width :self))))))))
         (tree (make-tree outer 600 100)))
    (update-layout-tree tree)
    (ok (equal '(0 0 100 10) (layout-tree-rectangle tree '("w" "inner"))))
    (ok (equal '() (update-layout-tree tree)) "and it stays")
    (layout-tree-resize tree 499 100)
    (update-layout-tree tree)
    (ok (equal '(0 0 499 10) (layout-tree-rectangle tree '("w" "inner"))))))
