(in-package #:ui-layout/tests)

;;; Slice UY2, contract tests: a tree that changes. Deltas, what is measured
;;; and solved again, and a tree that cannot be laid out. Brief: "UY2 contract",
;;; Changes, An impossible tree.

;;; ---- deltas ----

(defun note (text)
  (stacked "w" (list (box "text" :measured text) (leaf "ok" 60 28)) :align :start))

(deftest the-first-delta-is-everything
  (let ((tree (make-tree (note "abc") 100 100)))
    (ok (equal '(((("w") nil (0 0 100 100))
                  (("w" "text") nil (0 0 30 20))
                  (("w" "ok") nil (0 20 60 28)))
                 :optimal)
               (multiple-value-list (update-layout-tree tree))))
    (ok (equal '(nil :optimal) (multiple-value-list (update-layout-tree tree))))))

(deftest a-changed-text-moves-what-is-below
  (let ((tree (make-tree (note "abc") 100 100)))
    (update-layout-tree tree)
    (ok (eq t (layout-tree-follow tree (note (characters 12)))))
    ;; nothing is laid out before the update
    (ok (equal '(0 0 30 20) (layout-tree-rectangle tree '("w" "text"))))
    (ok (equal '((("w" "text") (0 0 30 20) (0 0 100 40))
                 (("w" "ok") (0 20 60 28) (0 40 60 28)))
               (update-layout-tree tree)))))

(deftest a-resize-wraps-the-text
  (let ((tree (make-tree (note (characters 12)) 200 100)))
    (update-layout-tree tree)
    (ok (eq t (layout-tree-resize tree 100 100)))
    (ok (equal '((("w") (0 0 200 100) (0 0 100 100))
                 (("w" "text") (0 0 120 20) (0 0 100 40))
                 (("w" "ok") (0 20 60 28) (0 40 60 28)))
               (update-layout-tree tree)))))

(deftest boxes-come-and-go
  (let ((tree (make-tree (stacked "w" (list (leaf "a" 10 10) (leaf "b" 10 10))) 100 100)))
    (update-layout-tree tree)
    (layout-tree-follow tree (stacked "w" (list (leaf "c" 10 30) (leaf "b" 10 10))))
    (ok (equal '((("w" "c") nil (0 0 100 30))
                 (("w" "b") (0 10 100 10) (0 30 100 10)))
               (update-layout-tree tree)))
    (ok (null (layout-tree-rectangle tree '("w" "a"))))
    (ok (equal '(("w") ("w" "c") ("w" "b")) (mapcar #'first (layout-tree-rectangles tree))))))

(deftest a-refused-change-changes-nothing
  (let ((tree (make-layout-tree (stacked "w" (list (leaf "a" 10 10))) :width 100 :height 100)))
    (update-layout-tree tree)
    (ok (eq :measure (refusal-reason (lambda () (layout-tree-follow tree (note "abc"))))))
    (ok (eq :size (refusal-reason (lambda () (layout-tree-resize tree 50 -1)))))
    (ok (null (update-layout-tree tree)))
    (ok (equal '(0 0 100 100) (layout-tree-rectangle tree '("w"))))))

(deftest rectangles-are-the-callers-own
  (let ((tree (make-tree (note "abc") 100 100)))
    (let ((delta (update-layout-tree tree)))
      (setf (first (third (first delta))) 99))
    (setf (second (first (layout-tree-rectangles tree))) 99)
    (setf (first (layout-tree-rectangle tree '("w"))) 99)
    (ok (equal '(0 0 100 100) (layout-tree-rectangle tree '("w"))))
    (ok (null (update-layout-tree tree)))))

;;; ---- what is measured and solved again ----

(defun cards (count changed-text)
  "A column of COUNT cards, each with a text and a button. Every tree is made
anew: equal boxes, not the same ones."
  (stacked "w"
           (loop for i below count
                 collect (stacked i (list (box "text" :measured (if (= i 2)
                                                                    changed-text
                                                                    (format nil "text ~D" i)))
                                          (leaf "ok" 60 28))
                                  :padding 5))))

(deftest only-what-changed-is-measured
  (let ((*measured* '())
        (tree (make-tree (cards 8 "short") 200 1000 :measure #'recording-measure)))
    (update-layout-tree tree)
    ;; no text twice at one width
    (ok (= (length *measured*) (length (remove-duplicates *measured* :test #'equal))))
    (ok (= 8 (length (remove-duplicates (mapcar #'first *measured*) :test #'equal))))
    (setf *measured* '())
    (layout-tree-follow tree (cards 8 "longer"))
    (update-layout-tree tree)
    (ok (equal '("longer") (remove-duplicates (mapcar #'first *measured*) :test #'equal)))
    (setf *measured* '())
    (layout-tree-resize tree 200 1100)
    (update-layout-tree tree)
    (ok (null *measured*))
    ;; a new width is measured, the natural size is known
    (layout-tree-resize tree 180 1100)
    (update-layout-tree tree)
    (ok (= 8 (length *measured*)))
    (ok (every (lambda (call) (eql 170 (second call))) *measured*))))

(deftest only-what-changed-is-solved
  (let* ((backend (make-instance 'counting-backend))
         (tree (make-tree (cards 12 "short") 200 2000 :backend backend))
         (all (solves-during backend (lambda () (update-layout-tree tree)))))
    (ok (plusp all))
    (ok (zerop (solves-during backend (lambda () (update-layout-tree tree)))))
    (layout-tree-follow tree (cards 12 "short"))
    (ok (zerop (solves-during backend (lambda () (update-layout-tree tree)))))
    ;; one text grows by a line: its card and the column, not eleven cards.
    ;; What moves: the card, its text and button, and nine cards of three boxes
    (layout-tree-follow tree (cards 12 (characters 30)))
    (let* ((delta nil)
           (some (solves-during backend
                                (lambda () (setf delta (update-layout-tree tree))))))
      (ok (= 30 (length delta)))
      (ok (plusp some))
      (ok (< some (/ all 3))))))

(deftest a-scroll-solves-nothing
  (let* ((backend (make-instance 'counting-backend))
         (tree (make-tree (scrolling-list :vertical) 100 100 :backend backend))
         (delta nil))
    (ok (plusp (solves-during backend (lambda () (update-layout-tree tree)))))
    (layout-tree-scroll tree '("w" "scroll") 0 10)
    (ok (zerop (solves-during backend (lambda () (setf delta (update-layout-tree tree))))))
    (ok (= 3 (length delta)))))

;;; ---- an impossible tree ----

(defun two-buttons ()
  (stacked "w" (list (rigid "a" 60 28) (rigid "b" 60 28)) :direction :horizontal))

(deftest an-impossible-tree-keeps-the-last-rectangles
  (let* ((tree (make-tree (two-buttons) 200 100))
         (before (progn (update-layout-tree tree) (layout-tree-rectangles tree))))
    (layout-tree-resize tree 100 100)
    (ok (signals (update-layout-tree tree) 'layout-tree-infeasible))
    (multiple-value-bind (values reports)
        (call-continuing (lambda () (update-layout-tree tree)))
      (ok (equal '(nil :infeasible) values))
      (ok (= 1 (length reports)))
      (ok (member :container-width (layout-report-ids (first reports)))))
    (ok (equal before (layout-tree-rectangles tree)))
    (ok (eq :infeasible (layout-tree-status tree)))
    (ok (typep (layout-tree-report tree) 'layout-report))
    (ok (equal '("w") (nth-value 1 (layout-tree-report tree))))
    ;; and goes on once it fits; the delta is against the rectangles kept
    (layout-tree-resize tree 200 90)
    (ok (equal '((("w") (0 0 200 100) (0 0 200 90))
                 (("w" "a") (0 0 60 100) (0 0 60 90))
                 (("w" "b") (60 0 60 100) (60 0 60 90)))
               (update-layout-tree tree)))
    (ok (eq :optimal (layout-tree-status tree)))
    (ok (null (layout-tree-report tree)))))

(defun quarrel ()
  "A window whose card holds two written constraints that cannot both hold."
  (stacked "w"
           (list (leaf "head" 10 10)
                 (box "card" :children (list (box "a" :content '(:natural-height 10)))
                             :constraints '((= (left "a") 0) (= (top "a") 0)
                                            (<= (right "a") (right :self))
                                            (:constraint big (>= (width "a") 300))
                                            (:constraint small (<= (width "a") 200)))))))

(deftest an-impossible-container-is-named
  (let* ((tree (make-tree (quarrel) 400 100))
         (condition (handler-case (update-layout-tree tree)
                      (layout-infeasible (c) c))))
    (ok (typep condition 'layout-tree-infeasible))
    (ok (equal '("w" "card") (layout-tree-infeasible-path condition)))
    (ok (equal '(big small) (layout-report-ids (layout-infeasible-report condition))))
    (ok (string= (newline-lines "container (\"w\" \"card\")"
                                "infeasible layout: 2 constraints cannot hold together"
                                "  big: (>= (width \"a\") 300)"
                                "  small: (<= (width \"a\") 200)")
                 (princ-to-string condition)))
    ;; there was no layout before
    (ok (null (layout-tree-rectangles tree)))))

(deftest constraints-are-removed-from-the-container-that-cannot-hold
  (let ((tree (make-tree (quarrel) 400 100)))
    (call-removing '(small) (lambda () (update-layout-tree tree)))
    (ok (eq :optimal (layout-tree-status tree)))
    (ok (equal '(0 10 300 10) (layout-tree-rectangle tree '("w" "card" "a"))))
    ;; the tree's box is the one without the constraint
    (let ((card (second (box-children (layout-tree-box tree)))))
      (ok (equal '(big) (constraint-names (box-constraints card))))
      (ok (= 4 (length (box-constraints card)))))
    ;; what is followed next is taken as it is
    (layout-tree-follow tree (quarrel))
    (ok (signals (update-layout-tree tree) 'layout-tree-infeasible))))

(deftest a-measurer-that-fails-changes-nothing
  (let* ((broken nil)
         (tree (make-tree (note "abc") 100 100
                          :measure (lambda (text width)
                                     (when broken (error "no font"))
                                     (measure-characters text width)))))
    (update-layout-tree tree)
    (layout-tree-follow tree (note (characters 12)))
    (setf broken t)
    (ok (signals (update-layout-tree tree) 'simple-error))
    (ok (equal '(0 0 30 20) (layout-tree-rectangle tree '("w" "text"))))
    (setf broken nil)
    (ok (= 2 (length (update-layout-tree tree))))))
