(in-package #:ui-layout/tests)

;;; A new width without a new solve (ui-layout#10). A tree keeps how its answers
;;; move with the width and answers from that where it holds. The oracle is the
;;; path without it: a tree made afresh for every step, which has nothing to keep,
;;; on a backend that knows no range, so that every question is solved.

(defclass oracle-backend (counting-backend) ()
  (:documentation "Cassowary without ranges, counting."))

(defmethod opt:backend-solve-range ((backend oracle-backend) problem id &key budget)
  (declare (ignore id))
  (values (opt:backend-solve backend problem :budget budget) nil))

;;; ---- generated trees, as data ----
;;;
;;; (:text KEY COUNT . OPTIONS)              a measured text of COUNT characters
;;; (:leaf KEY CONTENT)                      a box with content sizes
;;; (:node KEY CONSTRAINTS CHILDREN . OPTIONS)  a container

(defun make-dice (seed)
  "A function of N: the next pseudo-random integer below N."
  (let ((state (+ 1 (mod (* 48271 (1+ seed)) 2147483646))))
    (lambda (n)
      (setf state (mod (* 48271 state) 2147483647))
      (mod (floor state 7) n))))

(defun pick (dice &rest items)
  (elt items (funcall dice (length items))))

(defun numbered (name number)
  (intern (format nil "~A-~D" name number) '#:ui-layout/tests))

(defun written-constraints (dice keys)
  "KEYS in a line that hugs, stretches or shares, with wishes and least widths, some
of which cannot hold in a narrow window."
  (append
   (loop for key in keys
         for before = nil then previous
         for previous = key
         collect `(= (top ,key) (top :self))
         collect (if before
                     `(= (left ,key) (+ (right ,before) ,(pick dice 0 4 7)))
                     `(= (left ,key) (left :self)))
         collect `(<= (bottom ,key) (bottom :self))
         when (zerop (funcall dice 4))
           collect `(>= (width ,key) ,(pick dice 30 90 140))
         when (zerop (funcall dice 3))
           collect `(:constraint ,(numbered 'wish key) (= (width ,key) ,(pick dice 60 100 210))
                     :strength (:weak ,(pick dice 1 2 5)))
         when (zerop (funcall dice 4))
           collect `(:constraint ,(numbered 'share key)
                     (= (width ,key) (* ,(pick dice 1/3 1/2 2/7) (width :self)))
                     :strength ,(pick dice :medium :strong)))
   (list `(,(pick dice '<= '<= '=) (right ,(first (last keys))) (right :self)))))

(defun generated-constraints (dice keys)
  (let ((gap (pick dice 0 4 5))
        (padding (pick dice 0 3 8)))
    (case (funcall dice 7)
      ((0 1) (stack-constraints keys :gap gap :padding padding
                                     :align (pick dice :stretch :start :center :end)
                                     :fill (when (zerop (funcall dice 3)) (first keys))))
      ((2 3) (stack-constraints keys :direction :horizontal :gap gap :padding padding
                                     :align (pick dice :stretch :start :center)
                                     :fill (when (zerop (funcall dice 2))
                                             (first (last keys)))))
      (4 (grid-constraints keys :columns (1+ (funcall dice 3)) :gap gap :padding padding))
      (5 (if (= 2 (length keys))
             (split-constraints (first keys) (second keys)
                                :position (pick dice 25 50 70) :divider gap)
             (stack-constraints keys :gap gap)))
      (t (written-constraints dice keys)))))

(defun generated-node (dice key depth)
  (let ((kind (funcall dice 10)))
    (cond ((and (plusp depth) (< kind (if (= depth 3) 10 5)))
           (let ((keys (loop for place from 0 to (+ 1 (funcall dice 3)) collect place)))
             (list* :node key (generated-constraints dice keys)
                    (loop for child in keys
                          collect (generated-node dice child (1- depth)))
                    (append (when (zerop (funcall dice 6))
                              (list :scroll (pick dice :vertical :horizontal :both)))
                            (when (zerop (funcall dice 6))
                              (list :flexible (pick dice :width :height :both)))))))
          ((< kind 8)
           (list* :text key (+ 1 (funcall dice 40))
                  (when (zerop (funcall dice 6))
                    (list :content (list :min-width (pick dice 20 60))))))
          (t
           (list :leaf key
                 (append (list :natural-width (+ 5 (funcall dice 90))
                               :natural-height (+ 5 (funcall dice 40)))
                         (when (zerop (funcall dice 3))
                           (list :min-width (+ 5 (funcall dice 30))))
                         (when (zerop (funcall dice 5))
                           (list :max-width (+ 95 (funcall dice 60))))))))))

(defun data-box (data)
  (ecase (first data)
    (:text (destructuring-bind (key count . options) (rest data)
             (apply #'box key :measured (characters count) options)))
    (:leaf (destructuring-bind (key content) (rest data)
             (box key :content content)))
    (:node (destructuring-bind (key constraints children . options) (rest data)
             (apply #'box key :constraints constraints
                              :children (mapcar #'data-box children)
                              options)))))

(defun changed-data (dice data)
  "DATA with one thing in it changed: a text, the sizes of a leaf, the constraints
of a container, or a child that comes or goes with them."
  (ecase (first data)
    (:text (list* :text (second data) (+ 1 (funcall dice 40)) (cdddr data)))
    (:leaf (generated-node dice (second data) 0))
    (:node
     (destructuring-bind (key constraints children . options) (rest data)
       (case (funcall dice 6)
         (0 (list* :node key (generated-constraints dice (mapcar #'second children))
                   children options))
         (1 (let ((children (if (cddr children)
                                (butlast children)
                                (append children
                                        (list (generated-node dice (length children) 1))))))
              (list* :node key (generated-constraints dice (mapcar #'second children))
                     children options)))
         (t (let ((place (funcall dice (length children))))
              (list* :node key constraints
                     (loop for child in children
                           for position from 0
                           collect (if (= position place) (changed-data dice child) child))
                     options))))))))

;;; ---- a script on a tree, against the oracle ----

(defun updated-tree (tree)
  "UPDATE TREE -> its status; an infeasible one keeps its last rectangles."
  (nth-value 1 (handler-bind ((layout-tree-infeasible #'continue))
                 (update-layout-tree tree))))

(defun tree-state (tree paths)
  "All a caller can read of TREE after an update."
  (list :rectangles (layout-tree-rectangles tree)
        :extents (loop for path in paths collect (layout-tree-extent tree path))))

(defun infeasible-state (tree)
  (multiple-value-bind (report path) (layout-tree-report tree)
    (list (and report (layout-report-text report)) path)))

(defun scrolling-paths (data &optional above)
  (when (eq :node (first data))
    (let ((path (append above (list (second data)))))
      (append (when (getf (nthcdr 4 data) :scroll) (list path))
              (loop for child in (fourth data) append (scrolling-paths child path))))))

(defun next-width (dice width)
  (if (eq :natural width)
      (pick dice 300 640)
      (case (funcall dice 12)
        (0 :natural)
        (1 0)
        (2 (+ 20 (funcall dice 60)))
        (3 (+ 700 (funcall dice 400)))
        (4 (/ (+ 100 (funcall dice 3000)) 7))
        ;; the window's edge under a pointer
        (t (max 0 (+ width (- (funcall dice 60) 30)))))))

(defun run-width-script (seed &key (steps 24) (backend (make-instance 'counting-backend)))
  "A generated tree under STEPS changes, most of them widths; after each it must
have what a tree made afresh on the oracle has. -> plist: the steps that
differed, the statuses seen, and the solves of the tree and of the oracle."
  (let* ((dice (make-dice seed))
         (oracle (make-instance 'oracle-backend))
         (grid (pick dice nil nil 1 4/5))
         (data (generated-node dice "root" 3))
         (width (pick dice 300 500 641))
         (height (pick dice 400 :natural 1000))
         (tree (make-tree (data-box data) width height :backend backend :grid grid))
         (last-state nil)
         (wrong '())
         (statuses '()))
    (dotimes (step steps)
      (unless (zerop step)
        (case (funcall dice 10)
          (0 (setf height (pick dice 200 400 :natural 1000))
           (layout-tree-resize tree width height))
          ((1 2) (setf data (changed-data dice data))
           (layout-tree-follow tree (data-box data)))
          (t (setf width (next-width dice width))
           (layout-tree-resize tree width height))))
      (let* ((paths (scrolling-paths data))
             (fresh (make-tree (data-box data) width height :backend oracle :grid grid))
             (status (updated-tree tree))
             (expected (updated-tree fresh)))
        (push status statuses)
        (unless (and (eq status expected)
                     (if (eq :infeasible status)
                         ;; the report is the same, and the last rectangles stay
                         (and (equal (infeasible-state tree) (infeasible-state fresh))
                              (or (null last-state)
                                  (equal (getf last-state :rectangles)
                                         (layout-tree-rectangles tree))))
                         (equal (tree-state tree paths) (tree-state fresh paths))))
          (push step wrong))
        (unless (eq :infeasible status)
          (setf last-state (tree-state tree paths)))))
    (list :wrong (nreverse wrong) :statuses (nreverse statuses)
          :solves (solves backend) :oracle-solves (solves oracle))))

(deftest-parametrize a-tree-that-changes-has-what-a-fresh-one-has
    ((seed) :rows (loop for seed from 1 to 60 collect (list seed)))
  (let ((result (run-width-script seed)))
    (ok (null (getf result :wrong)))))

;;; ---- when nothing is solved, and when it must be ----

(defun toolbar (&key (label 40) (gap 4) (least 0) extra)
  "Three things packed to the left, the first with a label LABEL wide."
  (box "bar"
       :constraints (append (stack-constraints '(0 1 2) :direction :horizontal :gap gap)
                            `((>= (width 2) ,least))
                            extra)
       :children (list (leaf 0 label 20) (leaf 1 30 20) (leaf 2 50 20))))

(defun solves-after (tree backend change)
  "The solves of the update of TREE after CHANGE, a function."
  (funcall change)
  (solves-during backend (lambda () (updated-tree tree))))

(defun same-as-fresh-p (tree box width height)
  (let ((fresh (make-tree box width height :backend (make-instance 'oracle-backend))))
    (and (eq (updated-tree fresh) (layout-tree-status tree))
         (equal (layout-tree-rectangles tree) (layout-tree-rectangles fresh)))))

(deftest a-new-width-that-holds-solves-nothing
  (let* ((backend (make-instance 'counting-backend))
         (tree (make-tree (toolbar) 400 60 :backend backend)))
    (ok (plusp (solves-after tree backend (lambda ()))))
    (loop for width in '(390 1000 300 2000/7 150 400)
          do (ok (zerop (solves-after tree backend
                                      (lambda () (layout-tree-resize tree width 60)))))
             (ok (same-as-fresh-p tree (toolbar) width 60)))
    (testing "a width at which the things no longer fit is solved"
      (ok (plusp (solves-after tree backend (lambda () (layout-tree-resize tree 90 60)))))
      (ok (same-as-fresh-p tree (toolbar) 90 60)))
    (testing "so is the way back, for the answer there was let go"
      (ok (plusp (solves-after tree backend (lambda () (layout-tree-resize tree 400 60)))))
      (ok (same-as-fresh-p tree (toolbar) 400 60)))))

(deftest a-change-beside-the-width-is-solved
  ;; each change comes with a width at which the old answer would still hold
  (loop for (box height) in (list (list (toolbar :label 41) 60)
                                  (list (toolbar :gap 5) 60)
                                  (list (toolbar :least 70) 60)
                                  (list (toolbar :extra '((<= (width 1) 25))) 60)
                                  (list (toolbar) 61))
        do (let* ((backend (make-instance 'counting-backend))
                  (tree (make-tree (toolbar) 400 60 :backend backend)))
             (update-layout-tree tree)
             (ok (plusp (solves-after tree backend
                                      (lambda ()
                                        (layout-tree-follow tree box)
                                        (layout-tree-resize tree 390 height)))))
             (ok (same-as-fresh-p tree box 390 height)))))

;;; ---- at the ends of a range ----

(defclass range-recorder (counting-backend)
  ((ends :initform '() :accessor ends))
  (:documentation "Keeps the ends of the ranges it gives, as shifts of the width asked about."))

(defmethod opt:backend-solve-range :around ((backend range-recorder) problem id &key budget)
  (declare (ignore problem id budget))
  (multiple-value-bind (solution range) (call-next-method)
    (dolist (end (list (getf range :low) (getf range :high)))
      (when end (pushnew end (ends backend))))
    (values solution range)))

(defun run-edge-script (seed &key (most 6))
  "A generated tree taken to the ends of its ranges: from a width inside to just
before an end, onto it and just past it, each compared with a fresh tree.
-> plist: the widths that differed, how many ends, and how many updates solved nothing."
  (let* ((dice (make-dice seed))
         (oracle (make-instance 'oracle-backend))
         (data (generated-node dice "root" 3))
         (box (data-box data))
         (paths (scrolling-paths data))
         (height (pick dice 400 :natural))
         (backend (make-instance 'range-recorder))
         (tree nil)
         (wrong '())
         (held 0)
         (seen 0))
    (flet ((at (width)
             (layout-tree-resize tree width height)
             (setf (solves backend) 0)
             (let* ((fresh (make-tree box width height :backend oracle))
                    (status (updated-tree tree)))
               (when (zerop (solves backend)) (incf held))
               (unless (and (eq status (updated-tree fresh))
                            (if (eq :infeasible status)
                                (equal (infeasible-state tree) (infeasible-state fresh))
                                (equal (tree-state tree paths) (tree-state fresh paths))))
                 (push width wrong)))))
      (dolist (base '(500 260))
        ;; made anew, so that the ends are shifts of BASE
        (setf (ends backend) '()
              tree (make-tree box base height :backend backend))
        (at base)
        (loop for end in (sort (remove-if-not (lambda (end) (< (- base) end 2000))
                                              (remove 0 (ends backend)))
                               #'< :key #'abs)
              repeat most
              for edge = (+ base end)
              do (incf seen)
                 (dolist (near '(1/1000 1))
                   (let ((near (min near (/ (abs end) 2) (/ edge 2))))
                     (dolist (width (list (- edge near) edge (+ edge near)))
                       (at base)
                       (at width)))))))
    (list :wrong (nreverse wrong) :ends seen :held held)))

(deftest-parametrize the-ends-of-a-range-are-as-in-a-fresh-tree
    ((seed) :rows (loop for seed from 1 to 25 collect (list seed)))
  (let ((result (run-edge-script seed)))
    (ok (null (getf result :wrong)))))

(deftest the-end-itself-is-solved
  ;; the things and their gaps are 128 wide: from there on they do not fit
  (let* ((backend (make-instance 'range-recorder))
         (tree (make-tree (toolbar) 400 60 :backend backend)))
    (update-layout-tree tree)
    (loop for (width held-p) in '((128001/1000 t) (128 nil) (127999/1000 nil))
          do (layout-tree-resize tree 400 60)
             (update-layout-tree tree)
             (let ((solves (solves-after tree backend
                                         (lambda () (layout-tree-resize tree width 60)))))
               (ok (eq held-p (zerop solves))))
             (ok (same-as-fresh-p tree (toolbar) width 60)))))

(deftest a-width-that-cannot-hold-and-one-that-can-again
  (let* ((box (toolbar :least 70 :extra '((>= (width 0) 40) (>= (width 1) 30))))
         (tree (make-tree box 400 60)))
    (loop for (width status) in '((400 :optimal) (100 :infeasible) (99 :infeasible)
                                  (148 :optimal) (147 :infeasible) (300 :optimal))
          do (layout-tree-resize tree width 60)
             (ok (eq status (updated-tree tree)))
             (if (eq status :optimal)
                 (ok (same-as-fresh-p tree box width 60))
                 (let ((fresh (make-tree box width 60 :backend (make-instance 'oracle-backend))))
                   (updated-tree fresh)
                   (ok (equal (infeasible-state tree) (infeasible-state fresh))))))))

(deftest a-backend-that-knows-no-range-solves-every-width
  (let* ((backend (make-instance 'oracle-backend))
         (tree (make-tree (toolbar) 400 60 :backend backend)))
    (update-layout-tree tree)
    (ok (plusp (solves-after tree backend (lambda () (layout-tree-resize tree 390 60)))))
    (ok (same-as-fresh-p tree (toolbar) 390 60))))
