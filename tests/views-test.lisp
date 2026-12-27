(in-package #:ui-layout/tests)

;;; Layout for a view that does not solve (ui-layout#4; brief: cl-stack
;;; docs/capabilities/ui.md, "Layout for a view behind a wire"): the views here are
;;; headless ones. tests/wire-test.lisp does it over ui-wire.

(defun panels-view (model)
  "A side panel and a main one; MODEL: a plist of :gap, :third and :note."
  (let ((keys (append '("side" "main") (when (getf model :third) '("third")))))
    (ui:window
     (list (constrained
            (append (list (ui:text "Side" :key "side")
                          (ui:text (getf model :note "Main") :key "main"))
                    (when (getf model :third) (list (ui:text "Third" :key "third"))))
            :key "c"
            :constraints (append (row keys :gap (getf model :gap 0) :within :self)
                                 (align 'top (cons :self keys))
                                 (align 'bottom (cons :self keys))
                                 (unless (getf model :third)
                                   '((= (width "side") (* 1/4 (width :self)))))))
           (ui:text (getf model :note "Note") :key "note"))
     :title "W" :key "w")))

(defun report-sizes (run view key-path &rest plist)
  "VIEW reports the layout facts of PLIST for the node at KEY-PATH."
  (loop for (what value) on plist by #'cddr
        do (ui:ui-set-view-fact run view (layout-fact-name key-path what) value)))

(defun told-layouts (run &rest options)
  "-> view layouts of RUN, and a function that updates them and gives what was
answered: ((VIEW COMMIT RECTANGLES) ...)."
  (let* ((answers '())
         (layouts (apply #'make-view-layouts run
                         (lambda (view commit rectangles)
                           (push (list view commit rectangles) answers))
                         options)))
    (values layouts
            (lambda ()
              (setf answers '())
              (let ((count (update-view-layouts layouts)))
                (assert (= count (length answers))))
              (reverse answers)))))

(defun child-handles (run key-path keys)
  (loop for key in keys collect (ui:ui-handle run (append key-path (list key)))))

(deftest each-view-has-its-own-layout
  (with-run (run (view-program #'panels-view '()))
    (headless:make-headless-view run :id 1)
    (headless:make-headless-view run :id 2)
    (multiple-value-bind (layouts update) (told-layouts run)
      (destructuring-bind (side main) (child-handles run '("w" "c") '("side" "main"))
        (ok (null (funcall update)) "a view that says no size is told nothing")
        (report-sizes run 1 '("w" "c") :width 400 :height 100)
        (report-sizes run 2 '("w" "c") :width 800 :height 50)
        (ok (equal `((1 1 ((,side 0 0 100 100) (,main 100 0 300 100)))
                     (2 1 ((,side 0 0 200 50) (,main 200 0 600 50))))
                   (funcall update)))
        (ok (null (funcall update)) "nothing changed")
        (report-sizes run 2 '("w" "c") :width 400)
        (ok (equal `((2 1 ((,side 0 0 100 50) (,main 100 0 300 50)))) (funcall update))
            "the other view is not told, or solved for")
        (ok (equal `((,side 0 0 100 100) (,main 100 0 300 100))
                   (view-layouts-rectangles layouts 1)))))))

(deftest only-new-rectangles-are-told
  (with-run (run (view-program #'panels-view '()))
    (headless:make-headless-view run :id 1)
    (multiple-value-bind (layouts update) (told-layouts run)
      (destructuring-bind (side main) (child-handles run '("w" "c") '("side" "main"))
        (report-sizes run 1 '("w" "c") :width 400 :height 100)
        (funcall update)
        (send-step run '(:gap 8))
        (ok (equal `((1 2 ((,main 108 0 292 100)))) (funcall update)))
        (repeat-view-layouts layouts 1)
        (ok (equal `((1 2 ((,side 0 0 100 100) (,main 108 0 292 100)))) (funcall update)))
        (send-step run '(:gap 8 :note "other"))
        (ok (null (funcall update)) "a commit that moves nothing")))))

(deftest a-child-that-comes-and-goes
  (with-run (run (view-program #'panels-view '()))
    (headless:make-headless-view run :id 1)
    (multiple-value-bind (layouts update) (told-layouts run)
      (report-sizes run 1 '("w" "c") :width 400 :height 100)
      (report-sizes run 1 '("w" "c" "side") :natural-width 50)
      (report-sizes run 1 '("w" "c" "third") :natural-width 60)
      (funcall update)
      (send-step run '(:third t))
      (destructuring-bind (side main third)
          (child-handles run '("w" "c") '("side" "main" "third"))
        (report-sizes run 1 '("w" "c" "main") :natural-width 90)
        (report-sizes run 1 '("w" "c" "third") :natural-width 60)
        (funcall update)
        (ok (equal (list side main third)
                   (mapcar #'first (view-layouts-rectangles layouts 1))))
        (send-step run '())
        (funcall update)
        (ok (equal `((,side 0 0 100 100) (,main 100 0 300 100))
                   (view-layouts-rectangles layouts 1)))))))

(deftest a-nested-container-needs-no-size
  (with-run (run (view-program #'nested-view nil))
    (headless:make-headless-view run :id 1)
    (multiple-value-bind (layouts update) (told-layouts run)
      (declare (ignore layouts))
      (report-sizes run 1 '("w" "outer") :width 500 :height 40)
      (destructuring-bind (inner note) (child-handles run '("w" "outer") '("inner" "note"))
        (destructuring-bind (x y) (child-handles run '("w" "outer" "inner") '("x" "y"))
          (ok (equal `((1 1 ((,inner 0 0 400 40) (,x 0 0 200 40) (,y 200 0 200 40)
                            (,note 400 0 100 40))))
                     (funcall update))
              "in tree order, each relative to its own container"))))))

(deftest a-view-has-the-layout-of-its-own-tree
  ;; a view of one subtree
  (with-run (run (view-program #'panels-view '()))
    (headless:make-headless-view run :id 1 :root '("w" "c"))
    (headless:make-headless-view run :id 2 :root '("w" "note"))
    (multiple-value-bind (layouts update) (told-layouts run)
      (declare (ignore layouts))
      (report-sizes run 1 '("w" "c") :width 400 :height 100)
      (report-sizes run 2 '("w" "c") :width 400 :height 100)
      (ok (equal '(1) (mapcar #'first (funcall update)))))))

(defclass two-class-program (test-program) ())

(defmethod ui:ui-view-classes ((program two-class-program))
  '(:full :compact))

(defmethod ui:ui-view-as ((program two-class-program) model class)
  (panels-view (if (eq :compact class) (list* :third t model) model)))

(deftest a-class-of-views-has-its-own-tree
  (with-run (run (make-instance 'two-class-program :view #'panels-view :model '()))
    (headless:make-headless-view run :id 1)
    (headless:make-headless-view run :id 2 :class :compact)
    (multiple-value-bind (layouts update) (told-layouts run)
      (report-sizes run 1 '("w" "c") :width 400 :height 100)
      (report-sizes run 2 '("w" "c") :width 400 :height 100)
      (funcall update)
      (ok (equal '(2 3) (mapcar (lambda (view) (length (view-layouts-rectangles layouts view)))
                                '(1 2))))
      (ok (null (intersection (mapcar #'first (view-layouts-rectangles layouts 1))
                              (mapcar #'first (view-layouts-rectangles layouts 2))))))))

(defun rotated (list count)
  "LIST with its first COUNT elements at the end."
  (append (nthcdr count list) (subseq list 0 (min count (length list)))))

(defun shuffled-view (keys)
  (ui:window
   (list (constrained (loop for key in keys
                            collect (if (stringp key)
                                        (ui:text key :key key)
                                        (constrained (loop for inner in (rest key)
                                                           collect (ui:text inner :key inner))
                                                     :key (first key)
                                                     :constraints (stack-constraints (rest key)))))
                      :key "c"
                      :constraints (stack-constraints
                                    (loop for key in keys
                                          collect (if (stringp key) key (first key))))))
   :title "W" :key "w"))

(deftest a-tree-followed-through-changes-is-the-tree
  ;; children that come, go and change places, against layouts made afresh
  (let ((random (sb-ext:seed-random-state 4))
        (all '("a" "b" "d" ("in" "x" "y" "z") "e" "f")))
    (flet ((some-keys ()
             (let ((keys (loop for key in all
                               when (plusp (random 3 random))
                                 collect (if (stringp key)
                                             key
                                             (cons (first key)
                                                   (rotated (rest key) (random 3 random)))))))
               (rotated keys (random (1+ (length keys)) random)))))
      (with-run (run (view-program #'shuffled-view '("a")))
        (headless:make-headless-view run :id 1)
        (flet ((report ()
                 (report-sizes run 1 '("w" "c") :width 300 :height 500)
                 (loop for key in '("a" "b" "d" "e" "f")
                       for height from 11
                       do (report-sizes run 1 (list "w" "c" key) :natural-height height))
                 (loop for key in '("x" "y" "z")
                       for height from 21
                       do (report-sizes run 1 (list "w" "c" "in" key) :natural-height height))))
          (multiple-value-bind (layouts update) (told-layouts run)
            (report)
            (ok (loop repeat 40
                      do (send-step run (some-keys))
                         (report)
                         (funcall update)
                      always (multiple-value-bind (fresh update) (told-layouts run)
                               (funcall update)
                               (equal (view-layouts-rectangles fresh 1)
                                      (view-layouts-rectangles layouts 1)))))))))))

(deftest impossible-for-one-view
  (with-run (run (view-program #'bench-view '(240 t)))
    (headless:make-headless-view run :id 1)
    (headless:make-headless-view run :id 2)
    (multiple-value-bind (layouts update) (told-layouts run)
      (flet ((sizes (view width)
               (report-sizes run view '("w" "c") :width width :height 600)
               (report-sizes run view '("w" "c" "nav") :min-width 100)))
        (sizes 1 1000)
        (sizes 2 1000)
        (funcall update)
        (let ((before (view-layouts-rectangles layouts 2)))
          (sizes 1 900)
          (sizes 2 50)
          (ok (equal '(1) (mapcar #'first (funcall update))))
          (ok (equal before (view-layouts-rectangles layouts 2)) "the last ones stay")
          (ok (null (view-layouts-problems layouts 1)))
          (destructuring-bind ((path condition)) (view-layouts-problems layouts 2)
            (ok (equal '("w" "c") path))
            (ok (typep condition 'layout-infeasible)))
          (sizes 2 900)
          (ok (equal '(2) (mapcar #'first (funcall update))))
          (ok (null (view-layouts-problems layouts 2))))))))

(deftest-parametrize a-lie-is-as-if-not-said
    ((lie) :ids ("negative" "huge" "text" "symbol")
     (-5) ((expt 10 40)) ("80") (:wide))
  (with-run (run (view-program #'panels-view '(:third t)))
    (headless:make-headless-view run :id 1)
    (headless:make-headless-view run :id 2)
    (multiple-value-bind (layouts update) (told-layouts run)
      (loop for view in '(1 2)
            do (report-sizes run view '("w" "c") :width 400 :height 100)
               (report-sizes run view '("w" "c" "side") :natural-width 50))
      (report-sizes run 1 '("w" "c" "main") :natural-width lie)
      (funcall update)
      (ok (equal (view-layouts-rectangles layouts 2) (view-layouts-rectangles layouts 1)))
      (report-sizes run 1 '("w" "c") :width lie)
      (ok (null (funcall update)) "a container without a size keeps what it has"))))

(deftest a-ratio-is-rounded
  ;; exact arithmetic with a view's own denominators would grow
  (with-run (run (view-program #'panels-view '()))
    (headless:make-headless-view run :id 1)
    (multiple-value-bind (layouts update) (told-layouts run :grid 1/64)
      (report-sizes run 1 '("w" "c") :width (/ (1+ (expt 3 90)) (expt 3 88)) :height 100)
      (funcall update)
      (ok (equal '(0 0 9/4 100) (rest (first (view-layouts-rectangles layouts 1))))))))

(deftest a-flood-costs-one-solve-and-only-its-own-view
  (let ((backend (make-instance 'counting-backend)))
    (with-run (run (view-program #'panels-view '()))
      (headless:make-headless-view run :id 1)
      (headless:make-headless-view run :id 2)
      (multiple-value-bind (layouts update) (told-layouts run :backend backend :max-facts 100)
        (report-sizes run 1 '("w" "c") :width 400 :height 100)
        (report-sizes run 2 '("w" "c") :width 400 :height 100)
        (let ((one (solves-during backend update)))
          (loop for width from 500 below 900
                do (report-sizes run 1 '("w" "c") :width width))
          (ok (<= (solves-during backend update) one)))
        (ok (zerop (solves-during backend update)))
        (loop for i below 200 do (ui:ui-set-view-fact run 1 (format nil "junk~D" i) i))
        (report-sizes run 1 '("w" "c") :width 300)
        (report-sizes run 2 '("w" "c") :width 300)
        (ok (equal '(2) (mapcar #'first (funcall update))))
        (ok (equal '((nil :facts)) (view-layouts-problems layouts 1)))
        (loop for i below 200 do (ui:ui-set-view-fact run 1 (format nil "junk~D" i) nil))
        (ok (equal '(1) (mapcar #'first (funcall update))))
        (ok (null (view-layouts-problems layouts 1)))))))

(defun secret-view (model)
  "MODEL: who is secret, :child, :container or NIL."
  (let ((secret '(:secret t)))
    (ui:window
     (list (constrained (list (ui:text "hunter2" :key "code"
                                                 :a11y (when (eq model :child) secret))
                              (ui:text "Rest" :key "rest"))
                        :key "c" :a11y (when (eq model :container) secret)
                        :constraints (append (row '("code" "rest") :within :self)
                                             (align 'top '(:self "code" "rest")))))
     :title "W" :key "w")))

(deftest-parametrize a-secret-gives-no-width-away
    ((secret expected) :ids ("open" "secret")
     (nil '(77 10)) (:child '(160 24)))
  (with-run (run (view-program #'secret-view secret))
    (headless:make-headless-view run :id 1)
    (multiple-value-bind (layouts update) (told-layouts run)
      (report-sizes run 1 '("w" "c") :width 400 :height 100)
      (report-sizes run 1 '("w" "c" "code") :natural-width 77 :natural-height 10)
      (funcall update)
      (ok (equal expected (cdddr (first (view-layouts-rectangles layouts 1))))))))

(deftest a-secret-container-is-a-stack
  ;; ui-protocol tells no view the constraints of one
  (with-run (run (view-program #'secret-view :container))
    (headless:make-headless-view run :id 1)
    (multiple-value-bind (layouts update) (told-layouts run)
      (declare (ignore layouts))
      (report-sizes run 1 '("w" "c") :width 400 :height 100)
      (ok (null (funcall update)))
      (send-step run nil)
      (ok (equal '(2) (mapcar (lambda (answer) (length (third answer))) (funcall update)))
          "until it is no secret any more"))))

(deftest a-view-that-was-away-is-told-again
  (with-run (run (view-program #'panels-view '()))
    (let ((view (headless:make-headless-view run :id 1)))
      (declare (ignorable view))
      (multiple-value-bind (layouts update) (told-layouts run)
        (report-sizes run 1 '("w" "c") :width 400 :height 100)
        (funcall update)
        (ui:ui-view-away run 1)
        (report-sizes run 1 '("w" "c") :height 90)
        (ok (null (funcall update)))
        (ui:ui-view-back run 1)
        (ok (equal '(1 2) (let ((answers (funcall update)))
                            (list (length answers) (length (third (first answers)))))))
        (ui:ui-detach-view run 1)
        (ok (null (funcall update)))
        (ok (null (view-layouts-rectangles layouts 1)))))))

(defun arranged-view (model)
  (declare (ignore model))
  (let ((sets (layout-rules
               :constraints `((across ,@(row '("a" "b") :within :self))
                              (down ,@(column '("a" "b") :within :self)))
               :rules '((rule (:apply across) :- (:view-fact "mode" :wide))
                        (rule (:apply down) :- (:view-fact "mode" :tall))))))
    (ui:window
     (list (constrained (list (ui:text "A" :key "a") (ui:text "B" :key "b"))
                        :key "c"
                        :constraints (list sets '(= (width "a") 40) '(= (height "a") 40))))
     :title "W" :key "w")))

(deftest a-rule-reads-the-facts-of-its-view
  (with-run (run (view-program #'arranged-view nil))
    (headless:make-headless-view run :id 1)
    (headless:make-headless-view run :id 2)
    (multiple-value-bind (layouts update) (told-layouts run)
      (loop for (view mode) in '((1 :wide) (2 :tall))
            do (report-sizes run view '("w" "c") :width 100 :height 100)
               (ui:ui-set-view-fact run view "mode" mode))
      (funcall update)
      (ok (equal '(40 0) (subseq (second (view-layouts-rectangles layouts 1)) 1 3)))
      (ok (equal '(0 40) (subseq (second (view-layouts-rectangles layouts 2)) 1 3))))))

(deftest-parametrize view-layouts-refusals
    ((reason options) :ids ("content" "grid")
     (:content '(:secret-content (:natural-width -1)))
     (:size '(:grid 0)))
  (with-run (run (view-program #'panels-view '()))
    (ok (eq reason (refusal-reason
                    (lambda () (apply #'make-view-layouts run #'list options)))))))
