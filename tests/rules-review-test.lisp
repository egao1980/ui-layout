(in-package #:ui-layout/tests)

;;; Layout rules (ui-layout 0.5.0): cases found in review, beside the contract's.

(deftest a-secret-node-without-constraints-is-not-changed-either
  (flet ((reason (view path)
           (let ((run (headless:make-headless-ui
                       (make-instance 'open-program :view view :model '())
                       :agent-access :act
                       :name (format nil "ui-layout-secret-~D" (incf *run-counter*)))))
             (unwind-protect
                  (refusal-reason (lambda ()
                                    (agent-change-constraints path +other-rules+ :run run)))
               (ui:ui-stop run)))))
    (ok (eq :node (reason (panes-view :a11y '(:secret t)) '("w" "c"))))
    (testing "nor one inside a secret node"
      (ok (eq :node (reason (lambda (constraints)
                              (list (ui:window
                                     (list (ui:stack
                                            (list (constrained (list (ui:text "a" :key "nav"))
                                                               :key "c" :constraints constraints))
                                            :key "s" :a11y '(:secret t)))
                                     :key "w")))
                            '("w" "s" "c")))))
    (testing "one that is no secret is"
      (ok (eq :none (reason (panes-view) '("w" "c")))))))

(deftest facts-are-taken-as-they-are-now
  (let* ((facts (list (list :mode (copy-seq "x"))))
         (element (flag-rules '(rule (:apply a) :- (:mode "x")) '(rule (:apply b) :- (:mode "y"))))
         (tree (updated (make-tree (box "w" :children (panel-boxes) :constraints (list element))
                                   10 10 :facts facts)))
         (layout (make-layout :children +panels+ :width 1 :height 1 :facts facts
                              :constraints (list element))))
    (setf (char (second (first facts)) 0) #\y)
    (ok (equal '((:mode "x")) (layout-tree-facts tree)))
    (ok (equal '((:mode "x")) (layout-facts layout)))
    (layout-tree-assume tree facts)
    (update-layout-tree tree)
    (ok (equal '(wish-b) (ruled-ids (layout-tree-layout tree '("w")))))))

(deftest a-float-in-a-fact-is-its-rational
  (let ((rules '((rule (:apply a) :- (:scale ?s) (< 1 ?s)))))
    (ok (equal '(wish-a) (flags (apply #'flag-rules rules) :facts '((:scale 1.5)))))
    (ok (equal '((:scale 3/2)) (layout-facts (make-layout :children '() :width 1 :height 1
                                                          :facts '((:scale 1.5))))))
    (ok (equal '(wish-a) (flags (layout-rules :facts '((:scale 1.5)) :rules rules
                                              :constraints '((a (:constraint wish-a
                                                                 (= (left "nav") 0))))))))))

(deftest an-answer-changed-changes-nothing
  (let* ((layout (make-layout :children (list (copy-seq "nav")) :width 1 :height 1
                              :facts (list (list :mode (copy-seq "x")))
                              :constraints
                              (list (layout-rules
                                     :rules '((rule (:apply s ?p) :- (:part ?p) (:mode "x")))
                                     :constraints '(((s ?p) (= (width ?p) 3)))))))
         (id (first (ruled-ids layout)))
         (why (layout-why layout id)))
    (labels ((spoil (object)
               (cond ((consp object) (spoil (car object)) (spoil (cdr object)))
                     ((stringp object) (fill object #\Z)))))
      (spoil (layout-why layout id))
      (spoil (layout-ruled-constraints layout))
      (spoil (layout-facts layout)))
    (ok (equal '("nav") (layout-children layout)))
    (ok (equal '((:mode "x")) (layout-facts layout)))
    (ok (equal why (layout-why layout id)))))

(deftest layout-rules-refuses-one-id-twice
  (flet ((reason (&rest sets)
           (refusal-reason (lambda () (layout-rules :constraints sets)))))
    (ok (eq :name (reason '(a (:constraint n (= (left "nav") 0)))
                          '(b (:constraint n (= (left "nav") 1))))))
    (ok (eq :name (reason '(a (:constraint n (= (left "nav") 0))
                            (:constraint n (= (left "nav") 1))))))
    (ok (eq :name (reason '((a ?p) (:constraint n (= (left ?p) 0))
                            (:constraint n (= (left ?p) 1))))))
    (ok (eq :name (reason '((a ?p) (:constraint ?p (= (left ?p) 0)))))
        "a name is written out")))

(deftest why-looks-at-every-element-with-the-set
  (let ((layout (make-layout
                 :children +panels+ :width 1 :height 1
                 :constraints
                 (loop for (key mode) in '(("nav" 1) ("main" 3))
                       collect (layout-rules
                                :rules `((rule (:apply least ,key) :- (:mode ,mode)))
                                :constraints '(((least ?p) (= (width ?p) 1))))))))
    (ok (equal '((:mode 3)) (mapcar #'second
                                    (getf (layout-why layout '(:apply least "main")) :reasons))))
    (ok (equal '((:mode 1)) (mapcar #'second
                                    (getf (layout-why layout '(:apply least "nav")) :reasons))))))

#+sbcl
(deftest a-set-named-in-a-locked-package
  (ok (equal '("WORD-0")
             (mapcar #'symbol-name
                     (flags (layout-rules :rules '((rule (:apply sb-ext:word)))
                                          :constraints '((sb-ext:word (= (left "nav") 0)))))))))

(deftest a-size-given-is-the-layouts-own
  ;; the layout of a container of a tree has the window's classes until it is
  ;; given a size itself
  (let* ((inner (box "in" :children (panel-boxes) :constraints (list (responsive))))
         (tree (updated (make-tree (box "w" :children (list inner)
                                            :constraints '((= (left "in") 0) (= (top "in") 0)
                                                           (= (width "in") 700)
                                                           (= (height "in") 600)))
                                   1200 600)))
         (layout (layout-tree-layout tree '("w" "in"))))
    (ok (eql 700 (layout-width layout)))
    (ok (eq 'three (arrangement layout)))
    (ok (eq 'three (arrangement (layout-with layout :facts '((:mode :list))))))
    (ok (eq 'two (arrangement (layout-with layout :width 700))))))
