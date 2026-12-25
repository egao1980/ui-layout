(in-package #:ui-layout/tests)

;;; Slice UY, contract tests: the CONSTRAINED container as a ui-protocol node.
;;; Brief: "UY contract" (The node).

(defparameter +pair+ '((= (left "a") 0) (= (left "b") (+ (right "a") 8))))

(defun pair-node (&rest keys)
  (apply #'constrained (list (ui:button "A" :key "a") (ui:text "B" :key "b"))
         :key "c" keys))

(defun pair-tree (&rest keys)
  (list (ui:window (list (apply #'pair-node keys)) :key "w")))

(defun ops-between (before after)
  "The ops that take the tree BEFORE to AFTER."
  (multiple-value-bind (ops mirror) (ui:reconcile nil before)
    (declare (ignore ops))
    (values (ui:reconcile mirror after))))

(deftest constrained-is-a-stack
  (let ((node (pair-node :constraints +pair+)))
    (ok (typep node 'constrained))
    (ok (typep node 'ui:stack) "a backend that does not know the class has a stack")
    (ok (typep node 'ui:ui-node))
    (ok (equal +pair+ (constrained-constraints node)))
    (ok (equal '("a" "b") (mapcar #'ui:node-key (ui:node-children node))))
    (ok (equal "c" (ui:node-key node)))
    (ok (eq :group (ui:node-role node)))
    (ok (null (ui:node-actions node)))))

(deftest constrained-props
  (ok (equal (ui:node-props (pair-node :constraints +pair+))
             `((:constraints . ,+pair+) (:gap . :m) (:direction . :vertical)
               (:enabled . t) (:visible . t) (:a11y)))
      ":constraints first, then the stack's props and the common tail")
  (ok (equal (ui:node-props (pair-node))
             '((:constraints) (:gap . :m) (:direction . :vertical)
               (:enabled . t) (:visible . t) (:a11y)))
      "an ordinary prop: present when there are none")
  (ok (equal (ui:node-props (pair-node :constraints +pair+ :gap :l :direction :horizontal
                                       :enabled nil :tooltip "Panels" :busy t))
             `((:constraints . ,+pair+) (:gap . :l) (:direction . :horizontal)
               (:enabled) (:visible . t) (:a11y) (:tooltip . "Panels") (:busy . t)))
      "the stack's arguments and UN's extension tail are the stack's")
  (ok (equal (ui:node-props (ui:stack (list (ui:text "B" :key "b")) :key "s"))
             '((:gap . :m) (:direction . :vertical) (:enabled . t) (:visible . t) (:a11y)))
      "a stack is what it was"))

(deftest constrained-reconcile-ops
  (ok (equal (ui:reconcile nil (pair-tree :constraints +pair+))
             `((:create 1 ui:window
                ((:title) (:width) (:height) (:min-width) (:min-height) (:resizable . t)
                 (:on-close) (:on-resize) (:on-focus) (:on-drop)
                 (:enabled . t) (:visible . t) (:a11y)))
               (:create 2 constrained
                ((:constraints . ,+pair+) (:gap . :m) (:direction . :vertical)
                 (:enabled . t) (:visible . t) (:a11y)))
               (:create 3 ui:button
                ((:label . "A") (:on-click) (:enabled . t) (:visible . t) (:a11y)))
               (:insert 2 3 0)
               (:create 4 ui:text
                ((:string . "B") (:enabled . t) (:visible . t) (:a11y)))
               (:insert 2 4 1)
               (:insert 1 2 0)
               (:insert 0 1 0))))
  (ok (null (ops-between (pair-tree :constraints +pair+)
                         (pair-tree :constraints (copy-tree +pair+))))
      "equal constraints are no change")
  (ok (equal (ops-between (pair-tree :constraints +pair+)
                          (pair-tree :constraints '((= (left "a") 4))))
             '((:set 2 :constraints ((= (left "a") 4))))))
  (ok (equal (ops-between (pair-tree :constraints +pair+) (pair-tree))
             '((:set 2 :constraints nil)))
      "constraints that go are a :set with NIL")
  (ok (equal (ops-between (pair-tree) (pair-tree :constraints +pair+ :tooltip "Panels"))
             `((:set 2 :constraints ,+pair+) (:set 2 :tooltip "Panels")))))

(deftest constrained-in-a-run
  (with-run (run (view-program (lambda (model) (first (pair-tree :constraints model)))
                               +pair+))
    (ok (eq 'constrained (first (snap run '("w" "c"))))
        "the headless backend takes the class")
    (ok (equal +pair+ (snap-prop run '("w" "c") :constraints)))
    (ok (equal '("a" "b") (snap-child-keys run '("w" "c"))))
    (let ((node (first (getf (first (ui:ui-tree :run run)) :children))))
      (ok (eq :group (getf node :role)))
      (ok (eq 'constrained (getf node :class)))
      (ok (equal '("w" "c") (getf node :path)))
      (ok (equal '("a" "b")
                 (mapcar (lambda (child) (car (last (getf child :path))))
                         (getf node :children)))))
    (ok (search (format nil "~%  group [w c]~%    button \"A\" [w c a]")
                (ui:ui-tree-text (ui:ui-tree :run run)))
        "an agent reads it as a group")
    (headless:ui-ops run :clear t)
    (send-step run '((= (left "a") 4)))
    (ok (equal '((:set 2 :constraints ((= (left "a") 4)))) (headless:ui-ops run :clear t))
        "a commit that changes the constraints is one :set")
    (ok (equal '((= (left "a") 4)) (snap-prop run '("w" "c") :constraints)))))

(deftest-parametrize constrained-refusals
    ((reason thunk)
     :ids ("unknown-subject" "unkeyed-child" "string-child" "child-named-self"
           "same-text" "bad-name")
     (:subject (lambda () (pair-node :constraints '((= (left "zz") 0)))))
     (:children (lambda () (constrained (list (ui:text "B")) :key "c")))
     (:children (lambda () (constrained (list "plain") :key "c")))
     (:children (lambda () (constrained (list (ui:text "B" :key :self)) :key "c")))
     (:children (lambda () (constrained (list (ui:text "A" :key "X") (ui:text "B" :key 'x))
                                        :key "c")))
     (:name (lambda () (pair-node :constraints '((:constraint :kw (= (left "a") 0)))))))
  (ok (eq reason (refusal-reason thunk))))

(deftest constrained-passes-optimize-and-stack-refusals
  (ok (signals (setf *sink* (pair-node :constraints '((= (* (left "a") (left "b")) 1))))
               'opt:optimize-syntax-error))
  (ok (signals (setf *sink* (pair-node :gap :enormous)) 'error)
      "the stack's own checks hold"))

(deftest node-layout-reads-the-node
  (let* ((node (pair-node :constraints +pair+))
         (layout (node-layout node :width 200 :height 40
                                   :content '(("a" :natural-width 30)))))
    (ok (typep layout 'layout))
    (ok (equal '("a" "b") (layout-children layout)))
    (ok (equal +pair+ (layout-constraints layout)))
    (ok (eql 200 (layout-width layout)))
    (ok (eql 40 (layout-height layout)))
    (ok (equal '(("a" :natural-width 30)) (layout-content layout)))
    (ok (eq :size (refusal-reason (lambda () (node-layout node))))
        "a layout needs a size")
    (ok (signals (setf *sink* (node-layout (ui:stack nil) :width 1 :height 1)) 'type-error)
        "only a constrained node has a layout")))
