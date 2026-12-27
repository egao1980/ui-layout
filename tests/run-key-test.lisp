(in-package #:ui-layout/tests)

;;; A run key is a child key as any other (ui-layout#13): in constraints, in
;;; the names of facts, in a box's path and in a set with parameters.

(defparameter +a+ (ui:run-key "a"))

(deftest run-keys-are-subjects
  (ok (equal `((,+a+ 0 0 30 10) ("b" 34 0 66 10))
             (solved (list +a+ "b")
                     (append (row (list +a+ "b") :gap 4 :within :self)
                             (align 'top (list :self +a+ "b"))
                             (list `(= (width ,+a+) 30)))
                     100 10
                     `(,+a+ :natural-height 10) '("b" :natural-height 10)))))

(deftest-parametrize run-keys-have-a-text
    ((name text) :ids ("string" "symbol" "integer" "ratio")
     ("a" "@a.left") ('nav "@NAV.left") (7 "@7.left") (1/2 "@1/2.left"))
  (ok (equal text (symbol-name (layout-variable 'left (ui:run-key name))))))

(deftest-parametrize not-run-keys
    ((children) :ids ("list" "two-names" "no-name" "dotted" "twice" "same-text")
     ('((:run-key ("a")))) ('((:run-key "a" 1))) ('((:run-key))) ('((:run-key . "a")))
     ('((:run-key "a") (:run-key "a"))) ('((:run-key "a") "@a")))
  (ok (make-layout :children (list +a+) :width 1 :height 1))
  (ok (eq :children (refusal-reason
                     (lambda () (make-layout :children children :width 1 :height 1))))))

(deftest a-report-names-a-run-key
  (ok (equal (newline-lines "infeasible layout: 2 constraints cannot hold together"
                            "  big: (>= (width (:run-key \"a\")) 30)"
                            "  small: (<= (width (:run-key \"a\")) 20)")
             (layout-report-text
              (check-layout
               (make-layout :children (list +a+) :width 100 :height 10
                            :constraints `((:constraint big (>= (width ,+a+) 30))
                                           (:constraint small (<= (width ,+a+) 20)))))))))

(deftest a-box-with-a-run-key
  (let ((tree (make-layout-tree
               (box "w" :constraints (stack-constraints (list +a+) :padding 5)
                        :children (list (box +a+ :content '(:natural-width 20
                                                            :natural-height 10))))
               :width 100 :height 100)))
    (update-layout-tree tree)
    (ok (equal '(5 5 90 10) (layout-tree-rectangle tree (list "w" +a+))))))

(deftest a-rule-gives-the-name-of-a-run-key
  ;; no (:part KEY) for it, as for a positional key: a list is no constant
  (let ((layout (make-layout
                 :children (list +a+ "b") :width 100 :height 10
                 :facts '((:shown "a"))
                 :constraints
                 (list (layout-rules
                        :rules '((rule (:apply least ?p 40) :- (:shown ?p))
                                 (rule (:apply part ?p) :- (:part ?p)))
                        :constraints '(((least ?p ?w) (= (width (:run-key ?p)) ?w))
                                       ((part ?p) (= (width ?p) 7))))))))
    (ok (equal '((40 "a") (7 "b"))
               (loop for (key nil nil width) in (layout-result-rectangles (solve-layout layout))
                     collect (list width (if (consp key) (second key) key)))))))

;;; ---- in a run ----

(defun moving-view (model)
  "MODEL: where the editor is, :CONSTRAINED or :STACK."
  (flet ((editor-when (place)
           (when (eq place model)
             (list (ui:text-input "editor" :value "typed" :key +a+)))))
    (ui:window (list (constrained (editor-when :constrained) :key "c"
                                                             :constraints (when (eq model :constrained)
                                                                            `((= (left ,+a+) 5) (= (top ,+a+) 0)
                                                                              (= (width ,+a+) 50) (= (height ,+a+) 20))))
                     (ui:stack (editor-when :stack) :key "s"))
               :title "W" :key "w")))

(deftest an-editor-moves-into-a-constrained-container-and-stays-itself
  (with-run (run (view-program #'moving-view :stack))
    (let ((handle (ui:ui-handle run (list "w" "s" +a+))))
      (ok handle)
      (send-step run :constrained)
      (ok (eql handle (ui:ui-handle run (list "w" "c" +a+))) "moved, not built again")
      (set-facts run '("w" "c") :width 100 :height 100)
      (set-facts run (list "w" "c" +a+) :min-width 10)
      (ok (equal `((,+a+ :min-width 10))
                 (layout-content (lh:headless-layout run '("w" "c")))))
      (ok (equal `((,(list "w" "c" +a+) 5 0 50 20)) (lh:headless-rectangles run)))
      (send-step run :stack)
      (ok (eql handle (ui:ui-handle run (list "w" "s" +a+))))
      (ok (null (lh:headless-rectangles run))))))

(deftest a-fact-names-a-run-key
  (ok (equal "layout:w/c/@a:min-width" (layout-fact-name (list "w" "c" +a+) :min-width))))
