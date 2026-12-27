(in-package #:ui-layout/tests)

;;; Layout rules (ui-layout 0.5.0): the element, what the rules read, which
;;; constraints apply, their ids and their order, and what is refused.

;;; ---- the element ----

(deftest an-element-is-plain-data
  (let ((element (layout-rules :constraints '((a (= (width "nav") 1)))
                               :rules '((rule (:apply a) :- (:width :wide)))
                               :breakpoints '((:width (:wide 100))))))
    (testing "the keys in the contract's order, without those that are NIL"
      (ok (equal '(:rules :breakpoints ((:width (:wide 100)))
                   :rules ((rule (:apply a) :- (:width :wide)))
                   :constraints ((a (= (width "nav") 1))))
                 element)))
    (testing "written by hand it is the same thing"
      (ok (equal (flags element) (flags (copy-tree element))))))
  (testing "an answer shares nothing with its arguments"
    (let* ((sets (copy-tree '((a (= (width "nav") 1)))))
           (element (layout-rules :constraints sets)))
      (setf (third (second (first sets))) 99)
      (ok (equal '(:rules :constraints ((a (= (width "nav") 1)))) element))))
  (testing "nothing in it is an element without effect"
    (ok (equal '(:rules) (layout-rules)))
    (ok (equal '() (flags (layout-rules))))))

(deftest rules-arrange-a-layout
  (loop for (width name) in '((400 stacked) (599 stacked) (600 two) (999 two)
                              (1000 three) (1400 three))
        for layout = (responsive-layout width)
        do (testing (format nil "~D wide" width)
             (ok (eq name (arrangement layout)))
             (ok (equal (arranged width) (layout-result-rectangles (solve-layout layout))))
             (ok (equal (solved +panels+ (written-out width) width 600)
                        (layout-result-rectangles (solve-layout layout)))))))

;;; ---- what the rules read ----

(deftest classes-are-facts
  (let ((element (layout-rules
                  :breakpoints '((:width (small 10) (large 50)) (:height (:tall 80)))
                  :rules '((rule (:apply is w ?c) :- (:width ?c))
                           (rule (:apply is h ?c) :- (:height ?c)))
                  :constraints '(((is ?d ?c) (:constraint on (= (left "nav") 0)))))))
    (flet ((at (width height)
             (mapcar #'symbol-name
                     (ruled-ids (make-layout :children +panels+ :constraints (list element)
                                             :width width :height height)))))
      (ok (equal '() (at 9 79)) "below the first start there is no fact")
      (ok (equal '("ON.W.SMALL") (at 10 79)) "a start is in its class")
      (ok (equal '("ON.H.TALL" "ON.W.LARGE") (at 50 80)) "one class for each direction"))))

(deftest parts-are-facts
  (flet ((parts (&rest children)
           (mapcar #'symbol-name
                   (ruled-ids
                    (make-layout :children children :width 1 :height 1
                                 :constraints
                                 (list (layout-rules
                                        :rules '((rule (:apply is ?p) :- (:part ?p)))
                                        :constraints '(((is ?p) (:constraint p (<= 0 (width ?p)))))))))))) 
    (ok (equal '("P.7" "P.main" "P.nav" "P.SIDE") (sort (parts "nav" 'side 7 "main") #'string-lessp)))
    (ok (equal '("P.nav") (parts "nav" '(ui:text 1) '?odd))
        "a positional key and a variable's name are no facts")))

(deftest facts-of-the-program
  (let ((element (flag-rules '(rule (:apply a) :- (:mode :focus))
                             '(rule (:apply b) :- (not (:mode :focus)))
                             '(rule (:apply c) :- (busy) (:mode ?any))
                             '(rule (busy) :- (:jobs ?n) (< 3 ?n)))))
    (ok (equal '(wish-b) (flags element)))
    (ok (equal '(wish-a) (flags element :facts '((:mode :focus)))))
    (ok (equal '(wish-b wish-c) (flags element :facts '((:mode :list) (:jobs 4))))))
  (testing "facts in the element"
    (ok (equal '(wish-a)
               (flags (layout-rules :facts '((:mode :focus))
                                    :rules '((rule (:apply a) :- (:mode :focus)))
                                    :constraints '((a (:constraint wish-a (= (left "nav") 0)))))))))
  (testing "a layout answers its facts, and LAYOUT-WITH replaces them"
    (let ((layout (make-layout :children +panels+ :width 9 :height 9 :facts '((:mode :focus))
                               :constraints (list (flag-rules '(rule (:apply a) :- (:mode :focus)))))))
      (ok (equal '((:mode :focus)) (layout-facts layout)))
      (ok (equal '((:mode :focus)) (layout-facts (layout-with layout :width 10))))
      (ok (equal '(wish-a) (ruled-ids (layout-with layout :width 10))))
      (ok (equal '() (ruled-ids (layout-with layout :facts '())))))))

(deftest view-facts-are-facts
  (let* ((element (flag-rules '(rule (:apply a) :- (:view-fact "theme" :dark))
                              '(rule (:apply b) :- (:view-fact "scale" ?s) (<= 3/2 ?s))
                              '(rule (:apply c) :- (:mode :focus))))
         (path '("w" "c"))
         (facts (list (list :view-fact :display (layout-fact-name path :width) 100)
                      (list :view-fact :display (layout-fact-name path :height) 50)
                      (list :view-fact :display "theme" :dark)
                      (list :view-fact :display "scale" 1.5)
                      (list :view-fact :display "list" '(1 2))))
         (layout (view-facts-layout (list element) +panels+ path facts
                                    :facts '((:mode :focus)))))
    (ok (equal '(wish-a wish-b wish-c) (ruled-ids layout)))
    (ok (equal '((:mode :focus) (:view-fact "theme" :dark) (:view-fact "scale" 3/2))
               (layout-facts layout))
        "without ui-layout's own facts and values that are no constant")
    (ok (equal '(100 50) (list (layout-width layout) (layout-height layout))))))

;;; ---- ids and order ----

(deftest ids-of-ruled-constraints
  (let ((layout (make-layout
                 :children +panels+ :width 900 :height 10
                 :constraints
                 (list '(= (top "nav") 0)
                       (layout-rules
                        :rules '((rule (:apply least ?p 20) :- (:part ?p))
                                 (rule (:apply plain)))
                        :constraints '((plain (= (left "nav") 0)
                                        (:constraint pin (= (left "main") 5) :strength :strong)
                                        (= (left "side") 9))
                                       ((least ?part ?size)
                                        (>= (width ?part) ?size)
                                        (:constraint most (<= (width ?part) (* 2 ?size))))))
                       '(= (top "main") 0)))))
    (testing "sets in the element's order, applications in the order of their arguments"
      (ok (equal '((:constraint plain-0 (= (left "nav") 0))
                   (:constraint pin (= (left "main") 5) :strength :strong)
                   (:constraint plain-2 (= (left "side") 9))
                   (:constraint |LEAST.main.20-0| (>= (width "main") 20))
                   (:constraint |MOST.main.20| (<= (width "main") (* 2 20)))
                   (:constraint |LEAST.nav.20-0| (>= (width "nav") 20))
                   (:constraint |MOST.nav.20| (<= (width "nav") (* 2 20)))
                   (:constraint |LEAST.side.20-0| (>= (width "side") 20))
                   (:constraint |MOST.side.20| (<= (width "side") (* 2 20))))
                 (layout-ruled-constraints layout))))
    (testing "they stand at the element's place, and a bare one after it keeps its position"
      (ok (equal '(0 plain-0 pin plain-2 |LEAST.main.20-0| |MOST.main.20| |LEAST.nav.20-0|
                   |MOST.nav.20| |LEAST.side.20-0| |MOST.side.20| 2)
                 (loop for (nil id) in (getf (layout-problem layout) :constraints)
                       unless (keywordp id) collect id))))
    (testing "what is answered is fresh"
      (setf (second (first (layout-ruled-constraints layout))) 'changed)
      (ok (eq 'plain-0 (first (ruled-ids layout)))))
    (testing "LAYOUT-CONSTRAINTS answers what was given"
      (ok (= 3 (length (layout-constraints layout)))))))

(deftest a-set-with-a-name-of-common-lisp
  (ok (equal '("LIST-0")
             (mapcar #'symbol-name
                     (flags (layout-rules :rules '((rule (:apply list)))
                                          :constraints '((list (= (left "nav") 0)))))))))

(deftest what-is-excepted-never-applies
  (let ((sets '((a (= (left "nav") 0) (= (top "nav") 0) (:constraint c (= (width "nav") 1)))))
        (rules '((rule (:apply a)))))
    (ok (equal '(a-0 a-1 c) (flags (layout-rules :rules rules :constraints sets))))
    (ok (equal '(a-1) (flags (layout-rules :rules rules :constraints sets
                                           :except '(c a-0 unknown))))
        "the ids after one that is left out stay")))

(deftest elements-are-independent
  (let ((other (layout-rules :rules '((rule (:apply d) :- (busy)))
                             :constraints '((d (:constraint wish-d (= (left "nav") 0)))))))
    (ok (equal '(wish-a)
               (ruled-ids (make-layout
                           :children +panels+ :width 1 :height 1
                           :constraints (list (flag-rules '(rule (:apply a) :- (busy)) '(rule (busy)))
                                              other))))
        "a relation of one element is not seen by another")))

;;; ---- without rules ----

(deftest no-rules-no-logic
  (with-counting-logic (logic)
    (let* ((layout (workbench 800))
           (session (make-layout-session layout))
           (tree (make-tree (box "w" :children (panel-boxes) :constraints (three-columns)) 900 600)))
      (update-layout session)
      (layout-resize session 900 600)
      (update-layout session)
      (update-layout-tree tree)
      (constrained (list (ui:text "a" :key "a")) :constraints '((= (left "a") 0)))
      (ok (= 0 (logic-calls logic)))
      (ok (equal '() (layout-facts layout)))
      (ok (equal '() (layout-ruled-constraints layout))))))

;;; ---- refusals ----

(defun one-set (&rest constraints)
  `(:rules :rules ((rule (:apply a))) :constraints ((a ,@constraints))))

(defun breakpoints (&rest entries)
  (list :rules :breakpoints entries))

(defun with-rule (rule &rest options)
  `(:rules :rules (,rule) :constraints ((a (= (left "nav") 0)) ((b ?p) (= (left ?p) 0))) ,@options))

(deftest-parametrize rules-refusals
    ((reason element)
     :ids ("odd" "unknown-key" "key-twice" "no-list"
           "direction" "direction-twice" "no-class" "class-twice" "descending" "negative-start"
           "negative-margin" "class-is-variable"
           "open-fact" "class-as-fact" "part-as-fact" "apply-as-fact"
           "rule-no-list" "next-rule" "width-as-head" "part-as-head" "view-fact-as-head"
           "class-not-there" "class-not-there-negated"
           "set-no-name" "set-twice" "parameter-no-variable" "parameter-twice" "free-variable"
           "apply-unknown" "apply-variable" "apply-nothing" "apply-too-many" "apply-too-few"
           "set-form" "set-name" "set-attribute" "nested")
     (:rules '(:rules :rules))
     (:rules '(:rules :sets ()))
     (:rules '(:rules :facts () :facts ()))
     (:rules '(:rules :facts 5))
     (:breakpoints (breakpoints '(:depth (:deep 1))))
     (:breakpoints (breakpoints '(:width (:a 1)) '(:width (:b 2))))
     (:breakpoints (breakpoints '(:width)))
     (:breakpoints (breakpoints '(:width (:a 1) (:a 2))))
     (:breakpoints (breakpoints '(:width (:a 2) (:b 2))))
     (:breakpoints (breakpoints '(:width (:a -1))))
     (:breakpoints (breakpoints '(:width (:a 1 -1))))
     (:breakpoints (breakpoints '(:width (?a 1))))
     (:facts '(:rules :facts ((:mode ?m))))
     (:facts '(:rules :facts ((:width :wide))))
     (:facts '(:rules :facts ((:part "nav"))))
     (:facts '(:rules :facts ((:apply a))))
     (:rule '(:rules :rules (5)))
     (:rule (with-rule '(rule (next (:apply a)))))
     (:rule (with-rule '(rule (:width :wide) :- (:apply a))))
     (:rule (with-rule '(rule (:part "zz"))))
     (:rule (with-rule '(rule (:view-fact "x" 1))))
     (:rule (with-rule '(rule (:apply a) :- (:width :wide)) :breakpoints '((:width (:wyde 1)))))
     (:rule (with-rule '(rule (:apply a) :- (not (:height :tall)))))
     (:set '(:rules :constraints (("a" (= (left "nav") 0)))))
     (:set '(:rules :constraints ((a) ((a ?p)))))
     (:set '(:rules :constraints (((a p) (= (left "nav") 0)))))
     (:set '(:rules :constraints (((a ?p ?p) (= (left ?p) 0)))))
     (:set '(:rules :constraints (((a ?p) (= (left ?q) 0)))))
     (:set (with-rule '(rule (:apply c))))
     (:set (with-rule '(rule (:apply ?s) :- (:part ?s))))
     (:set (with-rule '(rule (:apply))))
     (:set (with-rule '(rule (:apply a 1))))
     (:set (with-rule '(rule (:apply b))))
     (:form (one-set 5))
     (:name (one-set '(:constraint :kw (= (left "nav") 0))))
     (:attribute (one-set '(= (left "nav" "main") 0)))
     (:form (one-set '(:rules))))
  (testing "written by hand, in a layout, a box and a node"
    (ok (eq reason (refusal-reason (lambda () (make-layout :children +panels+ :width 1 :height 1
                                                           :constraints (list element))))))
    (ok (eq reason (refusal-reason (lambda () (box "w" :children (panel-boxes)
                                                       :constraints (list element))))))
    (ok (eq reason (refusal-reason (lambda ()
                                     (constrained (list (ui:text "a" :key "nav")
                                                        (ui:text "b" :key "main"))
                                                  :constraints (list element))))))))

(deftest layout-rules-checks-at-once
  (flet ((reason (&rest arguments)
           (refusal-reason (lambda () (apply #'layout-rules arguments)))))
    (ok (eq :rules (reason :rules 5)))
    (ok (eq :breakpoints (reason :breakpoints '((:depth (:deep 1))))))
    (ok (eq :facts (reason :facts '((:width :wide)))))
    (ok (eq :rule (reason :rules '((rule (:width :wide))))))
    (ok (eq :set (reason :rules '((rule (:apply a))))))
    (ok (eq :attribute (reason :constraints '((a (= (left "nav" "main") 0))))))))

(deftest logic-conditions-pass
  (ok (signals (layout-rules :rules '((rule (busy) :- (not (busy)))))
               'logic:logic-unstratifiable)
      "a relation that depends on its own negation")
  (ok (signals (layout-rules :rules '((rule (:apply a) :- (not (b)))
                                      (rule (b) :- (c))
                                      (rule (c) :- (not (b))))
                             :constraints '((a (= (left "nav") 0))))
               'logic:logic-unstratifiable)
      "through another one")
  (ok (signals (layout-rules :rules '((rule (b ?x) :- (c)))) 'logic:logic-unsafe-rule))
  (ok (signals (layout-rules :rules '((rule))) 'logic:logic-syntax-error)))

(deftest facts-of-a-layout-are-checked
  (dolist (facts '(5 ((:mode ?m)) ((:width :wide)) ((:height :tall)) ((:part "nav")) ((:apply a))))
    (ok (eq :facts (refusal-reason (lambda ()
                                     (make-layout :children +panels+ :width 1 :height 1
                                                  :facts facts)))))
    (ok (eq :facts (refusal-reason (lambda ()
                                     (make-layout-tree (leaf "a" 1 1) :facts facts)))))))

(deftest a-subject-is-refused-when-its-set-applies
  (let ((element (layout-rules :breakpoints '((:width (:wide 100)))
                               :rules '((rule (:apply a) :- (:width :wide)))
                               :constraints '((a (= (left "zz") 0))))))
    (flet ((at (width)
             (refusal-reason (lambda () (make-layout :children +panels+ :width width :height 1
                                                     :constraints (list element))))))
      (ok (eq :none (at 99)))
      (ok (eq :subject (at 100))))
    (testing "a box and a node have no size yet"
      (let ((element (layout-rules :rules '((rule (:apply a)))
                                   :constraints '((a (= (left "zz") 0))))))
        (ok (eq :none (refusal-reason (lambda () (box "w" :children (panel-boxes)
                                                          :constraints (list element))))))
        (ok (eq :none (refusal-reason (lambda ()
                                        (constrained (list (ui:text "a" :key "a"))
                                                     :constraints (list element))))))))))

(deftest one-id-twice-is-refused
  (flet ((reason (&rest constraints)
           (refusal-reason (lambda () (make-layout :children +panels+ :width 1 :height 1
                                                   :constraints constraints)))))
    (testing "at once, although neither set applies"
      (ok (eq :name (reason '(:rules :constraints ((a (:constraint n (= (left "nav") 0)))
                                                   (b (:constraint n (= (left "nav") 1))))))))
      (ok (eq :name (reason '(:constraint n (= (left "nav") 0))
                            '(:rules :constraints ((a (:constraint n (= (left "nav") 1)))))))))
    (testing "when both apply, with parameters"
      (ok (eq :name (reason '(:rules :rules ((rule (:apply a 1)) (rule (:apply b 1)))
                              :constraints (((a ?x) (:constraint n (= (left "nav") ?x)))
                                            ((b ?x) (:constraint n (= (top "nav") ?x)))))))))
    (ok (eq :none (reason '(:rules :rules ((rule (:apply a 1)) (rule (:apply a 2)))
                            :constraints (((a ?x) (:constraint n (<= 0 (* ?x (left "nav"))))))))))))

(deftest a-natural-size-has-no-class
  (let ((element (layout-rules :breakpoints '((:width (:wide 100))))))
    (flet ((reason (width height)
             (refusal-reason (lambda () (make-layout :children +panels+ :width width :height height
                                                     :constraints (list element))))))
      (ok (eq :natural (reason :natural 1)))
      (ok (eq :none (reason 1 :natural)) "the other direction may be natural"))))

;;; ---- in a node, headless ----

(deftest a-node-carries-its-rules
  (let ((node (constrained (loop for key in +panels+ collect (ui:text key :key key))
                           :key "c" :constraints (list (responsive)))))
    (ok (eq 'two (arrangement (node-layout node :width 800 :height 600))))
    (ok (equal '(wish-a)
               (ruled-ids
                (node-layout (constrained (list (ui:text "n" :key "nav"))
                                          :constraints (list (flag-rules
                                                              '(rule (:apply a) :- (:mode :focus)))))
                             :width 1 :height 1 :facts '((:mode :focus)))))))
  (with-run (run (view-program
                  (lambda (model)
                    (declare (ignore model))
                    (list (ui:window
                           (list (constrained (loop for key in +panels+
                                                    collect (ui:text key :key key))
                                              :key "c" :constraints (list (responsive))))
                           :key "w")))))
    (dolist (width '(500 800 1100))
      (set-facts run '("w" "c") :width width :height 600)
      (ok (equal (loop for (key . rectangle) in (arranged width)
                       collect (cons (list "w" "c" key) rectangle))
                 (lh:headless-rectangles run))))))
