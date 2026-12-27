(in-package #:ui-layout/tests)

;;; Layout rules (ui-layout 0.5.0): why a constraint applies, why one does not,
;;; and the rules in the report of an infeasible layout.

(defun why-layout (&rest facts)
  (make-layout :children '("nav" "main") :width 700 :height 100 :facts facts
               :constraints
               (list '(= (left "nav") 0)
                     '(:constraint named (= (top "nav") 0))
                     (layout-rules
                      :breakpoints '((:width (:medium 600) (:wide 1000)))
                      :rules '((rule (:apply two) :- (:width :medium) (roomy))
                               (rule (:apply three) :- (:width :wide))
                               (rule (:apply least ?p 20) :- (:part ?p) (not (:closed ?p)))
                               (rule (roomy) :- (not (:mode :focus)) (:mode ?m)))
                      :constraints '((two (= (width "nav") 200) (= (left "main") 200))
                                     (three (= (width "nav") 300))
                                     ((least ?p ?w) (>= (width ?p) ?w)))
                      :except '(two-1)))))

(deftest why-a-constraint-applies
  (let ((layout (why-layout '(:mode :list))))
    (testing "by a rule that rests on another one"
      (ok (equal '(:id two-0 :status :applies :set (two)
                   :rules ((rule (:apply two) :- (:width :medium) (roomy))
                           (rule (roomy) :- (not (:mode :focus)) (:mode ?m)))
                   :facts ((:mode :list) (:width :medium))
                   :absent ((:mode :focus)))
                 (layout-why layout 'two-0))))
    (testing "with parameters, by its id and by its set"
      (let ((why '(:status :applies :set (least "nav" 20)
                   :rules ((rule (:apply least ?p 20) :- (:part ?p) (not (:closed ?p))))
                   :facts ((:part "nav"))
                   :absent ((:closed "nav")))))
        (ok (equal (list* :id '|LEAST.nav.20-0| why) (layout-why layout '|LEAST.nav.20-0|)))
        (ok (equal (list* :id '(:apply least "nav" 20) why)
                   (layout-why layout '(:apply least "nav" 20))))))
    (testing "what is stated and what is excepted"
      (ok (equal '(:id 0 :status :stated) (layout-why layout 0)))
      (ok (equal '(:id named :status :stated) (layout-why layout 'named)))
      (ok (equal '(:id two-1 :status :excepted :set (two)) (layout-why layout 'two-1))))
    (testing "what is not there"
      (dolist (what '(2 zz (:apply zz) (:apply two 1) (two) "two-0"))
        (ok (eq :name (refusal-reason (lambda () (layout-why layout what)))))))
    (testing "the answer is fresh"
      (setf (first (second (getf (layout-why layout 'two-0) :rules))) 'changed)
      (ok (eq 'rule (first (second (getf (layout-why layout 'two-0) :rules))))))))

(deftest why-a-constraint-does-not-apply
  (let ((layout (why-layout '(:mode :list) '(:closed "main"))))
    (ok (equal '(:id three-0 :status :absent :set (three)
                 :reasons (((rule (:apply three) :- (:width :wide)) (:width :wide))))
               (layout-why layout 'three-0)))
    (let ((why (layout-why layout '(:apply least "main" 20))))
      (ok (eq :absent (getf why :status)))
      (ok (equal '(least "main" 20) (getf why :set)))
      (ok (equal '((rule (:apply least ?p 20) :- (:part ?p) (not (:closed ?p)))
                   (not (:closed "main")))
                 (first (getf why :reasons)))))))

(deftest why-as-text
  (let ((layout (why-layout '(:mode :list))))
    (ok (equal (newline-lines "two-0 applies"
                              "  rule: (rule (:apply two) :- (:width :medium) (roomy))"
                              "  rule: (rule (roomy) :- (not (:mode :focus)) (:mode ?m))"
                              "  fact: (:mode :list)"
                              "  fact: (:width :medium)"
                              "  absent: (:mode :focus)")
               (layout-why-text layout 'two-0)))
    (ok (equal (newline-lines "three-0 does not apply"
                              "  rule: (rule (:apply three) :- (:width :wide))"
                              "  fails at: (:width :wide)")
               (layout-why-text layout 'three-0)))
    (ok (equal "named is stated in the layout" (layout-why-text layout 'named)))
    (ok (equal "two-1 is excepted" (layout-why-text layout 'two-1)))))

(deftest an-infeasible-layout-names-its-rules
  (let ((report (infeasible-report
                 (lambda ()
                   (solve-layout
                    (make-layout :children '("a") :width 700 :height 10
                                 :constraints
                                 (list (layout-rules
                                        :breakpoints '((:width (:medium 600)))
                                        :rules '((rule (:apply big) :- (:width :medium)))
                                        :constraints '((big (>= (width :self) 800)))))))))))
    (ok (equal '((:id :container-width :kind :container :constraint (= (width :self) 700)
                  :mentions ((width :self)))
                 (:id big-0 :kind :constraint :constraint (>= (width :self) 800)
                  :mentions ((width :self))
                  :set (big) :rules ((rule (:apply big) :- (:width :medium)))
                  :facts ((:width :medium)) :absent ()))
               (layout-report-core report)))
    (ok (equal (newline-lines "infeasible layout: 2 constraints cannot hold together"
                              "  :container-width: (= (width :self) 700)"
                              "  big-0: (>= (width :self) 800)"
                              "    rule: (rule (:apply big) :- (:width :medium))"
                              "    fact: (:width :medium)")
               (layout-report-text report)))))
