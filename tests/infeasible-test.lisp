(in-package #:ui-layout/tests)

;;; Slice UY, contract tests: an impossible layout is reported, not guessed.
;;; The report as data and as text, the condition and each restart. Brief: "UY
;;; contract" (The report, Conditions and restarts).

(deftest check-layout-answers-nil-or-the-report
  (ok (null (check-layout (cramped 700))) "feasible: NIL")
  (ok (null (check-layout (workbench 416))))
  (let ((report (check-layout (cramped 500))))
    (ok (typep report 'layout-report))
    (ok (equal '(:container-width main-min nav-fixed 2) (layout-report-ids report)))))

(deftest the-report-as-data
  (let* ((layout (cramped 500))
         (report (check-layout layout)))
    (ok (eq layout (layout-report-layout report)))
    (ok (equal (layout-report-core report)
               '((:id :container-width :kind :container
                  :constraint (= (width :self) 500)
                  :mentions ((width :self)))
                 (:id main-min :kind :constraint
                  :constraint (>= (width "main") 400)
                  :mentions ((width "main")))
                 (:id nav-fixed :kind :constraint
                  :constraint (= (width "nav") 240)
                  :mentions ((width "nav")))
                 (:id 2 :kind :constraint
                  :constraint (<= (+ (width "nav") (width "main")) (width :self))
                  :mentions ((width "nav") (width "main") (width :self)))))
        "one entry per constraint of the core, in the order of the problem")))

(deftest the-report-as-text
  (ok (string= (layout-report-text (check-layout (cramped 500)))
               (newline-lines
                "infeasible layout: 4 constraints cannot hold together"
                "  :container-width: (= (width :self) 500)"
                "  main-min: (>= (width \"main\") 400)"
                "  nav-fixed: (= (width \"nav\") 240)"
                "  2: (<= (+ (width \"nav\") (width \"main\")) (width :self))"))))

;;; Cores with the other kinds of rows.
(deftest-parametrize report-kinds
    ((layout core text)
     :ids ("bound" "content" "container-height" "one-row" "mentions-shorthand")
     ;; a width is never negative: the bound of the variable is in the core
     ((make-layout :children '("a") :width 100 :height 100
                   :constraints '((:constraint negative (= (width "a") -5))))
      `((:id negative :kind :constraint :constraint (= (width "a") -5)
         :mentions ((width "a")))
        (:id (:lower ,(v 'width "a")) :kind :bound :constraint (>= (width "a") 0)
         :mentions ((width "a"))))
      (newline-lines "infeasible layout: 2 constraints cannot hold together"
                     "  negative: (= (width \"a\") -5)"
                     "  (:lower a.width): (>= (width \"a\") 0)"))
     ((make-layout :children '("a") :width 100 :height 100
                   :constraints '((= (width "a") 60))
                   :content '(("a" :min-width 80 :max-height 3/2)))
      `((:id 0 :kind :constraint :constraint (= (width "a") 60)
         :mentions ((width "a")))
        (:id ,(layout-content-id :min-width "a") :kind :content
         :constraint (>= (width "a") 80) :mentions ((width "a"))))
      (newline-lines "infeasible layout: 2 constraints cannot hold together"
                     "  0: (= (width \"a\") 60)"
                     "  a.min-width: (>= (width \"a\") 80)"))
     ((make-layout :children '(tall) :width 100 :height 50
                   :constraints '((:constraint fits (<= (height tall) (height :self))))
                   :content '((tall :min-height 60)))
      `((:id :container-height :kind :container :constraint (= (height :self) 50)
         :mentions ((height :self)))
        (:id fits :kind :constraint :constraint (<= (height tall) (height :self))
         :mentions ((height tall) (height :self)))
        (:id ,(layout-content-id :min-height 'tall) :kind :content
         :constraint (>= (height tall) 60) :mentions ((height tall))))
      (newline-lines "infeasible layout: 3 constraints cannot hold together"
                     "  :container-height: (= (height :self) 50)"
                     "  fits: (<= (height tall) (height :self))"
                     "  tall.min-height: (>= (height tall) 60)"))
     ((make-layout :children '("a") :width 100 :height 100
                   :constraints '((:constraint never (= 1 2))))
      '((:id never :kind :constraint :constraint (= 1 2) :mentions ()))
      (newline-lines "infeasible layout: 1 constraint cannot hold together"
                     "  never: (= 1 2)"))
     ;; a shorthand is named as written; the attribute is ui-layout's symbol
     ;; whatever package the constraint was written in
     ((make-layout :children '("a") :width 100 :height 100
                   :constraints '((= (cl-user::left "a") 10)
                                  (= (cl-user::right "a") 5)))
      `((:id 0 :kind :constraint :constraint (= (cl-user::left "a") 10)
         :mentions ((left "a")))
        (:id 1 :kind :constraint :constraint (= (cl-user::right "a") 5)
         :mentions ((right "a")))
        (:id (:lower ,(v 'width "a")) :kind :bound
         :constraint (>= (width "a") 0) :mentions ((width "a"))))
      (newline-lines "infeasible layout: 3 constraints cannot hold together"
                     "  0: (= (left \"a\") 10)"
                     "  1: (= (right \"a\") 5)"
                     "  (:lower a.width): (>= (width \"a\") 0)")))
  (let ((report (check-layout layout)))
    (ok (equal core (layout-report-core report)))
    (ok (equal (mapcar (lambda (entry) (getf entry :id)) core)
               (layout-report-ids report)))
    (ok (string= text (layout-report-text report)))))

(deftest solve-layout-signals-layout-infeasible
  (ok (signals (setf *sink* (solve-layout (cramped 500))) 'layout-infeasible))
  (ok (signals (setf *sink* (solve-layout (cramped 500))) 'layout-error))
  (let ((condition (handler-case (solve-layout (cramped 500))
                     (layout-infeasible (c) c))))
    (ok (equal '(:container-width main-min nav-fixed 2)
               (layout-report-ids (layout-infeasible-report condition))))
    (ok (string= (princ-to-string condition)
                 (layout-report-text (layout-infeasible-report condition)))
        "the condition's report is the text an agent gets")))

(deftest the-restarts-on-offer
  (let ((names nil))
    (handler-case
        (handler-bind ((layout-infeasible
                         (lambda (c)
                           (setf names (list (and (find-restart 'continue c) t)
                                             (and (find-restart 'use-value c) t)
                                             (and (find-restart 'remove-constraints c) t))))))
          (solve-layout (cramped 500)))
      (layout-infeasible () nil))
    (ok (equal '(t t t) names) "CONTINUE, USE-VALUE and REMOVE-CONSTRAINTS")))

(deftest continue-returns-the-infeasible-result
  (multiple-value-bind (values reports)
      (call-continuing (lambda () (solve-layout (cramped 500))))
    (let ((result (first values)))
      (ok (= 1 (length reports)))
      (ok (typep result 'layout-result))
      (ok (eq :infeasible (layout-result-status result)))
      (ok (null (layout-result-rectangles result)) "no rectangle is guessed")
      (ok (null (layout-result-rectangle result "nav")))
      (ok (eq (first reports) (layout-result-report result)))
      (ok (null (layout-result-judgement result)))
      (ok (not (layout-result-accepted-p result))))))

(deftest use-value-solves-another-layout
  ;; 700 wide: nav 240 (fixed), main at most 460 and wishing to reach 700
  (let* ((wider (cramped 700))
         (result (handler-bind ((layout-infeasible (lambda (c) (use-value wider c))))
                   (solve-layout (cramped 500)))))
    (ok (eq :optimal (layout-result-status result)))
    (ok (eq wider (layout-result-layout result)))
    (ok (equal '(("nav" 0 0 240 300) ("main" 240 0 460 300))
               (layout-result-rectangles result)))))

(deftest-parametrize remove-constraints-solves-without-them
    ((names rectangles remaining)
     :ids ("by-name" "by-position" "unknown-ignored")
     ;; without NAV-FIXED: main 400, nav takes the 100 left (its weak wish is 240)
     ('(nav-fixed) '(("nav" 0 0 100 300) ("main" 100 0 400 300)) 10)
     ;; without the constraint at position 2 nothing ties the two to the width:
     ;; nav 240, main 400 (its weak wish to reach 500 gives way)
     ('(2) '(("nav" 0 0 240 300) ("main" 240 0 400 300)) 10)
     ;; a name the layout does not have, and a row that is not a constraint of
     ;; the layout, are ignored
     ('(nobody nav-fixed :container-width) '(("nav" 0 0 100 300) ("main" 100 0 400 300)) 10))
  (multiple-value-bind (values count)
      (call-removing names (lambda () (solve-layout (cramped 500))))
    (let ((result (first values)))
      (ok (= 1 count))
      (ok (eq :optimal (layout-result-status result)))
      (ok (equal rectangles (layout-result-rectangles result)))
      (ok (= remaining (length (layout-constraints (layout-result-layout result))))
          "the result's layout is the one that was solved"))))

(deftest remove-constraints-that-do-not-help-signals-again
  (multiple-value-bind (values count)
      (handler-case (call-removing '(main-fill) (lambda () (solve-layout (cramped 500))))
        (layout-infeasible () (values nil :signalled-again)))
    (declare (ignore values))
    (ok (eq :signalled-again count))))
