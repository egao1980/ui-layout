(in-package #:ui-layout/tests)

;;; Layout rules (ui-layout 0.5.0) in a session: a crossing changes the rows
;;; that differ, a move within a class none but the size.

(defun shared-rules ()
  "SHARED applies always; NARROW below 500, BROAD from there, one constraint each."
  (layout-rules :breakpoints '((:width (:broad 500 0)))
                :rules '((rule (:apply shared))
                         (rule (:apply narrow) :- (not (:width :broad)))
                         (rule (:apply broad) :- (:width :broad)))
                :constraints `((shared ,@(row +panels+ :within :self)
                                       (= (width "nav") (width "side"))
                                       ,@(full-height +panels+))
                               (narrow (= (width "nav") 50))
                               (broad (= (width "nav") 200)))))

(defun shared-session (width &rest options)
  (let ((session (apply #'make-layout-session
                        (make-layout :children +panels+ :width width :height 10
                                     :constraints (list (shared-rules)))
                        options)))
    (update-layout session)
    session))

(deftest a-crossing-changes-the-rows-that-differ
  (let ((session (shared-session 400)))
    (testing "within the class only the width"
      (ok (equal (row-changes '(:container-width) '(:container-width))
                 (changed-rows (lambda () (layout-resize session 499 10))))))
    (testing "across it one constraint for one, beside the width"
      (ok (equal (row-changes '(:container-width narrow-0) '(:container-width broad-0))
                 (changed-rows (lambda () (layout-resize session 500 10))))))
    (testing "and the delta is what moved"
      (update-layout session)
      (ok (equal '(("nav" 0 0 200 10) ("main" 200 0 100 10) ("side" 300 0 200 10))
                 (layout-session-rectangles session))))
    (testing "back again"
      (ok (equal (row-changes '(:container-width broad-0) '(:container-width narrow-0))
                 (changed-rows (lambda () (layout-resize session 499 10)))))
      (update-layout session)
      (ok (equal '("nav" 0 0 50 10) (first (layout-session-rectangles session)))))))

(deftest a-move-within-a-class-asks-no-rule
  (with-counting-logic (logic)
    (let ((session (shared-session 400)))
      (ok (plusp (logic-calls logic)))
      (ok (= 0 (logic-calls-during
                logic (lambda ()
                        (loop for width from 401 to 450
                              do (layout-resize session width 10)
                                 (update-layout session))))))
      (ok (plusp (logic-calls-during
                  logic (lambda () (layout-resize session 500 10))))
          "a crossing asks them"))))

(deftest a-session-with-rules-has-what-a-fresh-one-has
  (let ((session (make-layout-session (responsive-layout 700))))
    (dolist (width '(700 1200 500 599 600 1000 999 300))
      (layout-resize session width 600)
      (update-layout session)
      (ok (equal (arranged width) (layout-session-rectangles session))))))

(deftest facts-change-by-following
  (let ((session (make-layout-session
                  (make-layout :children '("a") :width 100 :height 10
                               :constraints
                               (list '(= (left "a") 0) '(= (top "a") 0) '(= (height "a") 1)
                                     (layout-rules
                                      :rules '((rule (:apply small) :- (:mode :list))
                                               (rule (:apply large) :- (not (:mode :list))))
                                      :constraints '((small (= (width "a") 10))
                                                     (large (= (width "a") 90)))))))))
    (update-layout session)
    (ok (equal '(("a" 0 0 90 1)) (layout-session-rectangles session)))
    (ok (equal (row-changes '(large-0) '(small-0))
               (changed-rows
                (lambda ()
                  (layout-session-follow
                   session (layout-with (layout-session-layout session)
                                        :facts '((:mode :list))))))))
    (ok (equal '(("a" (0 0 90 1) (0 0 10 1))) (update-layout session)))))

(deftest a-refused-change-leaves-the-session
  (let* ((element (layout-rules :breakpoints '((:width (:wide 100 0)))
                                :rules '((rule (:apply a) :- (:width :wide)))
                                :constraints '((a (= (left "zz") 0)))))
         (layout (make-layout :children '("a") :width 50 :height 10
                              :constraints (list '(= (left "a") 0) '(= (top "a") 0)
                                                 '(= (height "a") 1) '(= (width "a") (width :self))
                                                 element)))
         (session (make-layout-session layout)))
    (update-layout session)
    (ok (equal '()
               (changed-rows
                (lambda ()
                  (ok (eq :subject (refusal-reason
                                    (lambda () (layout-resize session 100 10)))))))))
    (ok (eql 50 (layout-width (layout-session-layout session))))
    (layout-resize session 60 10)
    (update-layout session)
    (ok (equal '(("a" 0 0 60 1)) (layout-session-rectangles session)))))

(deftest stated-constraints-beside-rules
  (let ((session (shared-session 400)))
    (ok (eq 'wish (layout-add-constraint
                   session '(:constraint wish (= (width "nav") 5) :strength :weak))))
    (ok (eq :name (refusal-reason (lambda ()
                                    (layout-add-constraint
                                     session '(:constraint broad-0 (= (width "nav") 5))))))
        "the id of a set that does not apply is in use too")
    (ok (eq :name (refusal-reason (lambda () (layout-remove-constraint session 'narrow-0))))
        "what the rules gave is not removed by name")
    (ok (eq t (layout-remove-constraint session 'wish)))))

(deftest an-infeasible-session-goes-on-without-a-ruled-constraint
  (let ((session (make-layout-session
                  (make-layout :children '("a") :width 50 :height 10
                               :constraints
                               (list '(= (left "a") 0) '(= (top "a") 0) '(= (height "a") 1)
                                     '(:constraint fits (<= (width "a") (width :self)))
                                     (layout-rules
                                      :breakpoints '((:width (:wide 100 0)))
                                      :rules '((rule (:apply big) :- (:width :wide)))
                                      :constraints '((big (>= (width "a") 500)
                                                          (= (width "a") (width :self))))))))))
    (update-layout session)
    (layout-resize session 200 10)
    (testing "CONTINUE keeps the last rectangles"
      (let ((before (layout-session-rectangles session)))
        (call-continuing (lambda () (update-layout session)))
        (ok (eq :infeasible (layout-session-status session)))
        (ok (equal before (layout-session-rectangles session)))))
    (testing "REMOVE-CONSTRAINTS excepts it"
      (call-removing '(big-0) (lambda () (update-layout session)))
      (ok (equal '(("a" 0 0 200 1)) (layout-session-rectangles session)))
      (ok (equal '(big-1) (ruled-ids (layout-session-layout session))))
      (ok (equal '(big-0) (getf (rest (fifth (layout-constraints
                                              (layout-session-layout session))))
                                :except))))
    (testing "and it stays out in every class"
      (layout-resize session 50 10)
      (update-layout session)
      (layout-resize session 300 10)
      (ok (equal '(big-1) (ruled-ids (layout-session-layout session)))))))

(deftest solve-layout-removes-ruled-constraints-too
  (let ((layout (make-layout :children '("a") :width 50 :height 10
                             :constraints
                             (list '(<= (width "a") (width :self))
                                   (layout-rules :rules '((rule (:apply least ?p 60) :- (:part ?p)))
                                                 :constraints '(((least ?p ?w)
                                                                 (>= (width ?p) ?w))))))))
    (multiple-value-bind (values count)
        (call-removing (list (first (ruled-ids layout))) (lambda () (solve-layout layout)))
      (ok (= 1 count))
      (ok (eq :optimal (layout-result-status (first values)))))))
