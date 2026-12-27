(in-package #:ui-layout/tests)

;;; Layout rules (ui-layout 0.5.0): an agent reads the rules as data, and
;;; changes them only when the program takes the change and the access rules
;;; permit it.

(defclass panes-program (test-program) ()
  (:documentation "The model is the constraints of the node (\"w\" \"c\")."))

(defclass open-program (panes-program) ()
  (:documentation "One that takes changes from an agent."))

(defmethod layout-change-message ((program open-program) key-path constraints)
  (when (equal key-path '("w" "c"))
    constraints))

(defun panes-view (&rest options)
  (lambda (constraints)
    (list (ui:window (list (apply #'constrained
                                  (loop for key in +panels+ collect (ui:text key :key key))
                                  :key "c" :constraints constraints options)
                           (ui:text "no layout" :key "t"))
                     :key "w"))))

(defun call-with-panes (function class &key (access :act) (view (panes-view)))
  (let ((run (headless:make-headless-ui
              (make-instance class :view view :model (list (responsive)))
              :agent-access access
              :name (format nil "ui-layout-panes-~D" (incf *run-counter*)))))
    (unwind-protect (funcall function run)
      (ui:ui-stop run))))

(defun shown-constraints (run)
  (snap-prop run '("w" "c") :constraints))

(defun not-actionable-reason (thunk)
  (handler-case (progn (funcall thunk) :none)
    (ui:ui-not-actionable (c) (ui:ui-error-reason c))))

(defparameter +other-rules+
  '((:rules :rules ((rule (:apply a) :- (:part "nav")))
     :constraints ((a (= (width "nav") 50))))))

(deftest an-agent-reads-the-rules-as-data
  (call-with-panes
   (lambda (run)
     (let ((constraints (getf (ui:ui-node-props '("w" "c") :run run) :constraints)))
       (ok (equal (list (responsive)) constraints))
       (testing "and can work with them"
         (ok (eq 'three (arrangement (make-layout :children +panels+ :width 1200 :height 600
                                                  :constraints constraints)))))))
   'panes-program :access :read))

(deftest an-agent-changes-the-rules
  (call-with-panes
   (lambda (run)
     (ok (eq t (agent-change-constraints '("w" "c") +other-rules+ :run run)))
     (headless:ui-step run)
     (ok (equal +other-rules+ (shown-constraints run))))
   'open-program))

(deftest what-an-agent-may-not-change
  (flet ((refused (class access key-path constraints &rest options)
           (apply #'call-with-panes
                  (lambda (run)
                    (let ((before (shown-constraints run))
                          (reason (handler-case
                                      (not-actionable-reason
                                       (lambda ()
                                         (agent-change-constraints key-path constraints :run run)))
                                    (layout-syntax-error (c) (layout-syntax-error-reason c)))))
                      (headless:ui-step run)
                      (ok (equal before (shown-constraints run)) "nothing changed")
                      reason))
                  class :access access options)))
    (testing "with read access"
      (ok (eq :denied (refused 'open-program :read '("w" "c") +other-rules+))))
    (testing "in a program that takes no changes"
      (ok (eq :program (refused 'panes-program :act '("w" "c") +other-rules+))))
    (testing "with constraints that are not in the grammar"
      (ok (eq :form (refused 'open-program :act '("w" "c") '(5))))
      (ok (eq :subject (refused 'open-program :act '("w" "c") '((= (left "zz") 0)))))
      (ok (eq :rule (refused 'open-program :act '("w" "c")
                             '((:rules :rules ((rule (:width :wide)))))))))
    (testing "on a node without constraints, and on none"
      (ok (eq :node (refused 'open-program :act '("w" "t") +other-rules+)))
      (ok (eq :missing (refused 'open-program :act '("w" "zz") +other-rules+))))
    (testing "on a secret node"
      (ok (eq :node (refused 'open-program :act '("w" "c") +other-rules+
                             :view (panes-view :a11y '(:secret t))))))))

(defun constrain-asks-policy ()
  "Permits reading; a person is asked before the group at w/c is constrained."
  (policy:make-policy
   :name "constrain-asks"
   :rules '((permit :id "read" :action "read")
            (ask :id "constrain" :action "constrain" :resource "w/c" :when (role :group)))))

(defun approving (condition)
  (declare (ignore condition))
  (invoke-restart 'ui:approve))

(deftest a-policy-asks-a-person
  (flet ((asked (answer)
           (let ((asked 0) (outcome nil))
             (call-with-panes
              (lambda (run)
                (setf outcome
                      (handler-bind ((ui:ui-action-needs-approval
                                       (lambda (c)
                                         (incf asked)
                                         (funcall answer c))))
                        (not-actionable-reason
                         (lambda ()
                           (agent-change-constraints '("w" "c") +other-rules+ :run run)))))
                (headless:ui-step run)
                (list outcome asked (equal +other-rules+ (shown-constraints run))))
              'open-program :access (constrain-asks-policy)))))
    (ok (equal '(:none 1 t) (asked #'approving)))
    (ok (equal '(:denied 1 nil) (asked #'identity)))))
