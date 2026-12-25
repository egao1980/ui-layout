(in-package #:ui-layout)

;;; Conditions (brief: "UY contract", Conditions and restarts). CLHS 9: a
;;; refusal is a condition, the recovery is a restart at the site that can
;;; recover, the policy is the caller's handler.

(define-condition layout-error (error) ()
  (:documentation "Root of the errors ui-layout signals itself."))

(define-condition layout-syntax-error (layout-error)
  ((form :initarg :form :reader layout-syntax-error-form)
   (reason :initarg :reason :reader layout-syntax-error-reason))
  (:report (lambda (c s)
             (format s "ui-layout: ~S is refused (~(~S~))"
                     (layout-syntax-error-form c) (layout-syntax-error-reason c))))
  (:documentation "A layout, a constraint or an argument that is not in the grammar.
FORM is the offending datum, REASON a keyword."))

(define-condition layout-infeasible (layout-error)
  ((report :initarg :report :reader layout-infeasible-report))
  (:report (lambda (c s)
             (write-string (layout-report-text (layout-infeasible-report c)) s)))
  (:documentation "The required constraints of a layout cannot hold together.
REPORT is the LAYOUT-REPORT that names them."))
