(in-package #:ui-layout)

;;; The report of an impossible layout (brief: "UY contract", The report).
;;;
;;; Rules of this file:
;;; - A report is a core of optimize-protocol's put in the problem's order. It
;;;   is a filter of the layout's rows by membership in the core, so one layout
;;;   gives one report whatever found the core, and no id is classified here:
;;;   the kind and the form are the row's.
;;; - A report is data first; its text is one printing of that data.

(defclass layout-report ()
  ((layout :initarg :layout :reader layout-report-layout
           :documentation "The layout that cannot hold.")
   (rows :initarg :rows :reader report-rows
         :documentation "The rows of the core, in the problem's order."))
  (:documentation "Why a layout cannot hold: an irreducible core, as data and as text."))

(defmethod print-object ((report layout-report) stream)
  (print-unreadable-object (report stream :type t :identity t)
    (format stream "~D row~:P" (length (report-rows report)))))

(defun make-report (layout core)
  "The report of LAYOUT for CORE, the ids of an infeasible core."
  (make-instance 'layout-report
                 :layout layout
                 :rows (remove-if-not (lambda (row) (member (row-id row) core :test #'equal))
                                      (layout-report-rows layout))))

(defun layout-report-ids (report)
  "The ids of REPORT's core in the problem's order: :container-width, a name,
a position, a content id, or (:lower VARIABLE) for a bound. A fresh list."
  (mapcar (lambda (row) (copy-tree (row-id row))) (report-rows report)))

(defun row-grounds (report row)
  "What the constraint of ROW rests on when a rule gave it, (:set ... :rules ...
:facts ... :absent ...); else NIL."
  (and (eq :constraint (row-kind row))
       (ruled-grounds (layout-decision (layout-report-layout report)) (row-id row))))

(defun layout-report-core (report)
  "One plist per id of REPORT: (:id ID :kind KIND :constraint FORM :mentions
TERMS), FORM in the grammar over subjects, TERMS its terms in order of first
appearance with ui-layout's attribute symbols. A constraint that rules gave has
:set, :rules, :facts and :absent too, as in LAYOUT-WHY. A fresh tree: changing it
changes neither REPORT nor its layout."
  (loop for row in (report-rows report)
        collect (fresh (list* :id (row-id row)
                              :kind (row-kind row)
                              :constraint (row-form row)
                              :mentions (relation-mentions (row-form row))
                              (row-grounds report row)))))

(defun layout-report-text (report)
  "REPORT as text for a person and an agent: a line that counts the
constraints, then one line per constraint, its id and its form, and below one
that rules gave the lines of its rules and facts. No newline at the end."
  (with-output-to-string (stream)
    (let ((rows (report-rows report)))
      (format stream "infeasible layout: ~D constraint~:P cannot hold together"
              (length rows))
      (dolist (row rows)
        (terpri stream)
        (write-string "  " stream)
        (write-datum (row-id row) stream)
        (write-string ": " stream)
        (write-datum (row-form row) stream)
        (write-grounds (row-grounds report row) 4 stream)))))
