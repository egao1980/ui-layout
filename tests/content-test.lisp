(in-package #:ui-layout/tests)

;;; Slice UY, contract tests: content sizes. A natural size is two soft rows
;;; (resist at :strong, hug at :weak), a minimum and a maximum are required.
;;; Brief: "UY contract" (Content sizes).

(defun one-panel (content &rest constraints)
  (make-layout :children '("a") :width 500 :height 50 :content content
               :constraints (append '((= (left "a") 0) (= (top "a") 0)
                                      (= (height "a") (height :self)))
                                    constraints)))

(deftest-parametrize content-width
    ((content constraints width)
     :ids ("natural" "stretched" "squeezed" "required-wins" "weak-loses"
           "maximum" "minimum" "natural-below-minimum")
     ;; nothing else: the natural width
     ('(("a" :natural-width 100)) '() 100)
     ;; hugging is weak: a medium wish stretches the panel
     ('(("a" :natural-width 100))
      '((:constraint stretch (= (width "a") 150) :strength :medium))
      150)
     ;; resisting compression is strong: a medium wish does not squeeze it
     ('(("a" :natural-width 100))
      '((:constraint squeeze (= (width "a") 60) :strength :medium))
      100)
     ;; a required constraint does
     ('(("a" :natural-width 100)) '((= (width "a") 60)) 60)
     ;; resist (strong) beats a weak wish to be narrower: 3 x weak is still weak
     ('(("a" :natural-width 100))
      '((:constraint narrow (= (width "a") 10) :strength (:weak 3)))
      100)
     ;; a maximum is required
     ('(("a" :natural-width 100 :max-width 120))
      '((:constraint stretch (= (width "a") 150) :strength :medium))
      120)
     ;; a minimum is required
     ('(("a" :min-width 80))
      '((:constraint narrow (= (width "a") 10) :strength :strong))
      80)
     ('(("a" :natural-width 30 :min-width 80)) '() 80))
  (ok (equal `(("a" 0 0 ,width 50))
             (layout-result-rectangles
              (solve-layout (apply #'one-panel content constraints))))))

(deftest content-height
  (let ((layout (make-layout :children '("a") :width 100 :height 100
                             :content '(("a" :natural-height 24 :natural-width 7/2))
                             :constraints '((= (left "a") 0) (= (top "a") 10)))))
    (ok (equal '(("a" 0 10 7/2 24)) (layout-result-rectangles (solve-layout layout))))))

;;; A dialog 320 x 160: a label and a field on one line, two buttons bottom
;;; right.
;;;   label:  at 12, 12; natural 40 x 16
;;;   field:  from 12 + 40 + 8 = 60 to 320 - 12 = 308: 248 wide; natural height
;;;           24; centred on the label's centre 12 + 8 = 20: top 8
;;;   ok:     natural 60 x 28, cancel natural 80 x 28; the medium "same width"
;;;           stretches ok to 80 (hugging is weak; cancel resists at strong)
;;;           ok right 308, bottom 148: left 228, top 120
;;;   cancel: right 228 - 8 = 220: left 140, top 120
(defparameter +dialog-constraints+
  '((= (left "label") 12)
    (= (top "label") 12)
    (= (left "field") (+ (right "label") 8))
    (= (right "field") (- (width :self) 12))
    (= (center-y "field") (center-y "label"))
    (= (right "ok") (- (width :self) 12))
    (= (bottom "ok") (- (height :self) 12))
    (= (right "cancel") (- (left "ok") 8))
    (= (top "cancel") (top "ok"))
    (:constraint same-buttons (= (width "cancel") (width "ok")) :strength :medium)))

(defparameter +dialog-content+
  '(("label" :natural-width 40 :min-width 40 :natural-height 16)
    ("field" :min-width 120 :natural-height 24)
    ("ok" :natural-width 60 :natural-height 28)
    ("cancel" :natural-width 80 :natural-height 28)))

(defun dialog-layout (width)
  (make-layout :children '("label" "field" "ok" "cancel") :width width :height 160
               :constraints +dialog-constraints+ :content +dialog-content+))

(deftest content-sizes-place-a-dialog
  (ok (equal '(("label" 12 12 40 16) ("field" 60 8 248 24)
               ("ok" 228 120 80 28) ("cancel" 140 120 80 28))
             (layout-result-rectangles (solve-layout (dialog-layout 320))))))

(deftest a-minimum-that-does-not-fit-is-infeasible
  ;; 180 wide: the field would run from 60 to 168, 108 wide, under its minimum
  ;; of 120; the label cannot give way, its minimum is 40
  (let ((report (infeasible-report (lambda () (solve-layout (dialog-layout 180))))))
    (ok (typep report 'layout-report))
    (ok (equal (list :container-width 0 2 3
                     (layout-content-id :min-width "label")
                     (layout-content-id :min-width "field"))
               (layout-report-ids report)))))
