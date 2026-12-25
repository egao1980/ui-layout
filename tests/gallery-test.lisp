(in-package #:ui-layout/tests)

;;; Slice UY, contract tests: the gallery programs that use the constrained
;;; container, each with a script and checks. Brief: "UY contract" (Gallery).
;;;
;;; A script step is ui-protocol/gallery's (:fire key-path event . payload), or
;;; (:view-fact name value): the display reports a fact.
;;; A check is ui-protocol/gallery's (:prop key-path prop value),
;;; (:children key-path keys), (:quit-p boolean), or
;;; (:rectangles ((key-path left top width height) ...)): what
;;;   HEADLESS-RECTANGLES gives, or
;;; (:infeasible key-path ids): solving the container at KEY-PATH is refused
;;;   with a report of those ids.

(defun run-script (run script)
  (dolist (step script)
    (ecase (first step)
      (:fire (apply #'headless:ui-fire run (rest step))
       (headless:ui-step run))
      (:view-fact (ui:ui-set-view-fact run :display (second step) (third step))))))

(defun check-holds-p (run check)
  (destructuring-bind (kind . arguments) check
    (ecase kind
      (:prop (equal (snap-prop run (first arguments) (second arguments)) (third arguments)))
      (:children (equal (snap-child-keys run (first arguments)) (second arguments)))
      (:quit-p (eq (and (headless:ui-quit-p run) t) (first arguments)))
      (:rectangles (equal (lh:headless-rectangles run) (first arguments)))
      (:infeasible
       (let ((report (infeasible-report
                      (lambda () (solve-layout (lh:headless-layout run (first arguments)))))))
         (and report (equal (layout-report-ids report) (second arguments))))))))

(deftest gallery-names
  (ok (equal '(:workbench :dialog) (gallery:layout-gallery-names)))
  (ok (signals (setf *sink* (gallery:layout-gallery-program :nobody)) 'error))
  (ok (signals (setf *sink* (gallery:layout-gallery-script :nobody)) 'error))
  (ok (signals (setf *sink* (gallery:layout-gallery-checks :nobody)) 'error)))

(deftest-parametrize gallery-programs-hold-their-checks
    ((name)
     (:workbench)
     (:dialog))
  (let ((checks (gallery:layout-gallery-checks name)))
    (ok (find-if (lambda (check) (member (first check) '(:rectangles :infeasible))) checks)
        "a layout check is among the checks")
    (with-run (run (gallery:layout-gallery-program name))
      (run-script run (gallery:layout-gallery-script name))
      (dolist (check checks)
        (ok (check-holds-p run check) (format nil "~S" check))))))

(deftest gallery-scripts-are-data
  (dolist (name (gallery:layout-gallery-names))
    (let ((script (gallery:layout-gallery-script name)))
      (ok (every (lambda (step) (member (first step) '(:fire :view-fact))) script))
      (ok (find :view-fact script :key #'first) "sizes arrive as view facts")
      (ok (find :fire script :key #'first) "the program is used, not only resized")
      (ok (not (eq script (gallery:layout-gallery-script name))) "a fresh list"))))

;;; :workbench is the brief's example as a program: a slider sets the weak
;;; wish for nav's width, a button shows and hides the side panel.
(deftest gallery-workbench
  (with-run (run (gallery:layout-gallery-program :workbench))
    (ok (eq 'constrained (first (snap run '("main" "work")))))
    (ok (equal '("nav" "editor" "side") (snap-child-keys run '("main" "work"))))
    (set-facts run '("main" "work") :width 1000 :height 600)
    ;; nav wishes 240: 240, 1000 - 16 - 480 = 504, 240
    (ok (equal '((("main" "work" "nav") 0 0 240 600)
                 (("main" "work" "editor") 248 0 504 600)
                 (("main" "work" "side") 760 0 240 600))
               (lh:headless-rectangles run)))
    (run-script run (gallery:layout-gallery-script :workbench))
    ;; after the script: 700 wide, no side panel, nav wishes 300; the editor
    ;; keeps its 400, so nav has 700 - 8 - 400 = 292
    (ok (equal '("nav" "editor") (snap-child-keys run '("main" "work"))))
    (ok (equal '((("main" "work" "nav") 0 0 292 600)
                 (("main" "work" "editor") 300 0 400 600))
               (lh:headless-rectangles run)))
    (ok (member '(:rectangles ((("main" "work" "nav") 0 0 292 600)
                               (("main" "work" "editor") 300 0 400 600)))
                (gallery:layout-gallery-checks :workbench) :test #'equal))))

;;; :dialog is content-test's dialog as a program; its script reports the
;;; content sizes, types a name, and shrinks the window until the field's
;;; minimum no longer fits.
(deftest gallery-dialog
  (with-run (run (gallery:layout-gallery-program :dialog))
    (ok (eq 'constrained (first (snap run '("main" "form")))))
    (ok (equal '("label" "field" "ok" "cancel") (snap-child-keys run '("main" "form"))))
    (set-facts run '("main" "form") :width 320 :height 160)
    (set-facts run '("main" "form" "label") :natural-width 40 :min-width 40 :natural-height 16)
    (set-facts run '("main" "form" "field") :min-width 120 :natural-height 24)
    (set-facts run '("main" "form" "ok") :natural-width 60 :natural-height 28)
    (set-facts run '("main" "form" "cancel") :natural-width 80 :natural-height 28)
    (ok (equal '((("main" "form" "label") 12 12 40 16)
                 (("main" "form" "field") 60 8 248 24)
                 (("main" "form" "ok") 228 120 80 28)
                 (("main" "form" "cancel") 140 120 80 28))
               (lh:headless-rectangles run)))
    (run-script run (gallery:layout-gallery-script :dialog))
    (ok (equal "Ada" (snap-prop run '("main" "form" "field") :value)))
    (let ((report (infeasible-report (lambda () (lh:headless-rectangles run)))))
      (ok (equal (list :container-width 0 2 3
                       (layout-content-id :min-width "label")
                       (layout-content-id :min-width "field"))
                 (layout-report-ids report)))
      (ok (string= (layout-report-text report)
                   (newline-lines
                    "infeasible layout: 6 constraints cannot hold together"
                    "  :container-width: (= (width :self) 180)"
                    "  0: (= (left \"label\") 12)"
                    "  2: (= (left \"field\") (+ (right \"label\") 8))"
                    "  3: (= (right \"field\") (- (width :self) 12))"
                    "  label.min-width: (>= (width \"label\") 40)"
                    "  field.min-width: (>= (width \"field\") 120)"))
          "what a person and an agent read"))))
