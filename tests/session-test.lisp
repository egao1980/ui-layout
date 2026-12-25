(in-package #:ui-layout/tests)

;;; Slice UY, contract tests: a session follows changes. A resize and a drag
;;; are an update whose delta is the rectangles that moved; constraints are
;;; added and removed by name; an infeasible update keeps the last rectangles
;;; that worked. Brief: "UY contract" (Sessions).

(defun update-values (session)
  "(delta status) of UPDATE-LAYOUT, an infeasible update answered by CONTINUE."
  (values (call-continuing (lambda () (update-layout session)))))

(deftest a-session-does-not-solve-until-updated
  (let ((session (make-layout-session (workbench 1000))))
    (ok (typep session 'layout-session))
    (ok (null (layout-session-status session)))
    (ok (null (layout-session-rectangles session)))
    (ok (null (layout-session-report session)))
    (ok (null (layout-session-suggestions session)))
    (ok (eql 1000 (layout-width (layout-session-layout session))))))

(deftest the-first-update-places-everything
  (let ((session (make-layout-session (workbench 1000))))
    (ok (equal (update-values session)
               '((("nav" nil (0 0 240 600))
                  ("main" nil (248 0 504 600))
                  ("side" nil (760 0 240 600)))
                 :optimal))
        "old is NIL for a child that had no rectangle")
    (ok (eq :optimal (layout-session-status session)))
    (ok (equal '(("nav" 0 0 240 600) ("main" 248 0 504 600) ("side" 760 0 240 600))
               (layout-session-rectangles session)))
    (ok (equal '(nil :optimal) (update-values session))
        "nothing changed: an empty delta")))

;;; The script of the brief: a window that changes its width and a divider that
;;; is dragged. Each step is worked out as in solve-test.
;;;   wish nav 200 at 700 (:strong): nav 200, main 400 (required), side 84:
;;;     the equal sides (:medium) give way to the wish
;;;   wish nav 100 at 700: nav 100, side 100 (equal again), main 700 - 16 - 200
;;;   back to 1000 with the wish: nav 100, side 100, main 784
;;;   wish ended: 240, 504, 240
(deftest resize-and-drag
  (let ((session (make-layout-session (workbench 1000))))
    (update-values session)
    (ok (eq t (layout-resize session 700 600)))
    (ok (eql 700 (layout-width (layout-session-layout session)))
        "the session's layout is the layout as it stands")
    (ok (equal '(("nav" 0 0 240 600) ("main" 248 0 504 600) ("side" 760 0 240 600))
               (layout-session-rectangles session))
        "a change does not solve")
    (ok (equal (update-values session)
               '((("nav" (0 0 240 600) (0 0 142 600))
                  ("main" (248 0 504 600) (150 0 400 600))
                  ("side" (760 0 240 600) (558 0 142 600)))
                 :optimal)))
    (ok (eql 200 (layout-suggest session 'width "nav" 200.0))
        "the value suggested, as a rational")
    (ok (equal '((width "nav" 200 :strong)) (layout-session-suggestions session)))
    (ok (equal (update-values session)
               '((("nav" (0 0 142 600) (0 0 200 600))
                  ("main" (150 0 400 600) (208 0 400 600))
                  ("side" (558 0 142 600) (616 0 84 600)))
                 :optimal)))
    (layout-suggest session 'width "nav" 100)
    (ok (equal '((width "nav" 100 :strong)) (layout-session-suggestions session))
        "a later suggestion replaces the value")
    (ok (equal (update-values session)
               '((("nav" (0 0 200 600) (0 0 100 600))
                  ("main" (208 0 400 600) (108 0 484 600))
                  ("side" (616 0 84 600) (600 0 100 600)))
                 :optimal)))
    (layout-resize session 1000 600)
    (ok (equal (update-values session)
               '((("main" (108 0 484 600) (108 0 784 600))
                  ("side" (600 0 100 600) (900 0 100 600)))
                 :optimal))
        "only the rectangles that moved")
    (ok (eq t (layout-end-suggestion session 'width "nav")))
    (ok (null (layout-session-suggestions session)))
    (ok (null (layout-end-suggestion session 'width "nav")) "no wish to end: NIL")
    (ok (equal (update-values session)
               '((("nav" (0 0 100 600) (0 0 240 600))
                  ("main" (108 0 784 600) (248 0 504 600))
                  ("side" (900 0 100 600) (760 0 240 600)))
                 :optimal)))))

(deftest a-wish-has-a-strength
  ;; a :weak wish at weight 1 against the weak NAV-WIDE (240) and the medium
  ;; equal sides: at 1000 any nav between 100 and 240 costs the weak level the
  ;; same, so the wish is given weight 3: 3|nav - 100| + |nav - 240| is least at 100
  (let ((session (make-layout-session (workbench 1000))))
    (update-values session)
    (layout-suggest session 'width "nav" 100 '(:weak 3))
    (ok (equal '((width "nav" 100 (:weak 3))) (layout-session-suggestions session)))
    (ok (equal (update-values session)
               '((("nav" (0 0 240 600) (0 0 100 600))
                  ("main" (248 0 504 600) (108 0 784 600))
                  ("side" (760 0 240 600) (900 0 100 600)))
                 :optimal)))))

;;; Constraints by name: the seam a rule engine drives.
;;;   SIDE-NARROW (:strong, side = 100) with the equal sides: nav 100, main 784
;;;   without EQUAL-SIDES: nav back to 240, side 100, main 1000 - 16 - 340 = 644
;;;   without SIDE-NARROW too: nothing ties side, so only what is determined is
;;;   asserted: nav
(deftest constraints-are-added-and-removed-by-name
  (let ((session (make-layout-session (workbench 1000))))
    (update-values session)
    (ok (eq 'side-narrow
            (layout-add-constraint
             session '(:constraint side-narrow (= (width "side") 100) :strength :strong))))
    (ok (equal '(:constraint side-narrow (= (width "side") 100) :strength :strong)
               (car (last (layout-constraints (layout-session-layout session)))))
        "added after the others")
    (ok (equal (update-values session)
               '((("nav" (0 0 240 600) (0 0 100 600))
                  ("main" (248 0 504 600) (108 0 784 600))
                  ("side" (760 0 240 600) (900 0 100 600)))
                 :optimal)))
    (ok (eq t (layout-remove-constraint session 'equal-sides)))
    (ok (not (find 'equal-sides (layout-constraints (layout-session-layout session))
                   :key (lambda (c) (and (eq :constraint (first c)) (second c))))))
    (ok (equal (update-values session)
               '((("nav" (0 0 100 600) (0 0 240 600))
                  ("main" (108 0 784 600) (248 0 644 600)))
                 :optimal)))
    (layout-remove-constraint session 'side-narrow)
    (update-values session)
    (ok (equal '(0 0 240 600) (rest (assoc "nav" (layout-session-rectangles session)
                                           :test #'equal))))))

(deftest-parametrize session-refusals
    ((reason thunk)
     :ids ("add-bare" "add-duplicate" "add-unknown-subject" "remove-unknown"
           "remove-position" "suggest-shorthand" "suggest-unknown-subject"
           "follow-violation")
     (:form (lambda (s) (layout-add-constraint s '(= (width "side") 100))))
     (:name (lambda (s) (layout-add-constraint s '(:constraint nav-wide (= (width "side") 1)))))
     (:subject (lambda (s) (layout-add-constraint s '(:constraint x (= (width "zz") 1)))))
     (:name (lambda (s) (layout-remove-constraint s 'nobody)))
     (:name (lambda (s) (layout-remove-constraint s 10)))
     (:attribute (lambda (s) (layout-suggest s 'right "nav" 100)))
     (:subject (lambda (s) (layout-suggest s 'width "zz" 100)))
     (:violation (lambda (s) (layout-session-follow s (workbench-squared)))))
  (let ((session (make-layout-session (workbench 1000))))
    (update-values session)
    (ok (eq reason (refusal-reason (lambda () (funcall thunk session)))))
    (ok (equal '(nil :optimal) (update-values session))
        "a refused change leaves the session as it was")))

(defun workbench-squared ()
  (layout-with (workbench 1000) :violation :squared))

;;; An update that cannot hold: the condition, the report, the rectangles kept.
(deftest an-infeasible-update-keeps-the-last-rectangles
  (let ((session (make-layout-session (workbench 1000))))
    (update-values session)
    (layout-resize session 300 600)
    (multiple-value-bind (values reports)
        (call-continuing (lambda () (update-layout session)))
      (ok (equal '(nil :infeasible) values) "CONTINUE: no delta, the status")
      (ok (= 1 (length reports)))
      (ok (equal (list :container-width 0 1 2 3 10
                       (list :lower (v 'width "nav")) (list :lower (v 'width "side")))
                 (layout-report-ids (first reports)))
          "the core, in the order of the layout's problem")
      (ok (eq (first reports) (layout-session-report session))))
    (ok (eq :infeasible (layout-session-status session)))
    (ok (equal '(("nav" 0 0 240 600) ("main" 248 0 504 600) ("side" 760 0 240 600))
               (layout-session-rectangles session))
        "the last layout that worked is still there")
    (ok (eql 300 (layout-width (layout-session-layout session))))
    (layout-resize session 700 600)
    (ok (equal (update-values session)
               '((("nav" (0 0 240 600) (0 0 142 600))
                  ("main" (248 0 504 600) (150 0 400 600))
                  ("side" (760 0 240 600) (558 0 142 600)))
                 :optimal))
        "the session works again once the conflict is gone; the delta is against
the rectangles kept")
    (ok (null (layout-session-report session)))))

(deftest an-infeasible-update-signals
  (let ((session (make-layout-session (workbench 300))))
    (ok (signals (setf *sink* (update-layout session)) 'layout-infeasible))
    (ok (null (layout-session-rectangles session)) "nothing worked yet")
    (let ((names nil))
      (handler-case
          (handler-bind ((layout-infeasible
                           (lambda (c)
                             (setf names (list (and (find-restart 'continue c) t)
                                               (and (find-restart 'remove-constraints c) t))))))
            (update-layout session))
        (layout-infeasible () nil))
      (ok (equal '(t t) names)))))

;;; REMOVE-CONSTRAINTS in a session: 300 wide, without "main at least 400"
;;; (position 10): the sides are equal and wish 240; main cannot be negative,
;;; so 2 x side <= 284: sides 142, main 0.
(deftest remove-constraints-in-a-session
  (let ((session (make-layout-session (workbench 300))))
    (multiple-value-bind (values count)
        (call-removing '(10) (lambda () (update-layout session)))
      (ok (= 1 count))
      (ok (equal values
                 '((("nav" nil (0 0 142 600))
                    ("main" nil (150 0 0 600))
                    ("side" nil (158 0 142 600)))
                   :optimal))))
    (ok (eq :optimal (layout-session-status session)))
    (ok (= 12 (length (layout-constraints (layout-session-layout session))))
        "the session's layout lost the constraint")
    (ok (null (layout-session-report session)))))

;;; Following a layout: the session's problem becomes the new layout's, by
;;; changes. Children come and go, content sizes arrive.
(defun two-panels (&key (width 1000) content)
  (let ((keys '("nav" "main")))
    (make-layout :children keys :width width :height 600 :content content
                 :constraints (append (row keys :gap 8 :within :self)
                                      (full-height keys)
                                      '((:constraint nav-wide (= (width "nav") 240)
                                         :strength :weak))))))

(deftest a-session-follows-a-layout
  (let ((session (make-layout-session (workbench 1000))))
    (update-values session)
    (layout-suggest session 'width "side" 50)
    (let ((next (two-panels)))
      (ok (eq t (layout-session-follow session next)))
      (ok (eq next (layout-session-layout session)))
      (ok (null (layout-session-suggestions session))
          "the wish of a child that left is dropped")
      (ok (equal '(("nav" 0 0 240 600) ("main" 248 0 504 600))
                 (layout-session-rectangles session))
          "a child that left has no rectangle")
      ;; nav 240, main 1000 - 8 - 240 = 752
      (ok (equal (update-values session)
                 '((("main" (248 0 504 600) (248 0 752 600))) :optimal))))
    ;; a content size arrives: nav is at least 300
    (layout-session-follow session (two-panels :content '(("nav" :min-width 300))))
    (ok (equal (update-values session)
               '((("nav" (0 0 240 600) (0 0 300 600))
                  ("main" (248 0 752 600) (308 0 692 600)))
                 :optimal)))
    ;; the third panel comes back, at 700
    (layout-session-follow session (workbench 700))
    (ok (equal (update-values session)
               '((("nav" (0 0 300 600) (0 0 142 600))
                  ("main" (308 0 692 600) (150 0 400 600))
                  ("side" nil (558 0 142 600)))
                 :optimal))
        "a child that arrives has no old rectangle")
    (ok (equal (layout-result-rectangles (solve-layout (workbench 700)))
               (layout-session-rectangles session))
        "a session that followed a layout holds what solving it gives")))

(deftest a-session-takes-a-backend
  (with-fixtures ((qp qp))
    (let ((session (make-layout-session (workbench 700) :backend qp)))
      (ok (equal (update-values session)
                 '((("nav" nil (0 0 142 600))
                    ("main" nil (150 0 400 600))
                    ("side" nil (558 0 142 600)))
                   :optimal))
          "a backend without sessions of its own re-solves")
      (layout-resize session 1000 600)
      (ok (equal (update-values session)
                 '((("nav" (0 0 142 600) (0 0 240 600))
                    ("main" (150 0 400 600) (248 0 504 600))
                    ("side" (558 0 142 600) (760 0 240 600)))
                   :optimal))))))
