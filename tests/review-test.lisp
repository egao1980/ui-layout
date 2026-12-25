(in-package #:ui-layout/tests)

;;; Slice UY, regression tests of the second review. Each case failed before
;;; its fix. Brief: "UY contract" (Sessions: "A change that is refused leaves
;;; the session as it was"; The report; decision 2: constraints, wishes and
;;; rectangles are data a caller reads, and reading them hands out nothing a
;;; caller can change a session, a layout or a report through).

;; not inlined: the cases below branch on its value
(declaim (notinline unbounded-value))

(defun unbounded-value ()
  "A real that optimize-protocol refuses as the value of a wish (not finite),
or NIL where this Lisp has no name for one."
  #+sbcl sb-ext:double-float-positive-infinity
  #-sbcl nil)

(defun wish-refused-p (thunk)
  "True when THUNK signals optimize-protocol's OPTIMIZE-SYNTAX-ERROR."
  (handler-case (progn (funcall thunk) nil)
    (opt:optimize-syntax-error () t)))

;;; ---- a wish whose value the solver refuses ----

;;; The value of a wish is optimize-protocol's to judge, after the edit
;;; variable is made. A refused first wish must not leave the edit variable
;;; behind: the same variable can be wished for afterwards. The numbers are
;;; those of A-WISH-HAS-A-STRENGTH.
(deftest a-refused-first-wish-leaves-the-session-as-it-was
  (let ((session (make-layout-session (workbench 1000)))
        (unbounded (unbounded-value)))
    (update-values session)
    (if (null unbounded)
        (skip "no real in this Lisp that optimize-protocol refuses as a value")
        (progn
          (ok (wish-refused-p (lambda () (layout-suggest session 'width "nav" unbounded))))
          (ok (null (layout-session-suggestions session)))
          (ok (equal '(nil :optimal) (update-values session)))
          (ok (eql 100 (layout-suggest session 'width "nav" 100 '(:weak 3)))
              "the variable can still be wished for")
          (ok (equal '((width "nav" 100 (:weak 3))) (layout-session-suggestions session)))
          (ok (equal (update-values session)
                     '((("nav" (0 0 240 600) (0 0 100 600))
                        ("main" (248 0 504 600) (108 0 784 600))
                        ("side" (760 0 240 600) (900 0 100 600)))
                       :optimal)))))))

;;; The same with a wish that is there: another strength makes the edit
;;; variable again, and a value refused after that must give back the wish at
;;; its old strength and value, in the session and in the solver.
(deftest a-refused-wish-of-another-strength-keeps-the-wish
  (let ((session (make-layout-session (workbench 1000)))
        (unbounded (unbounded-value)))
    (update-values session)
    (layout-suggest session 'width "nav" 100 '(:weak 3))
    (update-values session)
    (if (null unbounded)
        (skip "no real in this Lisp that optimize-protocol refuses as a value")
        (progn
          (ok (wish-refused-p
               (lambda () (layout-suggest session 'width "nav" unbounded :medium))))
          (ok (equal '((width "nav" 100 (:weak 3))) (layout-session-suggestions session)))
          (ok (equal '(nil :optimal) (update-values session))
              "the solver still has the wish: nav stays 100 wide")
          ;; the same strength again only replaces the value: 3|nav - 120| +
          ;; |nav - 240| is least at 120, main = 1000 - 2 * 120 - 16 = 744
          (ok (eql 120 (layout-suggest session 'width "nav" 120 '(:weak 3))))
          (ok (equal (update-values session)
                     '((("nav" (0 0 100 600) (0 0 120 600))
                        ("main" (108 0 784 600) (128 0 744 600))
                        ("side" (900 0 100 600) (880 0 120 600)))
                       :optimal)))))))

;;; ---- what a session hands out is not its state ----

;;; The rectangles and the delta are the caller's to change: the session's
;;; own rectangles, which the next delta is against, stay.
(deftest a-session-keeps-its-own-rectangles
  (let* ((session (make-layout-session (workbench 1000)))
         (delta (update-layout session))
         (rectangles (layout-session-rectangles session)))
    ;; the NEW rectangle of "nav" in the delta, and the rectangle read
    (setf (first (third (first delta))) 777)
    (setf (second (first rectangles)) 999)
    (ok (equal '(("nav" 0 0 240 600) ("main" 248 0 504 600) ("side" 760 0 240 600))
               (layout-session-rectangles session)))
    (ok (equal '(nil :optimal) (update-values session))
        "nothing moved, so the delta is empty")
    ;; at 900 nav stays 240, side is 240 by the medium wish, main is
    ;; 900 - 480 - 16 = 404: the OLD and the NEW rectangle of a later delta
    (layout-resize session 900 600)
    (let ((delta (update-layout session)))
      (ok (equal '(("main" (248 0 504 600) (248 0 404 600))
                   ("side" (760 0 240 600) (660 0 240 600)))
                 delta))
      (setf (first (second (first delta))) 555)
      (setf (first (third (first delta))) 555))
    (ok (equal '(("nav" 0 0 240 600) ("main" 248 0 404 600) ("side" 660 0 240 600))
               (layout-session-rectangles session)))
    (ok (equal '(nil :optimal) (update-values session)))))

;;; A strength (LEVEL WEIGHT) is a list of the caller's. Changing it after the
;;; wish, or changing what LAYOUT-SESSION-SUGGESTIONS answered, does not change
;;; the wish: a later wish at (:weak 3) is the same strength and (:weak 9) is
;;; another one.
(deftest a-wish-keeps-its-own-strength
  (let ((session (make-layout-session (workbench 1000)))
        (strength (list :weak 3)))
    (update-values session)
    (layout-suggest session 'width "nav" 100 strength)
    (setf (second strength) 9)
    (ok (equal '((width "nav" 100 (:weak 3))) (layout-session-suggestions session)))
    (setf (second (fourth (first (layout-session-suggestions session)))) 9)
    (ok (equal '((width "nav" 100 (:weak 3))) (layout-session-suggestions session)))
    (ok (equal (update-values session)
               '((("nav" (0 0 240 600) (0 0 100 600))
                  ("main" (248 0 504 600) (108 0 784 600))
                  ("side" (760 0 240 600) (900 0 100 600)))
                 :optimal)))))

;;; ---- what a report hands out is not the layout ----

;;; The core's forms and ids are the caller's to change; the layout's rows,
;;; which every later report of the layout is made from, stay.
(deftest a-report-keeps-its-own-forms
  ;; one irreducible core: a width of -5 against the bound of the variable
  (let* ((layout (make-layout :children '("a") :width 100 :height 10
                              :constraints '((= (width "a") -5))))
         (report (check-layout layout))
         (text (newline-lines
                "infeasible layout: 2 constraints cannot hold together"
                "  0: (= (width \"a\") -5)"
                "  (:lower a.width): (>= (width \"a\") 0)")))
    (ok (equal text (layout-report-text report)))
    (let ((bound (second (layout-report-core report))))
      (ok (equal `(:lower ,(v 'width "a")) (getf bound :id)))
      (setf (third (getf bound :constraint)) 12345)
      (setf (first (getf bound :id)) :upper))
    (setf (first (second (layout-report-ids report))) :upper)
    (ok (equal text (layout-report-text report)))
    (ok (equal `(0 (:lower ,(v 'width "a"))) (layout-report-ids report)))
    (ok (equal text (layout-report-text (check-layout layout)))
        "a later report of the same layout")))
