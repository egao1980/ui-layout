(in-package #:ui-layout/tests)

;;; Slice UY, contract tests: squared wishes (least-squares layout) on the
;;; exact QP backend. Brief: "UY contract" (Squared wishes).
;;;
;;; Three panels fill a row of 480 and wish 100, 200 and 300: 120 too much.
;;;   squared, equal weights: each gives 40 -> 60, 160, 260
;;;   squared, weights 1, 2, 3: the errors are in proportion 1 : 1/2 : 1/3 and
;;;     add up to 120 -> 720/11, 360/11, 240/11 -> 380/11, 1840/11, 3060/11
;;;   weak squared under a medium absolute "a is 100": b and c share the 120:
;;;     60 each -> 100, 140, 240

(deftest-parametrize squared-wishes-share-the-space
    ((arguments rectangles)
     :ids ("even" "weighted" "per-level")
     ('(:violation :squared)
      '(("a" 0 0 60 100) ("b" 60 0 160 100) ("c" 220 0 260 100)))
     ('(:violation :squared :weights (1 2 3))
      '(("a" 0 0 380/11 100) ("b" 380/11 0 1840/11 100) ("c" 2220/11 0 3060/11 100)))
     ('(:violation ((:weak :squared))
        :extra ((:constraint a-fixed (= (width "a") 100) :strength :medium)))
      '(("a" 0 0 100 100) ("b" 100 0 140 100) ("c" 240 0 240 100))))
  (with-fixtures ((qp qp))
    (let ((result (solve-layout (apply #'shares arguments) :backend qp)))
      (ok (eq :optimal (layout-result-status result)))
      (ok (equal rectangles (layout-result-rectangles result)))
      (ok (opt:solution-exact-p (layout-result-solution result)))
      (ok (layout-result-accepted-p result)))))

(deftest squared-wishes-are-refused-by-cassowary
  (with-fixtures ((cassowary cassowary) (qp qp))
    (let ((layout (shares :violation :squared)))
      (ok (signals (setf *sink* (solve-layout layout :backend cassowary))
                   'opt:optimize-unsupported)
          "a linear backend with strengths of its own has no squared level")
      (let ((result (handler-bind ((opt:optimize-unsupported
                                     (lambda (c) (opt:use-backend qp c))))
                      (solve-layout layout :backend cassowary))))
        (ok (equal '(("a" 0 0 60 100) ("b" 60 0 160 100) ("c" 220 0 260 100))
                   (layout-result-rectangles result))
            "optimize-protocol's USE-BACKEND restart passes through"))
      (ok (signals (setf *sink* (make-layout-session layout :backend cassowary))
                   'opt:optimize-unsupported)))))

(deftest a-squared-session-re-solves
  (with-fixtures ((qp qp))
    (let ((session (make-layout-session (shares :violation :squared) :backend qp)))
      (ok (equal (values (call-continuing (lambda () (update-layout session))))
                 '((("a" nil (0 0 60 100)) ("b" nil (60 0 160 100)) ("c" nil (220 0 260 100)))
                   :optimal)))
      ;; 600 wide: every wish is met
      (layout-resize session 600 100)
      (ok (equal (values (call-continuing (lambda () (update-layout session))))
                 '((("a" (0 0 60 100) (0 0 100 100))
                    ("b" (60 0 160 100) (100 0 200 100))
                    ("c" (220 0 260 100) (300 0 300 100)))
                   :optimal))))))
