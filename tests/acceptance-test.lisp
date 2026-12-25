(in-package #:ui-layout/tests)

;;; Slice UY, contract tests: an inexact answer is accepted by criteria stated
;;; for the layout's purpose, never by a tolerance. OSQP answers in doubles;
;;; optimize-protocol/acceptance judges. Brief: "UY contract" (Criteria).
;;;
;;; The owner: "have logical checker for good enough"; "Criteria for coarseness
;;; should be relative to expected estimate". The expected estimate of a layout
;;; is its container: a rectangle is good enough when its stated accuracy,
;;; over the container's extent, cannot move an edge by half a grid step.

(deftest-parametrize layout-criteria-state-the-purpose
    ((width height grid limit)
     (500 300 1 1/1000)
     (300 500 1 1/1000)
     (480 100 1 1/960)
     (480 100 8 1/120)
     (480 100 1/100000 1/96000000)
     (1/2 1/4 1 1/2))
  (let* ((layout (make-layout :width width :height height))
         (criteria (layout-criteria layout :grid grid)))
    (ok (typep criteria 'acc:criteria))
    (ok (equal (acc:criteria-facts criteria)
               (append (acc:criteria-facts acc:*default-criteria*)
                       `((:accuracy-limit ,limit))))
        "one fact more than the default criteria: grid / (2 max(1, width, height))")
    (ok (equal (acc:criteria-rules acc:*default-criteria*) (acc:criteria-rules criteria))
        "the rules are optimize-protocol's default rules")
    (ok (equal (acc:criteria-goal acc:*default-criteria*) (acc:criteria-goal criteria)))))

(deftest layout-criteria-default-grid-is-one
  (let ((layout (make-layout :width 500 :height 300)))
    (ok (equal (acc:criteria-facts (layout-criteria layout))
               (acc:criteria-facts (layout-criteria layout :grid 1))))
    (ok (eq :size (refusal-reason (lambda () (layout-criteria layout :grid 0)))))))

(defparameter +shares-exact+
  '(("a" 0 0 60 100) ("b" 60 0 160 100) ("c" 220 0 260 100)))

(deftest an-inexact-answer-is-accepted-for-a-pixel-grid
  (with-fixtures ((osqp osqp))
    (let* ((layout (shares :violation :squared))
           (result (solve-layout layout :backend osqp))
           (judgement (layout-result-judgement result)))
      (ok (eq :optimal (layout-result-status result)))
      (ok (not (opt:solution-exact-p (layout-result-solution result)))
          "OSQP answers in doubles")
      (ok (layout-result-accepted-p result))
      (ok (acc:judgement-accepted-p judgement))
      (ok (member '(:accuracy-limit 1/960) (acc:judgement-facts judgement) :test #'equal))
      (ok (not (member '(:exact) (acc:judgement-facts judgement) :test #'equal)))
      (ok (equal '(((:answered) . t) ((not (:contradicted)) . t)
                   ((not (:unsure)) . t) ((not (:coarse)) . t))
                 (acc:judgement-results judgement)))
      (ok (every #'rationalp (rest (layout-result-rectangle result "b")))
          "the rectangles are the backend's numbers, as rationals")
      (ok (equal +shares-exact+ (pixel-rectangles (layout-result-rectangles result)))
          "on the pixel grid they are the exact backend's rectangles"))))

(defun fine-criteria (layout)
  "Criteria for a grid of 1/100000: finer than a double answer is stated to be."
  (layout-criteria layout :grid 1/100000))

(deftest a-coarse-answer-is-refused
  (with-fixtures ((osqp osqp))
    (let* ((layout (shares :violation :squared))
           (condition (handler-case (solve-layout layout :backend osqp
                                                         :criteria (fine-criteria layout))
                        (acc:optimize-not-accepted (c) c))))
      (ok (typep condition 'acc:optimize-not-accepted)
          "refused by optimize-protocol's condition, not by one of ui-layout's")
      (let ((judgement (acc:optimize-not-accepted-judgement condition)))
        (ok (not (acc:judgement-accepted-p judgement)))
        (ok (equal '(((:answered) . t) ((not (:contradicted)) . t)
                     ((not (:unsure)) . t) ((not (:coarse)) . nil))
                   (acc:judgement-results judgement))
            "the answer holds every constraint; it is too coarse for that grid")
        (ok (member '(:accuracy-limit 1/96000000) (acc:judgement-facts judgement) :test #'equal)
            "the judgement carries the limit that refused it")))))

(deftest continue-takes-the-answer-as-it-is
  (with-fixtures ((osqp osqp))
    (let* ((layout (shares :violation :squared))
           (result (handler-bind ((acc:optimize-not-accepted (lambda (c) (continue c))))
                     (solve-layout layout :backend osqp :criteria (fine-criteria layout)))))
      (ok (eq :optimal (layout-result-status result)))
      (ok (not (layout-result-accepted-p result)) "the result says so")
      (ok (not (acc:judgement-accepted-p (layout-result-judgement result))))
      (ok (equal +shares-exact+ (pixel-rectangles (layout-result-rectangles result)))))))

(deftest use-backend-solves-on-an-exact-backend
  (with-fixtures ((osqp osqp) (qp qp))
    (let* ((layout (shares :violation :squared))
           (result (handler-bind ((acc:optimize-not-accepted
                                    (lambda (c) (opt:use-backend qp c))))
                     (solve-layout layout :backend osqp :criteria (fine-criteria layout)))))
      (ok (layout-result-accepted-p result))
      (ok (opt:solution-exact-p (layout-result-solution result)))
      (ok (equal +shares-exact+ (layout-result-rectangles result))
          "the rectangles are those of the answer that was accepted"))))

(deftest use-value-takes-another-solution
  (with-fixtures ((osqp osqp) (qp qp))
    (let* ((layout (shares :violation :squared))
           (exact (layout-result-solution (solve-layout layout :backend qp)))
           (result (handler-bind ((acc:optimize-not-accepted
                                    (lambda (c) (use-value exact c))))
                     (solve-layout layout :backend osqp :criteria (fine-criteria layout)))))
      (ok (layout-result-accepted-p result))
      (ok (eq exact (layout-result-solution result)))
      (ok (equal +shares-exact+ (layout-result-rectangles result))))))

(deftest criteria-are-an-argument
  ;; a purpose of the caller's: side panels no wider than 100. The exact answer
  ;; has c 260 wide, so it is refused, with the fact that refuses it.
  (with-fixtures ((qp qp))
    (let* ((layout (shares :violation :squared))
           (criteria (acc:extend-criteria (layout-criteria layout)
                                          :facts `((:at-most :value ,(v 'width "c") 100))))
           (condition (handler-case (solve-layout layout :backend qp :criteria criteria)
                        (acc:optimize-not-accepted (c) c))))
      (ok (typep condition 'acc:optimize-not-accepted))
      (ok (member `(:at-most :value ,(v 'width "c") 100)
                  (acc:judgement-facts (acc:optimize-not-accepted-judgement condition))
                  :test #'equal)
          "judged by the criteria given"))))
