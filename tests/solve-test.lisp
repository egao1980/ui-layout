(in-package #:ui-layout/tests)

;;; Slice UY, contract tests: solving a layout exactly. The default backend is
;;; Cassowary; every expected rectangle is an exact rational, worked out by
;;; hand in the comments. Brief: "UY contract" (Solving, Strengths).

(deftest default-backend-is-cassowary
  (ok (typep *layout-backend* 'optimize-backend-cassowary:cassowary-backend))
  (ok (subsetp '(:exact :strengths :sessions) (opt:backend-capabilities *layout-backend*))))

;;; Three panels in a row with gaps of 8, full height. main is at least 400
;;; (required), the sides are equal (:medium), nav wishes 240 (:weak).
;;;   1000: nav 240, side 240, main 1000 - 16 - 480 = 504
;;;    700: main 400 is required, the sides stay equal: (700 - 16 - 400) / 2 = 142,
;;;         so the weak wish gives way first
;;;    561: sides (561 - 416) / 2 = 145/2
;;;    416: sides 0
(deftest-parametrize strengths-give-way-in-order
    ((width rectangles)
     (1000 '(("nav" 0 0 240 600) ("main" 248 0 504 600) ("side" 760 0 240 600)))
     (700 '(("nav" 0 0 142 600) ("main" 150 0 400 600) ("side" 558 0 142 600)))
     (561 '(("nav" 0 0 145/2 600) ("main" 161/2 0 400 600) ("side" 977/2 0 145/2 600)))
     (416 '(("nav" 0 0 0 600) ("main" 8 0 400 600) ("side" 416 0 0 600))))
  (let ((result (solve-layout (workbench width))))
    (ok (eq :optimal (layout-result-status result)))
    (ok (equal rectangles (layout-result-rectangles result)))))

;;; One panel, pinned but for its width, which three wishes pull at.
(defun pulled (&rest wishes)
  (make-layout :children '("a") :width 500 :height 50
               :constraints (append '((= (left "a") 0) (= (top "a") 0)
                                      (= (height "a") (height :self)))
                                    wishes)))

(deftest-parametrize a-level-beats-every-weaker-one
    ((wishes width)
     :ids ("strong" "medium" "weak" "weights" "weight-against-level" "required")
     ('((:constraint s (= (width "a") 100) :strength :strong)
        (:constraint m (= (width "a") 200) :strength :medium)
        (:constraint w (= (width "a") 300) :strength :weak))
      100)
     ('((:constraint m (= (width "a") 200) :strength :medium)
        (:constraint w (= (width "a") 300) :strength :weak))
      200)
     ('((:constraint w (= (width "a") 300) :strength :weak))
      300)
     ;; inside a level weights compare: 3|w - 100| + |w - 200| is least at 100
     ('((:constraint heavy (= (width "a") 100) :strength (:weak 3))
        (:constraint light (= (width "a") 200) :strength :weak))
      100)
     ;; no weight outweighs a stronger level
     ('((:constraint m (= (width "a") 200) :strength :medium)
        (:constraint heavy (= (width "a") 300) :strength (:weak 1000000)))
      200)
     ('((= (width "a") 50)
        (:constraint s (= (width "a") 100) :strength :strong))
      50))
  (ok (equal `(("a" 0 0 ,width 50))
             (layout-result-rectangles (solve-layout (apply #'pulled wishes))))))

;;; Shorthands and helpers as geometry, in a 400 x 300 container.
;;;   box: 16:9, 160 wide -> 90 high, centred: left (400 - 160) / 2 = 120,
;;;        top (300 - 90) / 2 = 105
;;;   bar: below box with a gap of 10: top 205; as wide as box and left-aligned
;;;        with it; its bottom is the container's: height 300 - 205 = 95
(deftest shorthands-as-geometry
  (let* ((layout (make-layout
                  :children '("box" "bar") :width 400 :height 300
                  :constraints (append (aspect "box" 16/9)
                                       '((= (width "box") 160)
                                         (= (center-x "box") (center-x :self))
                                         (= (center-y "box") (center-y :self)))
                                       (column '("box" "bar") :gap 10)
                                       (equal-widths '("box" "bar"))
                                       (align 'left '("box" "bar"))
                                       '((= (bottom "bar") (bottom :self))))))
         (result (solve-layout layout)))
    (ok (equal '(("box" 120 105 160 90) ("bar" 120 205 160 95))
               (layout-result-rectangles result)))))

(deftest result-readers
  (let* ((layout (workbench 1000))
         (result (solve-layout layout)))
    (ok (typep result 'layout-result))
    (ok (eq layout (layout-result-layout result)))
    (ok (eq :optimal (layout-result-status result)))
    (ok (equal '(0 0 240 600) (layout-result-rectangle result "nav")))
    (ok (equal '(760 0 240 600) (layout-result-rectangle result "side")))
    (ok (null (layout-result-rectangle result "nobody")))
    (ok (null (layout-result-report result)))
    (let ((solution (layout-result-solution result)))
      (ok (eq :optimal (opt:solution-status solution)))
      (ok (opt:solution-exact-p solution))
      (ok (eql 504 (opt:solution-value solution (v 'width "main")))
          "the solution is optimize-protocol's, over the problem's variables")
      (ok (eql 1000 (opt:solution-value solution (v 'width :self)))))))

(deftest an-exact-answer-is-judged-and-accepted
  (let* ((result (solve-layout (workbench 1000)))
         (judgement (layout-result-judgement result)))
    (ok (layout-result-accepted-p result))
    (ok (typep judgement 'acc:judgement))
    (ok (acc:judgement-accepted-p judgement))
    (ok (eq :optimal (acc:judgement-status judgement)))
    (ok (member '(:accuracy 0) (acc:judgement-facts judgement) :test #'equal)
        "an exact answer is a point")
    (ok (member '(:accuracy-limit 1/2000) (acc:judgement-facts judgement) :test #'equal)
        "judged by the layout's criteria")))

(deftest backend-is-an-argument
  (with-fixtures ((qp qp))
    (ok (equal '(("nav" 0 0 142 600) ("main" 150 0 400 600) ("side" 558 0 142 600))
               (layout-result-rectangles (solve-layout (workbench 700) :backend qp)))
        "absolute wishes on the exact QP backend, through the protocol's stages")
    (let ((*layout-backend* qp))
      (ok (equal '(("nav" 0 0 142 600) ("main" 150 0 400 600) ("side" 558 0 142 600))
                 (layout-result-rectangles (solve-layout (workbench 700))))
          "*LAYOUT-BACKEND* is the default"))))

(deftest an-empty-layout-solves
  (let ((result (solve-layout (make-layout :width 10 :height 10))))
    (ok (eq :optimal (layout-result-status result)))
    (ok (null (layout-result-rectangles result)))))

(deftest-parametrize pixel-rectangles-round-edges
    ((rectangles grid expected)
     :ids ("integers" "edges-not-sizes" "half-to-even" "grid")
     ('(("a" 0 0 240 600)) 1 '(("a" 0 0 240 600)))
     ;; the edges 0, 100/3, 200/3, 100 round to 0, 33, 67, 100: neighbours
     ;; still touch and the row still fills 100
     ('(("a" 0 0 100/3 10) ("b" 100/3 0 100/3 10) ("c" 200/3 0 100/3 10)) 1
      '(("a" 0 0 33 10) ("b" 33 0 34 10) ("c" 67 0 33 10)))
     ;; a half goes to the even neighbour, as CL:ROUND does: the edges 1/2, 5/2
     ;; and 3/2, 7/2 round to 0, 2 and 2, 4
     ('(("a" 1/2 3/2 2 2)) 1 '(("a" 0 2 2 2)))
     ;; a grid of 8: the edges 3, 13 and 13, 23 round to 0, 16 and 16, 24
     ('(("a" 3 13 10 10)) 8 '(("a" 0 16 16 8))))
  (ok (equal expected (pixel-rectangles rectangles :grid grid))))
