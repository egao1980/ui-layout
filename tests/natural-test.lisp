(in-package #:ui-layout/tests)

;;; Slice UY2, contract tests: what one layout learns. A container of natural
;;; size, preferred content sizes, positional keys. Brief: "UY2 contract", One
;;; layout.

(deftest natural-size-is-data
  (let ((layout (make-layout :children '("a") :width :natural :height 40)))
    (ok (eq :natural (layout-width layout)))
    (ok (= 40 (layout-height layout)))
    (ok (eq :natural (layout-height (layout-with layout :height :natural))))
    (ok (= 7 (layout-width (layout-with layout :width 7))))))

(deftest natural-size-in-the-problem
  ;; the container's row becomes a wish to be small, weaker than any wish a
  ;; program writes without a weight
  (let ((constraints (getf (layout-problem (make-layout :width :natural :height 40))
                           :constraints)))
    (ok (equal `((:constraint :container-left (= ,(v 'left :self) 0))
                 (:constraint :container-top (= ,(v 'top :self) 0))
                 (:constraint :container-width (<= ,(v 'width :self) 0)
                  :strength (:weak 1/1000))
                 (:constraint :container-height (= ,(v 'height :self) 40)))
               constraints))))

(deftest natural-size-is-the-contents
  ;; two children in a row: 30 + 8 + 50 wide; the taller one's 40 high
  (let ((result (solve-layout
                 (make-layout :children '("a" "b") :width :natural :height :natural
                              :constraints (append (row '("a" "b") :gap 8 :within :self)
                                                   (align 'top '(:self "a" "b"))
                                                   (align 'bottom '(:self "a" "b")))
                              :content (list (natural "a" 30 20) (natural "b" 50 40))))))
    (ok (equal '(88 40) (layout-result-size result)))
    (ok (equal '(("a" 0 0 30 40) ("b" 38 0 50 40)) (layout-result-rectangles result)))))

(deftest natural-size-in-one-direction
  (let ((result (solve-layout
                 (make-layout :children '("a") :width 200 :height :natural
                              :constraints '((= (left "a") 0) (= (right "a") (right :self))
                                             (= (top "a") 0) (= (bottom "a") (bottom :self)))
                              :content (list (natural "a" 30 20))))))
    (ok (equal '(200 20) (layout-result-size result)))
    (ok (equal '(("a" 0 0 200 20)) (layout-result-rectangles result)))))

(deftest a-weak-wish-beats-the-wish-to-be-small
  (ok (equal '(240 10)
             (layout-result-size
              (solve-layout
               (make-layout :children '("a") :width :natural :height 10
                            :constraints '((= (left "a") 0) (= (right "a") (right :self))
                                           (= (top "a") 0) (= (height "a") 10)
                                           (:constraint wide (= (width "a") 240)
                                            :strength :weak))))))))

(deftest result-size-of-a-fixed-and-of-an-infeasible-layout
  (ok (equal '(500 600)
             (layout-result-size (solve-layout (make-layout :width 500 :height 600)))))
  (ok (null (layout-result-size
             (first (call-continuing (lambda () (solve-layout (cramped)))))))))

(deftest an-impossible-natural-layout-is-reported
  ;; the wish to be small is never part of a core
  (let ((report (check-layout
                 (make-layout :children '("a") :width :natural :height :natural
                              :constraints '((:constraint big (>= (width "a") 300))
                                             (:constraint small (<= (width "a") 200)))))))
    (ok (equal '(big small) (layout-report-ids report)))))

(deftest a-session-of-natural-size
  (let ((session (make-layout-session
                  (make-layout :children '("a") :width 100 :height 20
                               :constraints '((= (left "a") 0) (= (right "a") (right :self))
                                              (= (top "a") 0) (= (bottom "a") (bottom :self)))
                               :content (list (natural "a" 30 20))))))
    (ok (null (layout-session-size session)))
    (update-layout session)
    (ok (equal '(100 20) (layout-session-size session)))
    (layout-resize session :natural 20)
    (ok (equal '(("a" (0 0 100 20) (0 0 30 20))) (update-layout session)))
    (ok (equal '(30 20) (layout-session-size session)))
    (layout-resize session 50 20)
    (ok (equal '(("a" (0 0 30 20) (0 0 50 20))) (update-layout session)))))

;;; ---- preferred sizes ----

(deftest preferred-rows
  (ok (equal `((:constraint ,(layout-content-id :prefer-width "a")
                (>= ,(v 'width "a") 90) :strength :medium)
               (:constraint ,(layout-content-id :ease-width "a")
                (<= ,(v 'width "a") 90) :strength (:weak 1/1000))
               (:constraint ,(layout-content-id :prefer-height "a")
                (>= ,(v 'height "a") 20) :strength :medium)
               (:constraint ,(layout-content-id :ease-height "a")
                (<= ,(v 'height "a") 20) :strength (:weak 1/1000)))
             (nthcdr 4 (getf (layout-problem
                              (make-layout :children '("a") :width 1 :height 1
                                           :content '(("a" :preferred-height 20
                                                       :preferred-width 90))))
                             :constraints)))))

(deftest a-preferred-size-gives-way-before-a-natural-one
  ;; 100 for two children that want 80 each: the preferred one gives way,
  ;; whichever side it is on
  (flet ((widths (a b)
           (mapcar #'fourth
                   (solved '("a" "b")
                           (append (row '("a" "b") :within :self) (align 'top '(:self "a" "b")))
                           100 10
                           (list "a" a 80 :natural-height 10)
                           (list "b" b 80 :natural-height 10)))))
    (ok (equal '(20 80) (widths :preferred-width :natural-width)))
    (ok (equal '(80 20) (widths :natural-width :preferred-width)))))

(deftest a-preferred-size-takes-what-is-left
  (flet ((widths (a b)
           (mapcar #'fourth
                   (solved '("a" "b")
                           (append (row '("a" "b") :within :self) (align 'top '(:self "a" "b")))
                           200 10
                           (list "a" a 80 :natural-height 10)
                           (list "b" b 80 :natural-height 10)))))
    (ok (equal '(120 80) (widths :preferred-width :natural-width)))
    (ok (equal '(80 120) (widths :natural-width :preferred-width)))))

(deftest-parametrize preferred-and-natural-in-one-direction-are-refused
    ((sizes) :ids ("width" "height")
     ('(:preferred-width 1 :natural-width 1))
     ('(:natural-height 1 :preferred-height 1)))
  ;; each alone is taken
  (ok (make-layout :children '("a") :width 1 :height 1
                   :content (list (list "a" (first sizes) 1))))
  (ok (make-layout :children '("a") :width 1 :height 1
                   :content (list (list "a" (third sizes) 1))))
  (ok (eq :content (refusal-reason
                    (lambda ()
                      (make-layout :children '("a") :width 1 :height 1
                                   :content (list (cons "a" sizes))))))))

;;; ---- positional keys: the effective key ui-protocol gives an unkeyed child ----

(deftest positional-keys-are-subjects
  (ok (equal '(((ui:text 0) 0 0 30 10) ("b" 34 0 66 10))
             (solved '((ui:text 0) "b")
                     (append (row '((ui:text 0) "b") :gap 4 :within :self)
                             (align 'top '(:self (ui:text 0) "b"))
                             (list '(= (width (ui:text 0)) 30)))
                     100 10
                     '((ui:text 0) :natural-height 10) '("b" :natural-height 10)))))

(deftest positional-keys-have-a-text
  (ok (string= "TEXT#0.left" (symbol-name (layout-variable 'left '(ui:text 0)))))
  (ok (eq :children (refusal-reason
                     (lambda ()
                       (make-layout :children '((ui:text 0) "TEXT#0") :width 1 :height 1)))))
  (let ((report (check-layout
                 (make-layout :children '((ui:text 0)) :width 10 :height 10
                              :constraints '((:constraint wide (= (width (ui:text 0)) -1)))))))
    (ok (search "wide: (= (width (text 0)) -1)" (layout-report-text report)))))

(deftest-parametrize not-positional-keys
    ((key) :ids ("string" "negative" "three" "keyword" "nil" "dotted")
     ('("a" 0)) ('(ui:text -1)) ('(ui:text 0 1)) ('(:text 0)) ('(nil 0)) ('(ui:text . 0)))
  (ok (make-layout :children '((ui:text 0)) :width 1 :height 1))
  (ok (eq :children (refusal-reason
                     (lambda ()
                       (make-layout :children (list key) :width 1 :height 1))))))
