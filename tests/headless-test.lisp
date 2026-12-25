(in-package #:ui-layout/tests)

;;; Slice UY, contract tests: sizes are view facts, and a headless run is
;;; solved, so rectangles and cores are asserted on every platform. Brief:
;;; "UY contract" (View facts, The headless solve).

;;; ---- fact names ----

(deftest-parametrize layout-fact-names
    ((key-path what name)
     ('("w" "c") :width "layout:w/c:width")
     ('("w" "c") :height "layout:w/c:height")
     ('("w" "c" "a") :natural-width "layout:w/c/a:natural-width")
     ('("w" "c" "a") :natural-height "layout:w/c/a:natural-height")
     ('("w" "c" "a") :min-width "layout:w/c/a:min-width")
     ('("w" "c" "a") :min-height "layout:w/c/a:min-height")
     ('("w" "c" "a") :max-width "layout:w/c/a:max-width")
     ('("w" "c" "a") :max-height "layout:w/c/a:max-height"))
  (ok (equal name (layout-fact-name key-path what)))
  (ok (equal (layout-fact-name key-path what)
             (format nil "layout:~A:~(~A~)" (ui:ui-path-string key-path) what))
      "the path is printed as UI-PATH-STRING prints it"))

(deftest layout-fact-name-refuses-other-kinds
  (ok (eq :content (refusal-reason (lambda () (layout-fact-name '("w" "c") :colour))))))

;;; ---- a layout from view facts, as data ----

(defun fact (key-path what value &optional (view :display))
  (list :view-fact view (layout-fact-name key-path what) value))

(deftest view-facts-give-a-layout
  (let* ((constraints '((= (left "a") 0) (= (left "b") (right "a"))))
         (facts (list (fact '("w" "c") :width 300)
                      (fact '("w" "c") :height 100)
                      (fact '("w" "c" "b") :max-height 9)
                      (fact '("w" "c" "b") :natural-width 70)
                      (fact '("w" "c" "b") :min-width 20)
                      (fact '("w" "c" "a") :natural-height 5/2)
                      (fact '("w" "other") :width 999)
                      (fact '("w" "c" "zz") :min-width 1)
                      '(:view-fact :display :theme :dark)))
         (layout (view-facts-layout constraints '("a" "b") '("w" "c") facts)))
    (ok (typep layout 'layout))
    (ok (equal '("a" "b") (layout-children layout)))
    (ok (equal constraints (layout-constraints layout)))
    (ok (eql 300 (layout-width layout)))
    (ok (eql 100 (layout-height layout)))
    (ok (equal '(("a" :natural-height 5/2)
                 ("b" :natural-width 70 :min-width 20 :max-height 9))
               (layout-content layout))
        "children in child order, sizes in the order natural, minimum, maximum,
width before height; a child without facts has no entry; other facts are not read")
    (ok (null (layout-violation layout)))
    (ok (equal '((:weak :squared))
               (layout-violation (view-facts-layout constraints '("a" "b") '("w" "c") facts
                                                    :violation '((:weak :squared))))))))

(deftest a-layout-needs-its-size-facts
  (ok (eq :size (refusal-reason
                 (lambda () (view-facts-layout nil '("a") '("w" "c")
                                               (list (fact '("w" "c") :width 300))))))
      "no height reported")
  (ok (eq :size (refusal-reason (lambda () (view-facts-layout nil nil '("w" "c") nil))))))

;;; ---- a headless run ----

(defun bench-view (model)
  "MODEL: (nav-wish side-p)."
  (destructuring-bind (wish side) model
    (let ((keys (if side '("nav" "main" "side") '("nav" "main"))))
      (ui:window
       (list (constrained
              (list (ui:text "Files" :key "nav") (ui:text "Editor" :key "main")
                    (when side (ui:text "Outline" :key "side")))
              :key "c"
              :constraints (append (row keys :gap 8 :within :self)
                                   (full-height keys)
                                   `((>= (width "main") 400)
                                     ,@(when side
                                         '((:constraint equal-sides
                                            (= (width "nav") (width "side"))
                                            :strength :medium)))
                                     (:constraint nav-wide (= (width "nav") ,wish)
                                      :strength :weak)))))
       :key "w"))))

(deftest headless-layout-reads-the-run
  (with-run (run (view-program #'bench-view '(240 t)))
    (set-facts run '("w" "c") :width 1000 :height 600)
    (set-facts run '("w" "c" "nav") :min-width 100)
    (let ((layout (lh:headless-layout run '("w" "c"))))
      (ok (typep layout 'layout))
      (ok (equal '("nav" "main" "side") (layout-children layout)))
      (ok (equal (workbench-constraints) (layout-constraints layout))
          "the constraints are the node's prop")
      (ok (eql 1000 (layout-width layout)))
      (ok (eql 600 (layout-height layout)))
      (ok (equal '(("nav" :min-width 100)) (layout-content layout)))
      (ok (equal '(("nav" 0 0 240 600) ("main" 248 0 504 600) ("side" 760 0 240 600))
                 (layout-result-rectangles (solve-layout layout)))))
    (ok (eq :squared (layout-violation (lh:headless-layout run '("w" "c") :violation :squared))))
    (ok (eq :node (refusal-reason (lambda () (lh:headless-layout run '("w")))))
        "a node that is not constrained has no layout")
    (ok (eq :node (refusal-reason (lambda () (lh:headless-layout run '("w" "nobody"))))))))

(deftest headless-layout-without-size-facts
  (with-run (run (view-program #'bench-view '(240 t)))
    (ok (eq :size (refusal-reason (lambda () (lh:headless-layout run '("w" "c"))))))))

(deftest headless-rectangles-of-a-run
  (with-run (run (view-program #'bench-view '(240 t)))
    (set-facts run '("w" "c") :width 1000 :height 600)
    (ok (equal '((("w" "c" "nav") 0 0 240 600)
                 (("w" "c" "main") 248 0 504 600)
                 (("w" "c" "side") 760 0 240 600))
               (lh:headless-rectangles run))
        "key path, left, top, width, height: relative to the container")
    ;; the view reports a new width: a fact, no message
    (set-facts run '("w" "c") :width 700)
    (ok (equal '((("w" "c" "nav") 0 0 142 600)
                 (("w" "c" "main") 150 0 400 600)
                 (("w" "c" "side") 558 0 142 600))
               (lh:headless-rectangles run)))
    ;; the program drops the side panel and wishes nav 300: at 700 main keeps
    ;; its 400, so nav gets 700 - 8 - 400 = 292
    (send-step run '(300 nil))
    (ok (equal '((("w" "c" "nav") 0 0 292 600)
                 (("w" "c" "main") 300 0 400 600))
               (lh:headless-rectangles run)))
    ;; content sizes are facts too: nav is at most 200 wide. main ends at 700,
    ;; so it takes the rest
    (set-facts run '("w" "c" "nav") :max-width 200)
    (ok (equal '((("w" "c" "nav") 0 0 200 600)
                 (("w" "c" "main") 208 0 492 600))
               (lh:headless-rectangles run)))
    (with-fixtures ((qp qp))
      (ok (equal '((("w" "c" "nav") 0 0 200 600)
                   (("w" "c" "main") 208 0 492 600))
                 (lh:headless-rectangles run :backend qp))
          "the backend is an argument"))))

(deftest headless-rectangles-of-an-infeasible-run
  (with-run (run (view-program #'bench-view '(240 t)))
    (set-facts run '("w" "c") :width 300 :height 600)
    (let ((report (infeasible-report (lambda () (lh:headless-rectangles run)))))
      (ok (typep report 'layout-report))
      (ok (equal (list :container-width 0 1 2 3 10
                       (list :lower (v 'width "nav")) (list :lower (v 'width "side")))
                 (layout-report-ids report))))
    (ok (equal '(nil)
               (values (call-continuing (lambda () (lh:headless-rectangles run)))))
        "CONTINUE: the container that cannot be solved has no rectangles")))

;;; A constrained container inside another takes its size from its solved
;;; rectangle, not from facts.
;;;   outer 400 x 200: inner fills the left 300, note the right 100
;;;   inner (300 x 200): x and y split it evenly: 150 each
(defun nested-view (model)
  (declare (ignore model))
  (ui:window
   (list (constrained
          (list (constrained
                 (list (ui:text "X" :key "x") (ui:text "Y" :key "y"))
                 :key "inner"
                 :constraints (append (row '("x" "y") :within :self)
                                      (full-height '("x" "y"))
                                      (equal-widths '("x" "y"))))
                (ui:text "Note" :key "note"))
          :key "outer"
          :constraints (append (row '("inner" "note") :within :self)
                               (full-height '("inner" "note"))
                               '((= (width "note") 100)))))
   :key "w"))

(deftest a-nested-container-takes-its-solved-size
  (with-run (run (view-program #'nested-view))
    (set-facts run '("w" "outer") :width 400 :height 200)
    (ok (equal '((("w" "outer" "inner") 0 0 300 200)
                 (("w" "outer" "note") 300 0 100 200)
                 (("w" "outer" "inner" "x") 0 0 150 200)
                 (("w" "outer" "inner" "y") 150 0 150 200))
               (lh:headless-rectangles run))
        "containers in tree order, each one's children in child order")))

;;; A session follows the run: after each commit and each fact, the layout
;;; read from the run is followed and the delta is what moved.
(deftest a-session-follows-a-run
  (with-run (run (view-program #'bench-view '(240 t)))
    (set-facts run '("w" "c") :width 1000 :height 600)
    (let ((session (make-layout-session (lh:headless-layout run '("w" "c")))))
      (update-layout session)
      (set-facts run '("w" "c") :width 700)
      (layout-session-follow session (lh:headless-layout run '("w" "c")))
      (ok (equal (multiple-value-list (update-layout session))
                 '((("nav" (0 0 240 600) (0 0 142 600))
                    ("main" (248 0 504 600) (150 0 400 600))
                    ("side" (760 0 240 600) (558 0 142 600)))
                   :optimal)))
      (send-step run '(300 nil))
      (layout-session-follow session (lh:headless-layout run '("w" "c")))
      (ok (equal (multiple-value-list (update-layout session))
                 '((("nav" (0 0 142 600) (0 0 292 600))
                    ("main" (150 0 400 600) (300 0 400 600)))
                   :optimal)))
      (ok (equal (mapcar (lambda (r) (cons (list "w" "c" (first r)) (rest r)))
                         (layout-session-rectangles session))
                 (lh:headless-rectangles run))))))
