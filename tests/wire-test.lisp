(in-package #:ui-layout/tests)

;;; Layout for a view behind a wire (ui-layout#4), over ui-wire's own two ends. Sizes
;;; go up as the wire's facts. No message of the wire brings rectangles back yet, so
;;; a second channel beside it stands in for that one, as text.

(defstruct seat
  "A view behind a wire: ui-wire's view, its connection, and the ends of the channel
that stands in for the message."
  view connection back-run back-view
  (rectangles (make-hash-table))
  (steps 0))

(defun take-seat (endpoint &rest options)
  (multiple-value-bind (run-end view-end) (ui-wire:make-memory-channel-pair)
    (multiple-value-bind (back-run back-view) (ui-wire:make-memory-channel-pair)
      (let ((seat (make-seat :view (apply #'ui-wire:make-wire-view options)
                             :connection (ui-wire:wire-accept endpoint run-end)
                             :back-run back-run :back-view back-view)))
        (ui-wire:wire-view-connect (seat-view seat) view-end)
        seat))))

(defun seat-report (seat key-path &rest plist)
  (loop for (what value) on plist by #'cddr
        do (ui-wire:wire-view-set-fact (seat-view seat) (layout-fact-name key-path what) value)))

(defun seat-answer (seats)
  "The ANSWER of view layouts whose views are SEATS."
  (lambda (view commit rectangles)
    (let ((seat (find view seats :test #'equal
                                 :key (lambda (seat)
                                        (ui-wire:wire-connection-view (seat-connection seat))))))
      (ui-wire:channel-send (seat-back-run seat)
                            (json-protocol:encode (ui-wire:wire-value (cons commit rectangles)))))))

(defun turn (seats &optional layouts)
  "One turn of the run and of every view: a round trip."
  (dolist (seat seats)
    (ui-wire:wire-pump (seat-connection seat)))
  (when layouts
    (update-view-layouts layouts))
  (dolist (seat seats)
    (ui-wire:wire-view-pump (seat-view seat))
    (loop for text = (ui-wire:channel-receive (seat-back-view seat))
          while (stringp text)
          do (destructuring-bind (commit . rectangles)
                 (ui-wire:wire-datum (json-protocol:decode text))
               (assert (<= commit (ui-wire:wire-view-commit (seat-view seat))) ()
                       "rectangles for a tree the view does not have")
               (incf (seat-steps seat))
               (loop for (handle . rectangle) in rectangles
                     do (setf (gethash handle (seat-rectangles seat)) rectangle))))))

(defun seat-rectangle (seat run key-path)
  (gethash (ui:ui-handle run key-path) (seat-rectangles seat)))

(deftest two-views-behind-a-wire
  (with-run (run (view-program #'panels-view '()))
    (let* ((endpoint (ui-wire:make-wire-endpoint run))
           (narrow (take-seat endpoint))
           (wide (take-seat endpoint))
           (unaware (take-seat endpoint))
           (seats (list narrow wide unaware)))
      (turn seats)
      (turn seats)
      (let ((layouts (make-view-layouts run (seat-answer seats))))
        (seat-report narrow '("w" "c") :width 320 :height 100)
        (seat-report wide '("w" "c") :width 1000 :height 100)
        (turn seats layouts)
        (ok (equal '(80 0 240 100) (seat-rectangle narrow run '("w" "c" "main"))))
        (ok (equal '(250 0 750 100) (seat-rectangle wide run '("w" "c" "main"))))
        (ok (zerop (seat-steps unaware)) "an end that knows nothing of it hears nothing")
        (ok (equal (ui-wire:wire-view-tree (seat-view unaware))
                   (ui-wire:wire-view-tree (seat-view wide)))
            "and every view has the same tree")
        (testing "a resize is one round trip, and no commit"
          (let ((commit (ui:ui-run-commit run)))
            (seat-report narrow '("w" "c") :width 400)
            (turn seats layouts)
            (ok (equal '(100 0 300 100) (seat-rectangle narrow run '("w" "c" "main"))))
            (ok (eql 1 (seat-steps wide)))
            (ok (eql commit (ui:ui-run-commit run)))))
        (testing "a new tree comes before its rectangles"
          (send-step run '(:gap 8))
          (turn seats layouts)
          (ok (equal '(108 0 292 100) (seat-rectangle narrow run '("w" "c" "main"))))
          (ok (equal '(258 0 742 100) (seat-rectangle wide run '("w" "c" "main")))))
        (testing "a view whose sizes cannot be is alone with it"
          (seat-report narrow '("w" "c") :width 1)
          (seat-report wide '("w" "c") :width 800)
          (turn seats layouts)
          (ok (equal '(208 0 592 100) (seat-rectangle wide run '("w" "c" "main"))))
          (ok (equal '(108 0 292 100) (seat-rectangle narrow run '("w" "c" "main"))))
          (ok (typep (second (first (view-layouts-problems
                                     layouts (ui-wire:wire-connection-view
                                              (seat-connection narrow)))))
                     'layout-infeasible)))))))

(defun wrapped-view (model)
  (declare (ignore model))
  (ui:window
   (list (constrained (list (ui:text "A long text" :key "text") (ui:text "Below" :key "below"))
                      :key "c" :constraints (stack-constraints '("text" "below"))))
   :title "W" :key "w"))

(deftest a-height-that-follows-the-width-is-a-second-round-trip
  (with-run (run (view-program #'wrapped-view nil))
    (let* ((endpoint (ui-wire:make-wire-endpoint run))
           (seat (take-seat endpoint))
           (seats (list seat)))
      (turn seats)
      (turn seats)
      (let ((layouts (make-view-layouts run (seat-answer seats))))
        (flet ((wrap ()
                 ;; a text of 600 by 20 in one line, as the view would break it
                 (let ((width (third (seat-rectangle seat run '("w" "c" "text")))))
                   (seat-report seat '("w" "c" "text")
                                :natural-height (* 20 (ceiling 600 width))))))
          (seat-report seat '("w" "c") :width 700 :height 400)
          (seat-report seat '("w" "c" "text") :natural-width 600 :natural-height 20)
          (seat-report seat '("w" "c" "below") :natural-width 60 :natural-height 20)
          (turn seats layouts)
          (ok (equal '(0 20) (subseq (seat-rectangle seat run '("w" "c" "below")) 0 2)))
          (seat-report seat '("w" "c") :width 200)
          (turn seats layouts)
          (ok (equal '(0 0 200 20) (seat-rectangle seat run '("w" "c" "text")))
              "the width at once, the height it had")
          (wrap)
          (turn seats layouts)
          (ok (equal '(0 0 200 60) (seat-rectangle seat run '("w" "c" "text"))))
          (ok (equal '(0 60) (subseq (seat-rectangle seat run '("w" "c" "below")) 0 2)))
          (wrap)
          (let ((steps (seat-steps seat)))
            (turn seats layouts)
            (ok (eql steps (seat-steps seat)) "the same height again is no answer")))))))

(deftest a-view-that-comes-back-is-told-again
  (with-run (run (view-program #'panels-view '()))
    (let* ((endpoint (ui-wire:make-wire-endpoint run))
           (seat (take-seat endpoint))
           (seats (list seat)))
      (turn seats)
      (turn seats)
      (let ((layouts (make-view-layouts run (seat-answer seats))))
        (seat-report seat '("w" "c") :width 400 :height 100)
        (turn seats layouts)
        (ui-wire:wire-connection-close (seat-connection seat))
        (turn seats layouts)
        (clrhash (seat-rectangles seat))
        (multiple-value-bind (run-end view-end) (ui-wire:make-memory-channel-pair)
          (setf (seat-connection seat) (ui-wire:wire-accept endpoint run-end))
          (ui-wire:wire-view-connect (seat-view seat) view-end))
        (turn seats layouts)
        (turn seats layouts)
        (ok (equal '(100 0 300 100) (seat-rectangle seat run '("w" "c" "main"))))))))
