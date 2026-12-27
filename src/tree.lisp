(in-package #:ui-layout)

;;; A tree of boxes and its rectangles (brief: "UY2 contract", The tree).
;;;
;;; Each container is a layout of its own, solved for one question at a time
;;; (ASK): how wide it wants to be and must be, how wide its children get at a
;;; width, how high it wants to be and must be at that width, where its children
;;; are. An answer is a function of what the question says, so it is kept with
;;; it, and a question that was asked in the update before is not solved again.
;;;
;;; Where the backend tells how an answer moves with the width of the container
;;; (OPTIMIZE-PROTOCOL:SOLVE-RANGE), that is kept too, and the same question at
;;; another width in the range is answered from it: the very numbers a solve
;;; would give. Everything else a question says must be the same.
;;;
;;; An update makes a new tree of RECORDs, one per box, that takes over the
;;; answers it needs from the records of the update before. The tree's visible
;;; state changes only when the whole update has succeeded.

(define-condition layout-tree-infeasible (layout-infeasible)
  ((path :initarg :path :reader layout-tree-infeasible-path))
  (:report (lambda (c s)
             (write-string "container " s)
             (write-datum (layout-tree-infeasible-path c) s)
             (terpri s)
             (write-string (layout-report-text (layout-infeasible-report c)) s)))
  (:documentation "A container of a tree cannot be laid out. PATH names it."))

(defclass layout-tree ()
  ((box :initarg :box :accessor tree-box :reader layout-tree-box
        :documentation "The box the tree lays out.")
   (width :initarg :width :accessor tree-width
          :documentation "The window's width, a rational or :NATURAL.")
   (height :initarg :height :accessor tree-height
           :documentation "The window's height, a rational or :NATURAL.")
   (facts :initarg :facts :accessor tree-facts
          :documentation "The facts the rules of every box read.")
   (measure :initarg :measure :reader tree-measure
            :documentation "The measurer (DATUM WIDTH) -> width, height; or NIL.")
   (grid :initarg :grid :reader tree-grid
         :documentation "The unit of the rectangles, a rational; NIL: exact.")
   (backend :initarg :backend :reader tree-backend
            :documentation "The optimize-protocol backend.")
   (offsets :initform '() :accessor tree-offsets
            :documentation "((PATH X Y) ...), the offsets set by scrolling.")
   (status :initform nil :accessor tree-status :reader layout-tree-status
           :documentation "The status of the last update; NIL before the first.")
   (report :initform nil :accessor tree-report
           :documentation "The report of the last update when it was infeasible.")
   (report-path :initform nil :accessor tree-report-path
                :documentation "The path of the container REPORT is about.")
   (classes :initform '() :accessor tree-classes
            :documentation "The classes of the window in the last feasible update,
of every breakpoints in the tree.")
   (last :initform nil :accessor tree-last
         :documentation "The root record of the last feasible update, or NIL.")
   (unfinished :initform nil :accessor tree-unfinished
               :documentation "The root record of an update after it that did not
finish, kept for its answers, or NIL."))
  (:documentation "A tree of boxes laid out in a window, following changes."))

(defmethod print-object ((tree layout-tree) stream)
  (print-unreadable-object (tree stream :type t :identity t)
    (format stream "~A x ~A, ~A" (tree-width tree) (tree-height tree) (tree-status tree))))

;;; ---- the window ----

(defun check-measurable (box measure)
  "Refuse a measured box when there is no measurer."
  (unless measure
    (some-box (lambda (box)
                (when (box-measured box)
                  (refuse (box-measured box) :measure)))
              box)))

(defun check-window (box width height)
  "Refuse a :NATURAL WIDTH or HEIGHT for which BOX or a box below it has
breakpoints: rules read the window, wherever they stand."
  (some-box (lambda (box)
              (check-classed-sizes (box-rulesets box) (list width height))
              nil)
            box))

(defun make-layout-tree (box &key (width :natural) (height :natural) measure (grid 1)
                               (backend *layout-backend*) facts)
  "A tree of BOX in a window of WIDTH by HEIGHT, each a non-negative real or
:NATURAL. MEASURE is the measurer, a function (DATUM WIDTH) -> width, height,
WIDTH NIL for no bound. Every number of a rectangle is a multiple of GRID; NIL:
exact. FACTS are ground facts for the rules of every box, which read the classes
of the window. It does not solve: UPDATE-LAYOUT-TREE does."
  (check-type box box)
  (check-type measure (or function symbol))
  (unless (or (null grid) (and (realp grid) (plusp grid)))
    (refuse grid :size))
  (check-measurable box measure)
  (let ((width (check-container-size width))
        (height (check-container-size height)))
    (check-window box width height)
    (make-instance 'layout-tree :box box
                                :width width
                                :height height
                                :facts (check-facts facts)
                                :measure measure :grid (and grid (rational grid))
                                :backend backend)))

(defun layout-tree-resize (tree width height)
  "The window's size from the next update on. -> T"
  (let ((width (check-container-size width))
        (height (check-container-size height)))
    (check-window (tree-box tree) width height)
    (setf (tree-width tree) width
          (tree-height tree) height)
    t))

(defun layout-tree-facts (tree)
  "The facts the rules of TREE's boxes read beside their own. A fresh list."
  (fresh (tree-facts tree)))

(defun layout-tree-assume (tree facts)
  "FACTS take the place of TREE's facts from the next update on. -> T"
  (setf (tree-facts tree) (check-facts facts))
  t)

(defun scrolling-box (tree path)
  "The scrolling box of TREE at PATH, or NIL."
  (let ((box (box-at (list (tree-box tree)) path)))
    (and box (box-scroll box) box)))

(defun layout-tree-follow (tree box)
  "TREE lays out BOX from the next update on. The offset of a path that does
not scroll in BOX is dropped. -> T"
  (check-type box box)
  (check-measurable box (tree-measure tree))
  (check-window box (tree-width tree) (tree-height tree))
  (setf (tree-box tree) box
        (tree-offsets tree) (remove-if-not (lambda (offset)
                                             (scrolling-box tree (first offset)))
                                           (tree-offsets tree)))
  t)

(defun layout-tree-offset (tree path)
  "(X Y) of the scrolling box at PATH, or NIL when there is none."
  (when (scrolling-box tree path)
    (copy-list (or (rest (assoc path (tree-offsets tree) :test #'equal)) '(0 0)))))

(defun layout-tree-scroll (tree path x y)
  "The offset of the scrolling box at PATH from the next update on, as given:
it is not clamped. -> T"
  (unless (scrolling-box tree path)
    (refuse path :scroll))
  (unless (and (realp x) (realp y))
    (refuse (list x y) :offset))
  (setf (tree-offsets tree)
        (cons (list (copy-tree path) (rational x) (rational y))
              (remove path (tree-offsets tree) :key #'first :test #'equal)))
  t)

;;; ---- the grid ----

(defun round-up (size grid)
  (if grid (* grid (ceiling size grid)) size))

(defun round-up-if (holds size grid)
  "SIZE rounded up to GRID; SIZE as it is when the function HOLDS answers NIL for
the rounded size. A box with a maximum in it may not grow."
  (let ((rounded (round-up size grid)))
    (if (or (= rounded size) (funcall holds rounded))
        rounded
        size)))

(defun round-down (size grid)
  (if grid (* grid (floor size grid)) size))

(defun grid-rectangle (left top width height grid)
  "The rectangle with each edge on the nearest multiple of GRID, half up. Edges
at one place stay at one place."
  (flet ((edge (place) (if grid (* grid (floor (+ (/ place grid) 1/2))) place)))
    (let ((x (edge left)) (y (edge top)))
      (list x y (- (edge (+ left width)) x) (- (edge (+ top height)) y)))))

;;; ---- records ----

(defstruct (record (:constructor make-record (tree box path children sources decision))
                   (:copier nil)
                   (:predicate nil))
  "What one update finds out about BOX at PATH."
  (tree nil :read-only t)
  (box nil :read-only t)
  (path nil :read-only t)
  (children nil :read-only t)           ; records, in order
  sources   ; the records of this path before: last, unfinished; each may be NIL
  (decision nil :read-only t)           ; which constraints apply; NIL for a leaf
  (answers '())                         ; ((QUESTION . ANSWER) ...), for the next update
  (known '())                           ; what is worked out from them, for this one
  (placed nil)                          ; (WIDTH HEIGHT CONTENTS VIEWPORT) its children are placed in
  rectangle                             ; in window coordinates, on the grid
  extent)                               ; of what a scrolling box holds

(defmethod print-object ((record record) stream)
  (print-unreadable-object (record stream :type t)
    (prin1 (record-path record) stream)))

(defun record-key (record)
  (first (last (record-path record))))

(defun child-record (record key position)
  "The child of RECORD with KEY, probably at POSITION; or NIL."
  (when record
    (flet ((named-p (child) (equal key (record-key child))))
      (let ((there (nth position (record-children record))))
        (if (and there (named-p there))
            there
            (find-if #'named-p (record-children record)))))))

(defun box-decision (tree box sources)
  "Which constraints of BOX apply in TREE as it stands: its rules read the window
and the facts of TREE. What the records SOURCES found out is not asked again."
  (decide (box-constraints box) (box-rulesets box) (box-keys (box-children box))
          (tree-facts tree) (list (tree-width tree) (tree-height tree))
          :before (tree-classes tree)
          :pool (loop for source in sources
                      for decision = (and source (record-decision source))
                      when decision append (decision-rulings decision))))

(defun box-record (tree box path sources)
  "The record of BOX at PATH, with the records of the boxes below it."
  (make-record tree box path
               (loop for child in (box-children box)
                     for key in (box-keys (box-children box))
                     for position from 0
                     collect (box-record tree child (append path (list key))
                                         (loop for source in sources
                                               collect (child-record source key position))))
               sources
               (and (box-container-p box) (box-decision tree box sources))))

(defun root-record (tree)
  (let ((path (box-keys (list (tree-box tree)))))
    (box-record tree (tree-box tree) path
                (loop for source in (list (tree-last tree) (tree-unfinished tree))
                      collect (and source (equal path (record-path source)) source)))))

(defun map-records (function record)
  "Call FUNCTION on RECORD and the records below it, in tree order."
  (funcall function record)
  (dolist (child (record-children record))
    (map-records function child)))

(defun release (record)
  "Let go of what the records from RECORD on needed only during their update."
  (map-records (lambda (record)
                 (setf (record-sources record) '()
                       (record-known record) '()))
               record))

(defun remembered (record question answer)
  "The answer to QUESTION, data compared with EQUAL: kept from this update or
from the ones RECORD comes from, else what the function ANSWER answers."
  (flet ((kept (record)
           (and record (assoc question (record-answers record) :test #'equal))))
    (cdr (or (kept record)
             (let ((entry (or (some #'kept (record-sources record))
                              (cons question (funcall answer)))))
               (push entry (record-answers record))
               entry)))))

(defun known (record what compute)
  "What the function COMPUTE answers for WHAT, computed once in an update.
Without this the work would multiply with the depth of the tree."
  (cdr (or (assoc what (record-known record) :test #'equal)
           (let ((entry (cons what (funcall compute))))
             (push entry (record-known record))
             entry))))

;;; ---- questions to the measurer and to the solver ----

(defun measured-size (record width)
  "(WIDTH HEIGHT) the measurer gives the datum of RECORD's box at WIDTH, rounded
down to the grid, or for no bound when WIDTH is NIL."
  (let* ((tree (record-tree record))
         (datum (box-measured (record-box record)))
         (width (and width (round-down width (tree-grid tree)))))
    (remembered record (list :measure datum width)
                (lambda ()
                  (let ((size (multiple-value-list
                               (funcall (tree-measure tree) datum width))))
                    (unless (and (<= 2 (length size))
                                 (every (lambda (number)
                                          (and (realp number) (not (minusp number))))
                                        (subseq size 0 2)))
                      (refuse (list datum width size) :measure))
                    (mapcar #'rational (subseq size 0 2)))))))

(defun required-problem (layout size-id)
  "The problem of the smallest size, in the direction of the container row
SIZE-ID, at which the required rows of LAYOUT hold. The rows keep their ids."
  (apply #'optimize-protocol:make-problem
         (problem-plist (layout-variables layout)
                        (remove-if (lambda (row)
                                     (and (getf (row-options row) :strength)
                                          (not (eq size-id (row-id row)))))
                                   (layout-rows layout))
                        nil)))

(defstruct (motion (:constructor make-motion (width low high slopes))
                   (:copier nil)
                   (:predicate nil))
  "How an answer moves with the width of its container: from what it is at WIDTH,
by each number of SLOPES, data of the answer's shape, for each unit, at every
width between LOW and HIGH, both excluded; NIL is no end."
  (width 0 :type rational :read-only t)
  (low nil :type (or null rational) :read-only t)
  (high nil :type (or null rational) :read-only t)
  (slopes '() :read-only t))

(defstruct (answer (:constructor make-answer (content motion))
                   (:copier nil))
  "What a record keeps of a solved question: the CONTENT, and its MOTION or NIL."
  (content '() :read-only t)
  (motion nil :read-only t))

(defmethod print-object ((answer answer) stream)
  (print-unreadable-object (answer stream :type t)
    (format stream "~(~A~)~:[~;, moves with the width~]"
            (first (answer-content answer)) (answer-motion answer))))

(defun feasible-answer-p (kept)
  "True when KEPT, what a record keeps of a question, is an answer that is
:FEASIBLE and not known to be the best."
  (and (answer-p kept) (eq :feasible (first (answer-content kept)))))

(defun moved-content (answer width)
  "The content of ANSWER, which moves with the width, at WIDTH."
  (let* ((motion (answer-motion answer))
         (distance (- width (motion-width motion))))
    (destructuring-bind (status size . rectangles) (answer-content answer)
      (destructuring-bind (size-slopes . slopes) (rest (motion-slopes motion))
        (flet ((moved (numbers slopes)
                 (loop for number in numbers
                       for slope in slopes
                       collect (+ number (* distance slope)))))
          (list* status (moved size size-slopes)
                 (loop for (key . numbers) in rectangles
                       for (nil . number-slopes) in slopes
                       collect (cons key (moved numbers number-slopes)))))))))

(defun same-but-width-p (question other)
  "True when QUESTION and OTHER, as TRY writes them, differ at most in the width."
  (loop for part in question
        for other-part in other
        for position from 0
        always (or (= position 2) (equal part other-part))))

(defun answer-from-another-width (record question)
  "The answer to QUESTION, as TRY writes it, when RECORD or one it comes from has
the answer to the same question at another width and knows that it holds at this
one too; else NIL."
  (let ((width (third question)))
    (flet ((moved (entry)
             (destructuring-bind (asked . answer) entry
               (let ((motion (and (answer-p answer) (answer-motion answer))))
                 (when (and motion
                            (or (null (motion-low motion)) (< (motion-low motion) width))
                            (or (null (motion-high motion)) (< width (motion-high motion)))
                            (same-but-width-p question asked))
                   (make-answer (moved-content answer width)
                                (make-motion width (motion-low motion) (motion-high motion)
                                             (motion-slopes motion))))))))
      (unless (eq :natural width)
        (loop for source in (cons record (record-sources record))
                thereis (and source (some #'moved (record-answers source))))))))

(defun solve-content (record question width height contents viewport)
  "-> what TRY keeps: the ANSWER of the layout in RECORD's box, (STATUS (WIDTH
HEIGHT) . RECTANGLES) or (:infeasible LAYOUT PROBLEM), and how it moves with
WIDTH where the backend tells. Any other status ends the update: it is thrown to
the tree, with NIL before it."
  (let* ((tree (record-tree record))
         (layout (build-layout (record-decision record) (mapcar #'first contents)
                               (check-container-size width) (check-container-size height)
                               contents nil viewport))
         (problem (case question
                    (:least-width (required-problem layout :container-width))
                    (:least-height (required-problem layout :container-height))
                    (t (layout-solver-problem layout)))))
    (multiple-value-bind (solution range)
        (if (eq :natural width)
            (optimize-protocol:solve problem :backend (tree-backend tree))
            (optimize-protocol:solve-range problem :container-width
                                           :backend (tree-backend tree)))
      (let ((status (optimize-protocol:solution-status solution)))
        (flet ((content (value)
                 (list* status (container-size value) (layout-rectangles layout value))))
          (case status
            ((:optimal :feasible)
             ;; an answer that is not exact is judged, as SOLVE-LAYOUT's is
             (let ((answer (if (optimize-protocol:solution-exact-p solution)
                               solution
                               (values (optimize-protocol/acceptance:accept
                                        solution
                                        :criteria (layout-criteria
                                                   layout :grid (or (tree-grid tree) 1)))))))
               (make-answer
                (content (lambda (variable) (optimize-protocol:solution-value answer variable)))
                (when range
                  (destructuring-bind (&key low high slopes) range
                    (make-motion width
                                 (and low (+ width low))
                                 (and high (+ width high))
                                 (content (lambda (variable)
                                            (cdr (assoc variable slopes))))))))))
            (:infeasible (make-answer (list status layout problem) nil))
            (t (throw tree (values nil status nil nil)))))))))

(defun try (record question width height contents viewport)
  "The content of SOLVE-CONTENT's answer, solved only when something it depends
on is new, and not for a width at which an answer kept is known to hold. Of the
rules it depends on the constraints that apply, not on why they do."
  (let ((asked (list question (decision-key (record-decision record))
                     width height contents viewport)))
    (answer-content
     (remembered record asked
                 (lambda ()
                   (or (answer-from-another-width record asked)
                       (solve-content record question width height contents viewport)))))))

(defun ask (record question width height contents viewport)
  "The answer of TRY. A layout that cannot hold ends the update: it throws to the
tree NIL, the status, the report and the path. The answer may be an earlier
update's; the report is about the rules and facts of this one."
  (let ((answer (try record question width height contents viewport))
        (tree (record-tree record)))
    (if (eq :infeasible (first answer))
        (destructuring-bind (status layout problem) answer
          (throw tree (values nil status
                              (make-report (layout-deciding layout (record-decision record))
                                           (values (optimize-protocol:infeasible-core
                                                    problem
                                                    :backend (tree-backend tree))))
                              (record-path record))))
        answer)))

(defun viewport (record width height)
  "What the constraints of RECORD's box read as its viewport when the box is WIDTH
by HEIGHT, each a size or :NATURAL. NIL when they read none: then a new viewport
is no new question."
  (let ((box (record-box record)))
    (when (and (box-scroll box)
               (known record :reads-viewport
                      (lambda ()
                        (reads-viewport-p (record-decision record)
                                          (mapcar #'record-key (record-children record))))))
      (list (and (box-scrolls-p box :width) width)
            (and (box-scrolls-p box :height) height)))))

(defun viewport-across (viewport)
  "VIEWPORT before heights are known."
  (and viewport (list (first viewport) (and (second viewport) :natural))))

(defun content-size-on-grid (holds size room grid)
  "SIZE, that of what a box holds, rounded up as ROUND-UP-IF does it; but what fits
in the viewport's ROOM is not rounded out of it, or it would scroll by less than a
pixel."
  (if (and (realp room) (<= size room) (< room (round-up size grid)))
      size
      (round-up-if holds size grid)))

;;; ---- the viewport of a scrolling box ----
;;;
;;; Two things keep a layout from chasing itself. What a box reports to its
;;; container is worked out before the container gives it a size, with a viewport
;;; that is as small as the constraints allow (:NATURAL). And what the box holds is
;;; laid out once, in the viewport it was given, which nothing in it can change.

;;; ---- what a box reports ----

(defparameter +size-kinds+
  '((:width :natural-width :preferred-width :min-width :max-width)
    (:height :natural-height :preferred-height :min-height :max-height))
  "The content sizes of each direction: natural, preferred, minimum, maximum.")

(defun reported-sizes (record direction &key size minimum (holds (constantly t)))
  "The content sizes RECORD's box reports in DIRECTION, a plist, each rounded up
to the grid unless the box cannot be laid out at the rounded size: HOLDS is a
function of a size that tells. The functions SIZE and MINIMUM compute what the
box does not state; without them only what is stated is reported."
  (destructuring-bind (natural preferred min max) (rest (assoc direction +size-kinds+))
    (let* ((box (record-box record))
           (content (box-content box))
           (stated (or (getf content natural) (getf content preferred)))
           (gives-way (or (getf content preferred)
                          (box-flexible-p box direction)
                          (box-scrolls-p box direction)
                          ;; a measured text can wrap
                          (and (not stated) (eq direction :width) (box-measured box)))))
      (loop for (kind value) in (list (list (if gives-way preferred natural)
                                            (or stated (and size (funcall size))))
                                      (list min
                                            (or (getf content min)
                                                (and minimum (funcall minimum))))
                                      (list max (getf content max)))
            when value
              collect kind
              and collect (round-up-if holds (rational value)
                                       (tree-grid (record-tree record)))))))

(defun reported-size (sizes direction)
  "The size a window takes from SIZES: the natural or preferred one, not below
the minimum and not above the maximum."
  (destructuring-bind (natural preferred min max) (rest (assoc direction +size-kinds+))
    (let ((size (or (getf sizes natural) (getf sizes preferred))))
      (max (getf sizes min 0)
           (min size (getf sizes max size))))))

(defun least-contents (contents)
  "CONTENTS with the minima and maxima only."
  (loop for (key . sizes) in contents
        collect (cons key (loop for (kind value) on sizes by #'cddr
                                when (member kind '(:min-width :max-width
                                                    :min-height :max-height))
                                  collect kind and collect value))))

(defun width-sizes (record)
  "What RECORD's box reports as its width."
  (known record :width
         (lambda ()
           (let ((box (record-box record)))
             (reported-sizes
              record :width
              :size (lambda ()
                      (cond ((box-measured box) (first (measured-size record nil)))
                            ((box-container-p box) (natural-content-width record (viewport record :natural :natural)))
                            (t 0)))
              :minimum (and (box-container-p box)
                            (not (box-scrolls-p box :width))
                            (lambda ()
                              (first (second (ask record :least-width :natural :natural
                                                  (least-contents (width-contents record))
                                                  (viewport record :natural :natural))))))
              :holds (lambda (width) (width-holds-p record width)))))))

(defun height-sizes (record width)
  "What RECORD's box reports as its height when it is WIDTH wide."
  (known record (list :height width)
         (lambda ()
           (let ((box (record-box record)))
             (reported-sizes
              record :height
              :size (lambda ()
                      (cond ((box-measured box) (second (measured-size record width)))
                            ((box-container-p box)
                             (natural-content-height record (content-width record width)
                                                     (viewport record width :natural)))
                            (t 0)))
              :minimum (and (box-container-p box)
                            (not (box-scrolls-p box :height))
                            (lambda ()
                              (let ((viewport (viewport record width :natural))
                                    (width (content-width record width)))
                                (second (second (ask record :least-height width :natural
                                                     (least-contents (all-contents record width viewport))
                                                     viewport))))))
              :holds (lambda (height) (height-holds-p record width height)))))))

;;; ---- the layout inside a box ----

(defun width-contents (record)
  "The content sizes of the children for laying out widths: what they report as
their width, and the heights they state."
  (known record :width-contents
         (lambda ()
           (loop for child in (record-children record)
                 collect (cons (record-key child)
                               (append (width-sizes child)
                                       (reported-sizes child :height)))))))

(defun natural-content-width (record viewport)
  "The natural width of what is in RECORD's box, on the grid if it holds there."
  (content-size-on-grid (lambda (width) (content-width-holds-p record width viewport))
                        (first (second (ask record :natural-width :natural :natural
                                            (width-contents record) viewport)))
                        (first viewport)
                        (tree-grid (record-tree record))))

(defun content-width (record width)
  "The width the content of RECORD's box is laid out at when the box is WIDTH
wide."
  (if (box-scrolls-p (record-box record) :width)
      (natural-content-width record (viewport record width :natural))
      width))

(defun child-widths (record width viewport)
  "The widths of the children when the content is WIDTH wide in VIEWPORT."
  (loop for (nil nil nil child-width) in (cddr (ask record :widths width :natural
                                                    (width-contents record)
                                                    (viewport-across viewport)))
        collect child-width))

(defun all-contents (record width viewport)
  "The content sizes of the children when the content is WIDTH wide in VIEWPORT: the
heights they report are those at the widths they get."
  (known record (list :contents width (viewport-across viewport))
         (lambda ()
           (loop for child in (record-children record)
                 for child-width in (child-widths record width viewport)
                 collect (cons (record-key child)
                               (append (width-sizes child)
                                       (height-sizes child child-width)))))))

(defun natural-content-height (record width viewport)
  "The natural height of what is in RECORD's box when it is WIDTH wide in VIEWPORT,
on the grid if it holds there."
  (content-size-on-grid (lambda (height) (content-height-holds-p record width height viewport))
                        (second (second (ask record :natural-height width :natural
                                             (all-contents record width viewport)
                                             viewport)))
                        (second viewport)
                        (tree-grid (record-tree record))))

(defun content-width-holds-p (record width viewport)
  "True when what is in RECORD's box, and in the boxes below it, can be laid out
WIDTH wide in VIEWPORT. The questions are those of a layout at that width, so a
width that holds costs nothing more when it is used."
  (known record (list :width-holds width viewport)
         (lambda ()
           (destructuring-bind (status size . rectangles)
               (try record :widths width :natural (width-contents record)
                    (viewport-across viewport))
             (declare (ignore size))
             (and (not (eq :infeasible status))
                  (loop for child in (record-children record)
                        for (nil nil nil child-width) in rectangles
                        always (width-holds-p child child-width)))))))

(defun width-holds-p (record width)
  "True when RECORD's box can be WIDTH wide, whatever is in it."
  (let ((box (record-box record)))
    (or (not (box-container-p box))
        (box-scrolls-p box :width)
        (content-width-holds-p record width (viewport record width :natural)))))

(defun content-height-holds-p (record width height viewport)
  "As CONTENT-WIDTH-HOLDS-P, for HEIGHT at WIDTH."
  (known record (list :height-holds width height viewport)
         (lambda ()
           (destructuring-bind (status size . rectangles)
               (try record :places width height (all-contents record width viewport) viewport)
             (declare (ignore size))
             (and (not (eq :infeasible status))
                  (loop for child in (record-children record)
                        for child-width in (child-widths record width viewport)
                        for (nil nil nil nil child-height) in rectangles
                        always (height-holds-p child child-width child-height)))))))

(defun height-holds-p (record width height)
  "True when RECORD's box, WIDTH wide, can be HEIGHT high, whatever is in it."
  (let ((box (record-box record)))
    (or (not (box-container-p box))
        (box-scrolls-p box :height)
        (content-height-holds-p record (content-width record width) height
                                (viewport record width height)))))

(defun place (record left top width height measured-width)
  "Give RECORD's box the exact rectangle LEFT TOP WIDTH HEIGHT of the window and
place what is in it. MEASURED-WIDTH is the width its height was reported at:
WIDTH, unless a constraint that couples the axes moved it; nothing is measured
again for that."
  (let* ((box (record-box record))
         (tree (record-tree record))
         (grid (tree-grid tree))
         (rectangle (grid-rectangle left top width height grid)))
    (setf (record-rectangle record) rectangle)
    (when (box-container-p box)
      (let* ((across-p (box-scrolls-p box :width))
             (down-p (box-scrolls-p box :height))
             (viewport (viewport record measured-width height))
             (measured-width (content-width record measured-width))
             (shown (list width height))
             (width (if across-p measured-width width))
             (height (if down-p
                         (natural-content-height record measured-width viewport)
                         height))
             (contents (all-contents record measured-width viewport)))
        (setf (record-placed record) (list width height contents viewport))
        (destructuring-bind (&optional (x 0) (y 0))
            (rest (assoc (record-path record) (tree-offsets tree) :test #'equal))
          (loop for child in (record-children record)
                for child-measured-width in (child-widths record measured-width viewport)
                for (nil child-left child-top child-width child-height)
                  in (cddr (ask record :places width height contents viewport))
                do (place child (- (+ left child-left) x) (- (+ top child-top) y)
                          child-width child-height child-measured-width)))
        (when (box-scroll box)
          (flet ((extent (size shown pixels)
                   ;; what fits in the viewport has no pixel to scroll
                   (if (<= size shown)
                       (min (round-up size grid) pixels)
                       (round-up size grid))))
            (setf (record-extent record)
                  (list (if across-p
                            (extent width (first shown) (third rectangle))
                            (third rectangle))
                        (if down-p
                            (extent height (second shown) (fourth rectangle))
                            (fourth rectangle))))))))))

;;; ---- updating ----

(defun lay-out (tree)
  "-> the root record of TREE laid out and the status; or NIL, the status and,
when infeasible, the report and the container's path. The tree's visible state
is not changed, also when the measurer signals."
  (let ((root (root-record tree))
        (done nil))
    (unwind-protect
         (catch tree
           (let* ((width (if (eq :natural (tree-width tree))
                             (reported-size (width-sizes root) :width)
                             (tree-width tree)))
                  (height (if (eq :natural (tree-height tree))
                              (reported-size (height-sizes root width) :height)
                              (tree-height tree)))
                  (status :optimal))
             (place root 0 0 width height width)
             (map-records (lambda (record)
                            (when (some #'feasible-answer-p (mapcar #'cdr (record-answers record)))
                              (setf status :feasible)))
                          root)
             (setf done t)
             (values root status)))
      (unless done
        (release root)
        (setf (tree-unfinished tree) root)))))

(defun commit (tree root)
  "Make ROOT, laid out, the last layout of TREE. -> the delta"
  (let ((delta '())
        (classes '()))
    (map-records (lambda (record)
                   (let* ((source (first (record-sources record)))
                          (old (and source (record-rectangle source)))
                          (new (record-rectangle record)))
                     (unless (equal old new)
                       (push (list (copy-tree (record-path record))
                                   (copy-list old) (copy-list new))
                             delta))
                     (when (record-decision record)
                       (dolist (class (decision-classes (record-decision record)))
                         (pushnew class classes :test #'equal)))))
                 root)
    (release root)
    (setf (tree-last tree) root
          (tree-classes tree) classes
          (tree-unfinished tree) nil)
    (nreverse delta)))

(defun update-layout-tree (tree)
  "Lay TREE out as it stands. -> the delta ((PATH OLD NEW) ...), in tree order,
of the rectangles that changed since the last feasible update, and the status.

A container whose required constraints cannot hold signals
LAYOUT-TREE-INFEASIBLE with the restarts CONTINUE (-> NIL and :infeasible) and
REMOVE-CONSTRAINTS (the tree goes on with a box in which that container is
without the constraints named, and updates again). The tree keeps all its last
rectangles. A condition of the measurer or of optimize-protocol passes, and the
tree stays as it was."
  (loop
    (multiple-value-bind (root status report path) (lay-out tree)
      (setf (tree-status tree) status
            (tree-report tree) report
            (tree-report-path tree) path)
      (case status
        ((:optimal :feasible)
         (return (values (commit tree root) status)))
        (:infeasible
         (restart-case (error 'layout-tree-infeasible :report report
                                                      :path (copy-tree path))
           (continue ()
             :report "Keep the last rectangles and return NIL and :infeasible."
             (return (values nil :infeasible)))
           (remove-constraints (names)
             :report "Remove the constraints named from the container and update again."
             :interactive (lambda ()
                            (read-restart-argument "Names and positions (evaluated)"))
             (setf (tree-box tree)
                   (first (boxes-with (list (tree-box tree)) path
                                      (constraints-without
                                       (layout-decision (layout-report-layout report))
                                       names)))))))
        (t (return (values nil status)))))))

;;; ---- the last layout ----

(defun layout-tree-rectangles (tree)
  "((PATH LEFT TOP WIDTH HEIGHT) ...) of the last feasible update in tree order,
in window coordinates; NIL before the first. A fresh list."
  (let ((rectangles '()))
    (when (tree-last tree)
      (map-records (lambda (record)
                     (push (cons (copy-tree (record-path record))
                                 (copy-list (record-rectangle record)))
                           rectangles))
                   (tree-last tree)))
    (nreverse rectangles)))

(defun last-record (tree path)
  "The record at PATH in the last feasible update, or NIL."
  (let ((root (tree-last tree)))
    (when (and root (consp path) (equal (first path) (record-key root)))
      (reduce (lambda (record key) (child-record record key 0))
              (rest path) :initial-value root))))

(defun layout-tree-rectangle (tree path)
  "(LEFT TOP WIDTH HEIGHT) of the box at PATH after the last feasible update, or
NIL. A fresh list."
  (let ((record (last-record tree path)))
    (and record (copy-list (record-rectangle record)))))

(defun layout-tree-extent (tree path)
  "(WIDTH HEIGHT) of what the scrolling box at PATH holds after the last
feasible update, or NIL for any other box: its natural size in a direction that
scrolls, the size of the box in the other. A fresh list."
  (let ((record (last-record tree path)))
    (and record (copy-list (record-extent record)))))

(defun layout-tree-layout (tree path)
  "The layout of the container at PATH as of the last feasible update, with its
size, its contents and the classes of the window then; NIL when there is none."
  (let ((record (last-record tree path)))
    (when (and record (record-placed record))
      (destructuring-bind (width height contents viewport) (copy-tree (record-placed record))
        (build-layout (record-decision record) (mapcar #'first contents)
                      width height contents nil viewport)))))

(defun layout-tree-report (tree)
  "The report and the container's path when the last update was infeasible, else
NIL."
  (values (tree-report tree) (copy-tree (tree-report-path tree))))
