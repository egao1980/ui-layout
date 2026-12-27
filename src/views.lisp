(in-package #:ui-layout)

;;; Layouts for the views of a run that do not solve themselves (brief: cl-stack
;;; docs/capabilities/ui.md, "Layout for a view behind a wire", ui-layout#4).
;;;
;;; Per view: its tree, followed with UI-RESYNC, a layout tree for each outermost
;;; CONSTRAINED container of it, and the rectangles the view was told. How an answer
;;; travels is the function the program gives. All of it on the UI thread.

(defparameter +largest-view-size+ 1000000
  "A size a view reports counts up to this one.")

(defparameter +view-size-step+ 1/64
  "What a view's sizes are rounded to: exact arithmetic with denominators a view
chooses would grow without bound.")

(defstruct (mounted (:copier nil) (:predicate nil))
  "A node of a view's tree, as far as a layout needs it."
  (handle nil :read-only t)
  (constrained-p nil :read-only t)
  constraints
  (children '())                        ; handles, in order
  (parent 0))

(defstruct (container (:copier nil) (:predicate nil))
  "The layout of an outermost container of a view."
  (tree nil)                            ; a layout tree; NIL until one could be made
  (inputs nil)                          ; (WIDTH HEIGHT DESCRIPTION FACTS) of the last try
  (rectangles '())                      ; of the last feasible update, by handle
  (problem nil))                        ; the condition that kept the last try from it

(defstruct (follower (:copier nil) (:predicate nil))
  "What is known of one view."
  (id nil :read-only t)
  (commit nil)
  (nodes (make-hash-table) :read-only t) ; handle -> MOUNTED; 0 is the app
  (containers '())                      ; ((HANDLE KEY-PATH CONTAINER) ...), in tree order
  (facts '())                           ; as of the last update
  (fresh-p nil)                         ; true when tree or facts were not looked at
  (flooded-p nil)
  (told '()))                           ; ((HANDLE LEFT TOP WIDTH HEIGHT) ...)

(defclass view-layouts ()
  ((run :initarg :run :reader view-layouts-run)
   (answer :initarg :answer :reader view-layouts-answer)
   (backend :initarg :backend :reader view-layouts-backend)
   (grid :initarg :grid :reader view-layouts-grid)
   (secret-content :initarg :secret-content :reader view-layouts-secret-content)
   (max-facts :initarg :max-facts :reader view-layouts-max-facts)
   (followers :initform '() :accessor view-layouts-followers))
  (:documentation "The layouts of a run's views, each its own."))

(defun make-view-layouts (run answer &key (backend *layout-backend*) (grid 1)
                                       (secret-content '(:natural-width 160 :natural-height 24))
                                       (max-facts 4096))
  "Layouts for the views of RUN that report the sizes of their CONSTRAINED
containers as view facts (LAYOUT-FACT-NAME). ANSWER, a function (VIEW COMMIT
RECTANGLES), sends VIEW the rectangles it is owed, ((HANDLE LEFT TOP WIDTH HEIGHT)
...), multiples of GRID relative to the child's own container. A child that is
secret, or in a secret node, has the sizes SECRET-CONTENT, whatever a view says of
it. A view with more than MAX-FACTS facts is not laid out. It does nothing by
itself: UPDATE-VIEW-LAYOUTS does."
  (check-type max-facts (integer 0))
  ;; refused here, not in the middle of a run
  (make-layout-tree (box nil :content secret-content) :grid grid :backend backend)
  (make-instance 'view-layouts
                 :run run :answer answer :backend backend :grid grid
                 :secret-content secret-content :max-facts max-facts))

;;; ---- the tree of a view ----

(defun mounted-node (follower handle)
  (gethash handle (follower-nodes follower)))

(defun apply-view-op (follower op)
  "OP, an op of ui-protocol's reconciler, done to FOLLOWER's tree."
  (let ((nodes (follower-nodes follower)))
    (labels ((forget (handle)
               (let ((node (gethash handle nodes)))
                 (when node
                   (mapc #'forget (mounted-children node))
                   (remhash handle nodes)))))
      (destructuring-bind (kind handle &rest arguments) op
        (ecase kind
          (:create
           (destructuring-bind (class props) arguments
             (setf (gethash handle nodes)
                   (make-mounted :handle handle
                                 :constrained-p (subtypep class 'constrained)
                                 :constraints (cdr (assoc :constraints props))))))
          (:set
           (destructuring-bind (prop value) arguments
             (when (eq :constraints prop)
               (setf (mounted-constraints (gethash handle nodes)) value))))
          (:insert
           (destructuring-bind (child index) arguments
             (let* ((node (gethash handle nodes))
                    (children (mounted-children node)))
               (setf (mounted-parent (gethash child nodes)) handle
                     (mounted-children node)
                     (append (subseq children 0 index) (list child) (nthcdr index children))))))
          (:remove
           (let ((node (gethash handle nodes)))
             (setf (mounted-children node) (remove (first arguments) (mounted-children node)))))
          (:destroy (forget handle)))))))

(defun follow-tree (follower run)
  "Bring FOLLOWER's tree to the commit of RUN."
  (unless (eql (follower-commit follower) (ui-protocol:ui-run-commit run))
    (multiple-value-bind (kind ops commit)
        (ui-protocol:ui-resync run (follower-commit follower) :view (follower-id follower))
      (when (eq :tree kind)
        (clrhash (follower-nodes follower))
        (setf (gethash 0 (follower-nodes follower)) (make-mounted :handle 0)))
      (dolist (op ops)
        (apply-view-op follower op))
      (setf (follower-commit follower) commit
            (follower-fresh-p follower) t
            (follower-containers follower) (find-containers follower run)))))

(defun lays-out-p (run node)
  "True when NODE is a container with constraints to solve. Of one that is secret, or
in a secret node, a view is not told the constraints: it is a stack there."
  (and (mounted-constrained-p node)
       (not (ui-protocol:ui-node-secrecy run (mounted-handle node)))))

(defun find-containers (follower run)
  "The outermost containers of FOLLOWER's tree, each with the layout it had."
  (let ((found '()))
    (labels ((walk (handle path inside-p)
               (let* ((node (mounted-node follower handle))
                      (container-p (lays-out-p run node)))
                 (when (and container-p (not inside-p))
                   (push (list handle path
                               (or (third (assoc handle (follower-containers follower)))
                                   (make-container)))
                         found))
                 (dolist (child (mounted-children node))
                   (walk child (append path (list (ui-protocol:ui-handle-key run child)))
                         container-p)))))
      ;; the key paths of a view of a subtree start at the window's root too
      (walk 0 (butlast (ui-protocol:ui-view-root run (follower-id follower))) nil))
    (nreverse found)))

;;; ---- the facts of a view ----

(defun follow-facts (follower run max-facts)
  "Take the facts FOLLOWER's view has now. More than MAX-FACTS are none."
  (let* ((facts (ui-protocol:ui-view-facts run (follower-id follower)))
         (flooded-p (> (length facts) max-facts)))
    (setf (follower-flooded-p follower) flooded-p)
    (unless (or flooded-p (equal facts (follower-facts follower)))
      (setf (follower-facts follower) facts
            (follower-fresh-p follower) t))))

(defun believable-size (value)
  "VALUE, that of a size fact, as a size to lay out with; NIL when it is none."
  (when (and (rationalp value) (<= 0 value +largest-view-size+))
    (* +view-size-step+ (round value +view-size-step+))))

(defun reported-size-reader (facts)
  "A function (KEY-PATH WHAT) -> the size FACTS state, or NIL."
  (let ((sizes (make-hash-table :test #'equal)))
    (loop for (nil nil name value) in facts
          when (stringp name)
            do (setf (gethash name sizes) value))
    (lambda (key-path what)
      (believable-size (gethash (layout-fact-name key-path what) sizes)))))

;;; ---- the layout of a container ----

(defun describe-container (layouts follower handle path size)
  "What the layout of the container HANDLE at PATH is made of, as data: (KEY
CONSTRAINTS CHILDREN) for a container, (KEY :CONTENT PLIST) for another child. SIZE
is a REPORTED-SIZE-READER."
  (let ((run (view-layouts-run layouts)))
    (labels ((content (handle path)
               (if (ui-protocol:ui-node-secrecy run handle)
                   (view-layouts-secret-content layouts)
                   (loop for what in +content-facts+
                         for value = (funcall size path what)
                         when value
                           append (list what value))))
             (describe-node (handle path)
               (let ((node (mounted-node follower handle))
                     (key (first (last path))))
                 (if (lays-out-p run node)
                     (list key (mounted-constraints node)
                           (loop for child in (mounted-children node)
                                 for child-key = (ui-protocol:ui-handle-key run child)
                                 collect (describe-node child
                                                        (append path (list child-key)))))
                     (list key :content (content handle path))))))
      (describe-node handle path))))

(defun described-box (description)
  (destructuring-bind (key constraints children) description
    (if (eq :content constraints)
        (let ((wide-p (getf children :natural-width))
              (high-p (getf children :natural-height)))
          ;; a size nobody stated is not a wish to be nothing
          (box key :content children
                   :flexible (cond ((and wide-p high-p) nil)
                                   (wide-p :height)
                                   (high-p :width)
                                   (t :both))))
        (box key :constraints constraints :children (mapcar #'described-box children)))))

(defun update-container (layouts container inputs)
  "Lay CONTAINER out for INPUTS. What cannot be laid out keeps its rectangles; true
when there are new ones."
  (destructuring-bind (width height description facts) inputs
    (setf (container-inputs container) inputs
          (container-problem container) nil)
    (handler-case
        (let ((box (described-box description))
              (tree (container-tree container)))
          (cond (tree
                 (layout-tree-follow tree box)
                 (layout-tree-resize tree width height)
                 (layout-tree-assume tree facts))
                (t
                 (setf tree (make-layout-tree box :width width :height height :facts facts
                                                  :grid (view-layouts-grid layouts)
                                                  :backend (view-layouts-backend layouts))
                       (container-tree container) tree)))
          (update-layout-tree tree)
          t)
      ((or layout-error optimize-protocol:optimize-error) (condition)
        (setf (container-problem container) condition)
        nil))))

(defun placed-children (follower run handle tree)
  "((HANDLE LEFT TOP WIDTH HEIGHT) ...) for what is in the container HANDLE and in
the containers directly in it, each relative to its own container."
  (let ((rectangles (layout-tree-rectangles tree)))
    ;; both are in tree order, so they are walked together
    (labels ((next () (rest (pop rectangles)))
             (walk (handle left top)
               (let ((node (mounted-node follower handle)))
                 (when (lays-out-p run node)
                   (loop for child in (mounted-children node)
                         for (child-left child-top . size) = (next)
                         collect (list* child (- child-left left) (- child-top top) size)
                         append (walk child child-left child-top))))))
      (destructuring-bind (left top width height) (next)
        (declare (ignore width height))
        (walk handle left top)))))

(defun log-problem (follower path problem)
  "The view hears nothing of PROBLEM, so the log of the run does."
  (stack-log:warn "a layout keeps its last rectangles"
                  :view (follower-id follower) :path path :problem (princ-to-string problem)))

(defun lay-out-follower (layouts follower)
  "Bring the layouts of FOLLOWER's containers up to its tree and its facts. A container
that could be laid out before and cannot be now is logged, once."
  (let* ((facts (follower-facts follower))
         (size (reported-size-reader facts))
         (rule-facts (view-facts-for-rules facts)))
    (loop for (handle path container) in (follower-containers follower)
          for width = (funcall size path :width)
          for height = (funcall size path :height)
          for inputs = (and width height
                            (list width height
                                  (describe-container layouts follower handle path size)
                                  rule-facts))
          for known-problem = (container-problem container)
          when (and inputs (not (equal inputs (container-inputs container))))
            do (cond ((update-container layouts container inputs)
                      (setf (container-rectangles container)
                            (placed-children follower (view-layouts-run layouts) handle
                                             (container-tree container))))
                     ((null known-problem)
                      (log-problem follower path (container-problem container)))))))

;;; ---- what a view is told ----

(defun tell-follower (layouts follower)
  "Answer FOLLOWER's view with the rectangles that are new to it. -> true when there
are any"
  (let* ((told (follower-told follower))
         (now (loop for (nil nil container) in (follower-containers follower)
                    append (remove-if-not (lambda (placed) (mounted-node follower (first placed)))
                                          (container-rectangles container))))
         (known (make-hash-table))
         (owed (progn
                 (loop for (handle . rectangle) in told
                       do (setf (gethash handle known) rectangle))
                 (remove-if (lambda (placed)
                              (equal (rest placed) (gethash (first placed) known)))
                            now))))
    (when owed
      (funcall (view-layouts-answer layouts)
               (follower-id follower) (follower-commit follower) (copy-tree owed)))
    ;; an answer that failed is owed still
    (setf (follower-told follower) now)
    (and owed t)))

(defun find-follower (layouts view)
  (find view (view-layouts-followers layouts) :key #'follower-id :test #'equal))

(defun follow-views (layouts)
  "Have a follower for each view of the run, and none for one that is gone. -> those
of the views that are connected"
  (let ((views (ui-protocol:ui-views (view-layouts-run layouts))))
    (setf (view-layouts-followers layouts)
          (loop for view in views
                for id = (getf view :id)
                collect (or (find-follower layouts id) (make-follower :id id))))
    (loop for follower in (view-layouts-followers layouts)
          for view in views
          if (eq :connected (getf view :link))
            collect follower
          else
            ;; what was on its way when the link broke may be lost
            do (setf (follower-told follower) '()))))

(defun update-view-layouts (layouts)
  "UI thread. Bring the layouts of every connected view up to its tree and its facts
and answer each view that is owed rectangles. Whatever came since the last update
is one solve for each container it changes. A container that cannot be laid out
keeps its rectangles; VIEW-LAYOUTS-PROBLEMS has it. -> the number of views answered"
  (let ((run (view-layouts-run layouts)))
    (loop for follower in (follow-views layouts)
          do (follow-tree follower run)
             (follow-facts follower run (view-layouts-max-facts layouts))
             (when (and (follower-fresh-p follower) (not (follower-flooded-p follower)))
               (lay-out-follower layouts follower)
               (setf (follower-fresh-p follower) nil))
          count (tell-follower layouts follower))))

(defun repeat-view-layouts (layouts view)
  "VIEW, a view id, does not have what it was told: the next update tells it
everything. -> T, or NIL when no update has seen VIEW."
  (let ((follower (find-follower layouts view)))
    (when follower
      (setf (follower-told follower) '())
      t)))

(defun view-layouts-rectangles (layouts view)
  "((HANDLE LEFT TOP WIDTH HEIGHT) ...), all that VIEW was told, in tree order. A
fresh list."
  (let ((follower (find-follower layouts view)))
    (and follower (copy-tree (follower-told follower)))))

(defun view-layouts-problems (layouts view)
  "((KEY-PATH CONDITION) ...) for the containers of VIEW that could not be laid out
as things stand; (NIL :FACTS) when VIEW has more facts than are read."
  (let ((follower (find-follower layouts view)))
    (when follower
      (append (when (follower-flooded-p follower) (list (list nil :facts)))
              (loop for (nil path container) in (follower-containers follower)
                    when (container-problem container)
                      collect (list (copy-list path) (container-problem container)))))))
