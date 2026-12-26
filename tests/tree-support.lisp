(in-package #:ui-layout/tests)

;;; Shared helpers of the UY2 contract tests (ui-layout 0.2.0). Brief: cl-stack
;;; docs/capabilities/ui.md, "UY2 contract".

;;; ---- one layout ----

(defun solved (keys constraints width height &rest content)
  "The rectangles of one layout, exact. CONTENT: (KEY . plist) entries."
  (layout-result-rectangles
   (solve-layout (make-layout :children keys :constraints constraints
                              :width width :height height :content content))))

(defun solved-size (keys constraints &rest content)
  "(W H) of the layout whose container has its natural size in both directions."
  (layout-result-size
   (solve-layout (make-layout :children keys :constraints constraints
                              :width :natural :height :natural :content content))))

(defun natural (key width height)
  "A content entry with natural sizes."
  (list key :natural-width width :natural-height height))

;;; ---- boxes ----

(defun leaf (key width height &rest options)
  "A box with natural sizes and nothing in it."
  (apply #'box key :content (list :natural-width width :natural-height height) options))

(defun rigid (key width height)
  "A box that is never smaller than its natural size."
  (box key :content (list :natural-width width :min-width width
                          :natural-height height :min-height height)))

(defun stacked (key children &rest options)
  "A box whose CHILDREN are a stack; OPTIONS are STACK-CONSTRAINTS'."
  (box key :children children
           :constraints (apply #'stack-constraints (box-keys children) options)))

;;; ---- a measurer: every character is 10 wide, every line 20 high ----

(defun measure-characters (text width)
  (let ((length (length text)))
    (if (null width)
        (values (* 10 length) 20)
        (let ((columns (max 1 (floor width 10))))
          (values (* 10 (min length columns))
                  (* 20 (max 1 (ceiling length columns))))))))

(defvar *measured* '()
  "The (TEXT WIDTH) pairs the recording measurer was called with, newest first.")

(defun recording-measure (text width)
  (push (list text width) *measured*)
  (measure-characters text width))

(defun characters (count)
  (make-string count :initial-element #\x))

(defun make-tree (box width height &rest options)
  (apply #'make-layout-tree box :width width :height height
                                (append options (list :measure #'measure-characters))))

(defun tree-rects (box width height &rest options)
  "The rectangles of BOX in a window of WIDTH by HEIGHT."
  (let ((tree (apply #'make-tree box width height options)))
    (update-layout-tree tree)
    (layout-tree-rectangles tree)))

(defun rect (rectangles &rest path)
  (rest (assoc path rectangles :test #'equal)))

;;; ---- counting what the solver is asked ----

(defclass counting-backend (optimize-backend-cassowary:cassowary-backend)
  ((solves :initform 0 :accessor solves))
  (:documentation "Cassowary, counting one-shot solves and session solves."))

(defmethod opt:backend-solve :before ((backend counting-backend) problem &key budget)
  (declare (ignore problem budget))
  (incf (solves backend)))

(defmethod opt:session-solve :before ((session opt:session) &key budget)
  (declare (ignore budget))
  (when (typep (opt:session-backend session) 'counting-backend)
    (incf (solves (opt:session-backend session)))))

(defun solves-during (backend thunk)
  (let ((before (solves backend)))
    (funcall thunk)
    (- (solves backend) before)))
