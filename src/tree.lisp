(in-package #:ui-layout)

;;; A tree of boxes and its rectangles (brief: "UY2 contract", Boxes, The tree).
;;; STUBS: the contract is written, the code is not.

(defun layout-result-size (result)
  "(WIDTH HEIGHT) of the container in RESULT, or NIL when it is infeasible."
  (declare (ignore result))
  (not-implemented 'layout-result-size))

(defun layout-session-size (session)
  "(WIDTH HEIGHT) of the container after SESSION's last feasible update, or NIL."
  (declare (ignore session))
  (not-implemented 'layout-session-size))

;;; ---- boxes ----

(defclass box () ()
  (:documentation "One node of a described tree: what lays it out, read-only."))

(defun box (key &key children constraints content measured flexible scroll)
  "A box named KEY."
  (declare (ignore key children constraints content measured flexible scroll))
  (not-implemented 'box))

(defun box-keys (boxes)
  "The keys BOXES have as siblings: their own, or (BOX POSITION)."
  (declare (ignore boxes))
  (not-implemented 'box-keys))

(defun box-key (box) (declare (ignore box)) (not-implemented 'box-key))
(defun box-children (box) (declare (ignore box)) (not-implemented 'box-children))
(defun box-constraints (box) (declare (ignore box)) (not-implemented 'box-constraints))
(defun box-content (box) (declare (ignore box)) (not-implemented 'box-content))
(defun box-measured (box) (declare (ignore box)) (not-implemented 'box-measured))
(defun box-flexible (box) (declare (ignore box)) (not-implemented 'box-flexible))
(defun box-scroll (box) (declare (ignore box)) (not-implemented 'box-scroll))

;;; ---- the tree ----

(define-condition layout-tree-infeasible (layout-infeasible)
  ((path :initarg :path :reader layout-tree-infeasible-path))
  (:documentation "A container of a tree cannot be laid out. PATH names it."))

(defclass layout-tree () ()
  (:documentation "A tree of boxes laid out in a window, following changes."))

(defun make-layout-tree (box &key (width :natural) (height :natural) measure (grid 1)
                               (backend *layout-backend*))
  "A tree of BOX in a window of WIDTH by HEIGHT. It does not solve."
  (declare (ignore box width height measure grid backend))
  (not-implemented 'make-layout-tree))

(defun layout-tree-box (tree)
  "The box TREE lays out."
  (declare (ignore tree))
  (not-implemented 'layout-tree-box))

(defun layout-tree-follow (tree box)
  "TREE lays out BOX from the next update on. -> T"
  (declare (ignore tree box))
  (not-implemented 'layout-tree-follow))

(defun layout-tree-resize (tree width height)
  "The window's size from the next update on. -> T"
  (declare (ignore tree width height))
  (not-implemented 'layout-tree-resize))

(defun layout-tree-scroll (tree path x y)
  "The offset of the scrolling box at PATH from the next update on. -> T"
  (declare (ignore tree path x y))
  (not-implemented 'layout-tree-scroll))

(defun layout-tree-offset (tree path)
  "(X Y) of the scrolling box at PATH, or NIL when there is none."
  (declare (ignore tree path))
  (not-implemented 'layout-tree-offset))

(defun update-layout-tree (tree)
  "Lay TREE out as it stands. -> the delta ((PATH OLD NEW) ...) and the status."
  (declare (ignore tree))
  (not-implemented 'update-layout-tree))

(defun layout-tree-rectangles (tree)
  "((PATH LEFT TOP WIDTH HEIGHT) ...) of the last feasible update."
  (declare (ignore tree))
  (not-implemented 'layout-tree-rectangles))

(defun layout-tree-rectangle (tree path)
  "(LEFT TOP WIDTH HEIGHT) of the box at PATH, or NIL."
  (declare (ignore tree path))
  (not-implemented 'layout-tree-rectangle))

(defun layout-tree-extent (tree path)
  "(WIDTH HEIGHT) of what the scrolling box at PATH holds, or NIL."
  (declare (ignore tree path))
  (not-implemented 'layout-tree-extent))

(defun layout-tree-status (tree)
  "The status of TREE's last update, NIL before the first."
  (declare (ignore tree))
  (not-implemented 'layout-tree-status))

(defun layout-tree-report (tree)
  "The report and the container's path when the last update was infeasible, else NIL."
  (declare (ignore tree))
  (not-implemented 'layout-tree-report))
