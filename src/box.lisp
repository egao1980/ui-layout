(in-package #:ui-layout)

;;; Boxes: a described tree as read-only data (brief: "UY2 contract", Boxes).

(defclass box ()
  ((key :initarg :key :reader box-key
        :documentation "A subject key, or NIL: named by its position.")
   (children :initarg :children :reader box-children
             :documentation "The boxes in it, in order.")
   (constraints :initarg :constraints :reader box-constraints
                :documentation "The constraints over the children's BOX-KEYS.")
   (rulesets :initarg :rulesets :reader box-rulesets
             :documentation "The rulesets of the elements in CONSTRAINTS.")
   (content :initarg :content :reader box-content
            :documentation "The stated content sizes, a plist.")
   (measured :initarg :measured :reader box-measured
             :documentation "A datum for the tree's measurer, or NIL.")
   (flexible :initarg :flexible :reader box-flexible
             :documentation "NIL, :width, :height or :both.")
   (scroll :initarg :scroll :reader box-scroll
           :documentation "NIL, :vertical, :horizontal or :both."))
  (:documentation "One node of a described tree: what lays it out, read-only."))

(defmethod print-object ((box box) stream)
  (print-unreadable-object (box stream :type t :identity t)
    (format stream "~S, children ~D" (box-key box) (length (box-children box)))))

(defun box-keys (boxes)
  "The keys BOXES have as siblings: their own, or (BOX POSITION) for one
without."
  (loop for box in boxes
        for position from 0
        collect (or (box-key box) (list 'box position))))

(defun box (key &key children constraints content measured flexible scroll)
  "A box named KEY, a subject key or NIL. CHILDREN are boxes, placed by
CONSTRAINTS over their BOX-KEYS. CONTENT is a plist of content sizes; what it
states takes the place of what would be computed. MEASURED is a datum for the
tree's measurer, for a leaf. In a FLEXIBLE direction (:width, :height or :both)
the box reports a preferred size, not a natural one. In a SCROLL direction
(:vertical, :horizontal or :both) its content has its natural size."
  (unless (or (null key) (key-p key))
    (refuse key :key))
  (when (and measured (or children constraints scroll))
    (refuse measured :measured))
  (unless (member flexible '(nil :width :height :both))
    (refuse flexible :flexible))
  (unless (member scroll '(nil :vertical :horizontal :both))
    (refuse scroll :scroll))
  (unless (and (proper-list-p children)
               (every (lambda (child) (typep child 'box)) children))
    (refuse children :children))
  (check-content (list (cons 'box content)) '(box))
  (make-instance 'box :key key :children children :constraints constraints
                 ;; what a layout refuses is refused here, not in an update
                      :rulesets (when (or children constraints)
                                  (check-constraints constraints (box-keys children)
                                                     (and scroll
                                                          (list (and (member scroll '(:horizontal :both)) 0)
                                                                (and (member scroll '(:vertical :both)) 0)))))
                      :content content :measured measured
                      :flexible flexible :scroll scroll))

(defun box-with (box &key (children (box-children box)) (constraints (box-constraints box)))
  "BOX with other CHILDREN or CONSTRAINTS."
  (box (box-key box) :children children :constraints constraints
                     :content (box-content box) :measured (box-measured box)
                     :flexible (box-flexible box) :scroll (box-scroll box)))

(defun box-container-p (box)
  "True when BOX lays something out inside itself."
  (and (or (box-children box) (box-constraints box) (box-scroll box)) t))

(defun box-flexible-p (box direction)
  "True when BOX is flexible in DIRECTION, :width or :height."
  (and (member (box-flexible box) (list direction :both)) t))

(defun box-scrolls-p (box direction)
  "True when BOX scrolls in DIRECTION, :width or :height."
  (and (member (box-scroll box)
               (ecase direction
                 (:width '(:horizontal :both))
                 (:height '(:vertical :both))))
       t))

(defun some-box (predicate box)
  "True when PREDICATE holds for BOX or a box below it."
  (or (funcall predicate box)
      (some (lambda (child) (some-box predicate child)) (box-children box))))

(defun box-at (boxes path)
  "The box at PATH below the siblings BOXES, or NIL."
  (when (consp path)
    (let ((box (loop for box in boxes
                     for key in (box-keys boxes)
                     when (equal key (first path))
                       return box)))
      (if (and box (rest path))
          (box-at (box-children box) (rest path))
          box))))

(defun boxes-with (boxes path constraints)
  "The siblings BOXES, the one at PATH with CONSTRAINTS for its own."
  (loop for box in boxes
        for key in (box-keys boxes)
        collect (cond ((not (equal key (first path))) box)
                      ((rest path)
                       (box-with box :children (boxes-with (box-children box)
                                                           (rest path) constraints)))
                      (t (box-with box :constraints constraints)))))
