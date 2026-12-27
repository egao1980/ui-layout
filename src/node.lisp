(in-package #:ui-layout)

;;; The CONSTRAINED container (brief: "UY contract", The node).
;;;
;;; Rules of this file:
;;; - Only exported names of ui-protocol are used. The node is made by the
;;;   stack's own constructor, with the stack's checks, and then becomes a
;;;   CONSTRAINED: a backend that does not know the class has a stack.
;;; - :constraints is an ordinary prop, first in NODE-PROPS and always there.
;;; - The children's keys and the constraints are checked at construction as
;;;   MAKE-LAYOUT checks them.

(defclass constrained (ui-protocol:stack)
  ((constraints :initarg :constraints :initform nil :reader constrained-constraints
                :documentation "The constraints over the children's keys and :self, as data."))
  (:documentation "A container whose children are placed by constraints. A backend
that does not know the class lays it out as the stack it is."))

(defmethod ui-protocol:node-props ((node constrained))
  (acons :constraints (constrained-constraints node) (call-next-method)))

(defun without-key (key plist)
  "PLIST without KEY and its value."
  (loop for (indicator value) on plist by #'cddr
        unless (eq indicator key)
          append (list indicator value)))

(defun constrained (children &rest keys
                    &key constraints (gap :m) (direction :vertical)
                      id attrs key (enabled t) (visible t) a11y
                      tooltip context-menu busy drag on-drop)
  "A CONSTRAINED node: a stack of CHILDREN, with the stack's arguments and the
stack's checks, placed by CONSTRAINTS. Every child has a key, and the keys
make a layout's children; the constraints are checked as MAKE-LAYOUT checks
them (LAYOUT-SYNTAX-ERROR, or optimize-protocol's condition)."
  (declare (ignore gap direction id attrs key enabled visible a11y
                   tooltip context-menu busy drag on-drop))
  (let ((node (apply #'ui-protocol:stack children (without-key :constraints keys))))
    (check-constraints constraints
                       (mapcar #'ui-protocol:node-key (ui-protocol:node-children node)))
    (change-class node 'constrained :constraints constraints)))

(defun node-layout (node &key width height content violation facts)
  "The layout of NODE, a CONSTRAINED node: its children's keys and its
constraints, with the size, content sizes, violation and facts given."
  (check-type node constrained)
  (make-layout :children (mapcar #'ui-protocol:node-key (ui-protocol:node-children node))
               :constraints (constrained-constraints node)
               :width width :height height :content content :violation violation
               :facts facts))
