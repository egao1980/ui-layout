(in-package #:ui-layout)

;;; Content sizes are view facts (brief: "UY contract", Content sizes are view
;;; facts).
;;;
;;; Rules of this file:
;;; - A fact's name is a string, layout:PATH:WHAT, the path as ui-protocol's
;;;   UI-PATH-STRING prints it.
;;; - A layout is read from the facts of one view; facts under other names are
;;;   not read, and what is read is checked by MAKE-LAYOUT.

(defparameter +container-facts+ '(:width :height)
  "The facts on a container's path: its size.")

(defparameter +content-facts+
  '(:natural-width :natural-height :min-width :min-height :max-width :max-height)
  "The facts on a child's path, in the order a layout's content has them.")

(defun layout-fact-name (key-path what)
  "The name of the view fact WHAT of the node at KEY-PATH: \"layout:PATH:what\".
WHAT is :width or :height (a container's size) or one of :natural-width
:natural-height :min-width :min-height :max-width :max-height (a child's
content size); another is refused (:content)."
  (unless (or (member what +container-facts+) (member what +content-facts+))
    (refuse what :content))
  (format nil "layout:~A:~(~A~)" (ui-protocol:ui-path-string key-path) (symbol-name what)))

(defun view-fact-value (view-facts name)
  "The value of the fact NAME in VIEW-FACTS, ((:view-fact VIEW NAME VALUE)
...), and whether it is there."
  (let ((fact (find-if (lambda (fact)
                         (and (proper-list-p fact)
                              (eq :view-fact (first fact))
                              (equal name (third fact))))
                       view-facts)))
    (values (fourth fact) (and fact t))))

(defun view-facts-for-rules (view-facts)
  "((:view-fact NAME VALUE) ...), what rules read of VIEW-FACTS: not ui-layout's own
facts, and only values that are constants, a float as its rational."
  (loop for fact in view-facts
        for (kind nil name value) = (and (proper-list-p fact) fact)
        for read = (list :view-fact name (logic-protocol:exact-form value))
        when (and (eq :view-fact kind)
                  (logic-protocol:ground-atom-p read)
                  (not (and (stringp name) (eql 0 (search "layout:" name)))))
          collect read))

(defun view-facts-layout (constraints children key-path view-facts &key violation facts)
  "The layout of a container at KEY-PATH with CONSTRAINTS and CHILDREN (keys),
its size and its children's content sizes read from VIEW-FACTS, the facts of
one view as UI-VIEW-FACTS gives them. A size fact that is missing is refused
(:size). Its rules read FACTS and, as (:view-fact NAME VALUE), the view's other
facts."
  (make-layout
   :children children
   :constraints constraints
   :facts (append (check-facts facts) (view-facts-for-rules view-facts))
   :width (view-fact-value view-facts (layout-fact-name key-path :width))
   :height (view-fact-value view-facts (layout-fact-name key-path :height))
   :content (loop for key in (check-children children)
                  for path = (append key-path (list key))
                  for sizes = (loop for what in +content-facts+
                                    append (multiple-value-bind (value found-p)
                                               (view-fact-value
                                                view-facts (layout-fact-name path what))
                                             (when found-p (list what value))))
                  when sizes
                    collect (cons key sizes))
   :violation violation))
