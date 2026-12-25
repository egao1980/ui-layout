(in-package #:ui-layout/headless)

;;; The headless solve (brief: "UY contract", The headless solve).
;;;
;;; Rules of this file:
;;; - Only exported names of ui-layout, ui-protocol and ui-protocol/headless.
;;;   A mounted node is read from UI-SNAPSHOT, whose entries are
;;;   (CLASS KEY PROPS CHILDREN); sizes are read from the view's facts.
;;; - A CONSTRAINED container that is a child of another takes its size from
;;;   its solved rectangle: the two size facts are stated from the rectangle
;;;   and the layout is read from facts as any other. No size is guessed: a
;;;   container whose parent container gave it no rectangle contributes none.
;;; - SOLVE-LAYOUT is called bare, so LAYOUT-INFEASIBLE passes with its
;;;   restarts.

(defun constrained-entry-p (entry)
  "True when the snapshot ENTRY is a node of class CONSTRAINED or a subclass."
  (let ((class (first entry)))
    (and (symbolp class)
         (find-class class nil)
         (subtypep class 'layout:constrained))))

(defun find-entry (entries key-path)
  "The snapshot entry at KEY-PATH under ENTRIES, or NIL."
  (let ((entry (find (first key-path) entries :key #'second :test #'equal)))
    (if (and entry (rest key-path))
        (find-entry (fourth entry) (rest key-path))
        entry)))

(defun entry-layout (entry key-path view-facts violation)
  "The layout of the CONSTRAINED snapshot ENTRY at KEY-PATH from VIEW-FACTS."
  (destructuring-bind (class key props children) entry
    (declare (ignore class key))
    (layout:view-facts-layout (cdr (assoc :constraints props))
                              (mapcar #'second children)
                              key-path view-facts
                              :violation violation)))

(defun headless-layout (run key-path &key (view :display) violation)
  "The layout of the CONSTRAINED node mounted at KEY-PATH in the headless RUN:
its constraints prop, its children's keys, the sizes from the facts of VIEW.
No such node, or not a CONSTRAINED one, is refused (:node)."
  (let ((entry (and (consp key-path)
                    (find-entry (headless:ui-snapshot run) key-path))))
    (unless (and entry (constrained-entry-p entry))
      (error 'layout:layout-syntax-error :form key-path :reason :node))
    (entry-layout entry key-path (ui:ui-view-facts run view) violation)))

(defun sized-facts (view-facts key-path width height)
  "VIEW-FACTS with the size of the container at KEY-PATH stated as WIDTH and
HEIGHT, in place of what the view reported for it."
  (let ((names (list (layout:layout-fact-name key-path :width)
                     (layout:layout-fact-name key-path :height))))
    (list* (list :view-fact nil (first names) width)
           (list :view-fact nil (second names) height)
           (remove-if (lambda (fact) (member (third fact) names :test #'equal))
                      view-facts))))

(defun headless-rectangles (run &key (view :display) (backend layout:*layout-backend*))
  "((KEY-PATH LEFT TOP WIDTH HEIGHT) ...) for the children of every CONSTRAINED
container of the headless RUN, solved on BACKEND: containers in tree order,
each one's children in child order, rectangles relative to their container.
A container that is a child of another takes its size from its solved
rectangle, not from facts. LAYOUT-INFEASIBLE passes with SOLVE-LAYOUT's
restarts; after CONTINUE that container contributes no rectangles."
  (let ((view-facts (ui:ui-view-facts run view)))
    (labels ((solve (entry path facts)
               (layout:layout-result-rectangles
                (layout:solve-layout (entry-layout entry path facts nil) :backend backend)))
             (walk (entries path nested-p rectangles)
               ;; NESTED-P: ENTRIES are the children of a CONSTRAINED container,
               ;; whose solved RECTANGLES they take their size from
               (loop for entry in entries
                     for here = (append path (list (second entry)))
                     for rectangle = (rest (assoc (second entry) rectangles :test #'equal))
                     append (cond ((not (constrained-entry-p entry))
                                   (walk (fourth entry) here nil nil))
                                  ((and nested-p (null rectangle))
                                   (walk (fourth entry) here t nil))
                                  (t
                                   (let ((solved
                                           (solve entry here
                                                  (if nested-p
                                                      (sized-facts view-facts here
                                                                   (third rectangle)
                                                                   (fourth rectangle))
                                                      view-facts))))
                                     (append (loop for (key . numbers) in solved
                                                   collect (cons (append here (list key))
                                                                 numbers))
                                             (walk (fourth entry) here t solved))))))))
      (walk (headless:ui-snapshot run) '() nil nil))))
