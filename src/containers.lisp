(in-package #:ui-layout)

;;; The vocabulary's containers as constraint sets (brief: "UY2 contract",
;;; Containers as constraint sets).
;;;
;;; The required relations are the geometry. The wishes give each set one
;;; optimum. A shortage or a surplus costs the same however equal keys share
;;; it, so each key but the one that fills is also wished to be small, a later
;;; key more than an earlier one: the last gives way first. These wishes are
;;; :weak (the split's apart), so they decide only what content sizes leave
;;; open, and heavier than the 1/1000 of a :NATURAL container and of a
;;; preferred size, which so takes the surplus.
;;;
;;; A set does not know its keys' content sizes, and a shortage is summed over
;;; the keys that resist it. Where several keys share one size (a grid's row, a
;;; form's column of labels or of fields, a strip of tabs) the shared size with
;;; more keys resisting at one strength holds longer, whatever its place.

;;; ---- arguments ----

(defun check-gap (gap)
  "GAP as a rational when it is a non-negative real; else refused."
  (unless (and (realp gap) (not (minusp gap)))
    (refuse gap :gap))
  (rational gap))

(defun check-padding (padding)
  "PADDING, a non-negative real, (VERTICAL HORIZONTAL) or (TOP RIGHT BOTTOM
LEFT), as four rationals: top, right, bottom, left. Else refused."
  (let ((sides (if (listp padding) padding (list padding))))
    (unless (and (proper-list-p sides)
                 (member (length sides) '(1 2 4))
                 (every (lambda (side) (and (realp side) (not (minusp side)))) sides))
      (refuse padding :padding))
    (destructuring-bind (top &optional (right top) (bottom top) (left right))
        (mapcar #'rational sides)
      (values top right bottom left))))

(defun check-name (name)
  "NAME when it can prefix the names of a set; else refused."
  (if (name-p name) name (refuse name :name)))

(defun check-direction (direction)
  (if (member direction '(:vertical :horizontal)) direction (refuse direction :direction)))

(defun check-keys (keys)
  "KEYS when it is a list. Each key is MAKE-LAYOUT's to check."
  (if (proper-list-p keys) keys (refuse keys :children)))

;;; ---- wishes ----

(defun wishes (name entries)
  "ENTRIES, (RELATION STRENGTH) each, as constraints named as NAMED names them."
  (loop for (nil strength) in entries
        for constraint in (named name (mapcar #'first entries))
        collect `(,@constraint :strength ,strength)))

(defun smaller-last-first (size keys &optional fill)
  "Wishes for a small SIZE of each of KEYS but FILL, a later key's heavier. The
weights lie between 1/1000 and 1, a program's plain :weak wish, and no two
differ by 1/1000. With FILL they are 1 more: heavier than the hug of a FILL of
natural size, which so takes the surplus all the same."
  (loop with count = (length keys)
        for key in keys
        for index from 0
        for weight = (/ (+ count 1 index) (+ count count 3))
        unless (and fill (equal key fill))
          collect `((<= (,size ,key) 0) (:weak ,(if fill (1+ weight) weight)))))

;;; ---- geometry ----

(defun in-line (start end keys gap near far &optional fill)
  "KEYS one after another from the padding NEAR, GAP between them; the last
stays inside the padding FAR, or ends at it when a key fills."
  `((= (,start ,(first keys)) ,near)
    ,@(chain start end keys gap nil)
    (,(if fill '= '<=) (,end ,(car (last keys))) (- (,end :self) ,far))))

(defun stretched (start end keys near far)
  "Each of KEYS from the padding NEAR to the padding FAR."
  (loop for key in keys
        collect `(= (,start ,key) ,near)
        collect `(= (,end ,key) (- (,end :self) ,far))))

(defun cell-rows (rows cells gap top bottom)
  "ROWS, lists of at most CELLS keys, below each other with GAP between them; a
row's keys share its top and height. -> relations, wishes. A later row's wish
to be low is heavier by CELLS, more than the hugs of the other cells of a row."
  (let ((heads (mapcar #'first rows)))
    (values (append (in-line 'top 'bottom heads gap top bottom)
                    (loop for row in rows
                          append (align 'top row)
                          append (align 'height row)))
            (loop for head in heads
                  for weight from cells by cells
                  collect `((<= (height ,head) 0) (:weak ,weight))))))

;;; ---- the sets ----

(defun across-constraints (keys axis align)
  "KEYS across a stack, at ALIGN between the paddings. AXIS: the start, end,
size and centre attributes, the paddings at the start and at the end."
  (destructuring-bind (start end size center near far) axis
    (declare (ignore size))
    (if (eq align :stretch)
        (stretched start end keys near far)
        (loop for key in keys
              for at-start = `(,start ,key)
              for at-end = `(,end ,key)
              for last-edge = `(- (,end :self) ,far)
              append (ecase align
                       (:start `((= ,at-start ,near) (<= ,at-end ,last-edge)))
                       (:end `((>= ,at-start ,near) (= ,at-end ,last-edge)))
                       (:center `((>= ,at-start ,near)
                                  (= (,center ,key) (/ (+ ,near ,last-edge) 2)))))))))

(defun stack-constraints (keys &key (direction :vertical) (gap 0) (padding 0)
                                 (align :stretch) fill (name 'stack))
  "KEYS one after another in DIRECTION (:vertical or :horizontal), GAP between
them, inside PADDING. Across they are at ALIGN: :stretch, :start, :center or
:end. What is left over stays at the end, unless FILL, one of KEYS, takes it."
  (check-keys keys)
  (check-direction direction)
  (check-name name)
  (unless (member align '(:stretch :start :center :end))
    (refuse align :align))
  (unless (or (null fill) (member fill keys :test #'equal))
    (refuse fill :subject))
  (let ((gap (check-gap gap)))
    (multiple-value-bind (top right bottom left) (check-padding padding)
      (when keys
        (multiple-value-bind (along across)
            (let ((x `(left right width center-x ,left ,right))
                  (y `(top bottom height center-y ,top ,bottom)))
              (if (eq direction :vertical) (values y x) (values x y)))
          (destructuring-bind (start end size center near far) along
            (declare (ignore center))
            (append (in-line start end keys gap near far fill)
                    (across-constraints keys across align)
                    (wishes name
                            (append (smaller-last-first size keys fill)
                                    ;; what has no size across has the size 0
                                    (unless (eq align :stretch)
                                      (loop for key in keys
                                            collect `((<= (,(third across) ,key) 0)
                                                      (:weak 1/2)))))))))))))

(defun grid-constraints (keys &key (columns 1) (gap 0) (row-gap gap) (padding 0)
                                (name 'grid))
  "KEYS row by row in COLUMNS equal columns that share the width, however many
keys there are, GAP between columns and ROW-GAP between rows, inside PADDING. A
row is as high as its highest cell, and its cells are stretched to it. In a
shortage a row in which fewer cells have a height gives way before a later row
with more; a minimum height on a cell holds its row."
  (check-keys keys)
  (check-name name)
  (unless (typep columns '(integer 1))
    (refuse columns :columns))
  (let ((gap (check-gap gap))
        (row-gap (check-gap row-gap)))
    (multiple-value-bind (top right bottom left) (check-padding padding)
      (when keys
        (let ((rows (loop for rest = keys then (nthcdr columns rest)
                          while rest
                          collect (loop for key in rest repeat columns collect key)))
              (taken (+ left right (* (1- columns) gap))))
          (multiple-value-bind (relations wishes)
              (cell-rows rows columns row-gap top bottom)
            (append (loop for row in rows
                          append (loop for key in row
                                       for column from 0
                                       collect `(= (* ,columns (width ,key))
                                                   (- (width :self) ,taken))
                                       collect `(= (left ,key)
                                                   (+ ,(+ left (* column gap))
                                                      (* ,column (width ,key))))))
                    relations
                    (wishes name wishes))))))))

(defun split-constraints (first second &key (direction :horizontal) (position 50)
                                         (divider 0) (name 'split))
  "Two panes side by side (:horizontal) or below each other (:vertical) with
DIVIDER between them. FIRST gets POSITION percent of the size without the
divider, SECOND the rest. A required minimum moves the divider; a natural size
does not: the wish for the position is stronger than two of them at a position
of 1 percent."
  (check-direction direction)
  (check-name name)
  (unless (and (realp position) (<= 0 position 100))
    (refuse position :position))
  (let ((divider (check-gap divider))
        (panes (list first second)))
    (destructuring-bind (start end size cross-start cross-end)
        (if (eq direction :horizontal)
            '(left right width top bottom)
            '(top bottom height left right))
      (append (in-line start end panes divider 0 0 t)
              (stretched cross-start cross-end panes 0 0)
              (wishes name
                      `(((= (,size ,first)
                            (* ,(/ (rational position) 100) (- (,size :self) ,divider)))
                         (:strong 200))))))))

(defun frame-constraints (body &key header footer (gap 0) (padding 0) (name 'frame))
  "The inside of a card, a fieldset or a dialog: HEADER on top and FOOTER at the
bottom, each a key or NIL, GAP between the parts, inside PADDING. BODY fills
the rest."
  (stack-constraints `(,@(when header (list header)) ,body ,@(when footer (list footer)))
                     :fill body :gap gap :padding padding :name name))

(defun tabs-constraints (tabs pane &key (gap 0) (tab-gap 0) (padding 0) (name 'tabs))
  "TABS, a list of keys, left to right with TAB-GAP between them, all as high as
the highest, and PANE, a key, GAP below them to the end, inside PADDING. No
tabs: the pane alone. A single tab gives way before a pane of natural height;
give the pane a preferred one."
  (check-keys tabs)
  (let ((tab-gap (check-gap tab-gap)))
    (if (null tabs)
        (stack-constraints (list pane) :fill pane :gap gap :padding padding :name name)
        (let ((gap (check-gap gap)))
          (check-name name)
          (multiple-value-bind (top right bottom left) (check-padding padding)
            (append (in-line 'left 'right tabs tab-gap left right)
                    `((= (top ,(first tabs)) ,top))
                    (align 'top tabs)
                    (align 'height tabs)
                    `((= (top ,pane) (+ (bottom ,(first tabs)) ,gap))
                      (= (bottom ,pane) (- (bottom :self) ,bottom)))
                    (stretched 'left 'right (list pane) left right)
                    (wishes name
                            (append (smaller-last-first 'width tabs)
                                    ;; heavier than the hug of a natural pane
                                    `(((<= (height ,(first tabs)) 0) (:weak 2)))))))))))

(defun form-constraints (rows &key (column-gap 0) (row-gap 0) (padding 0) (name 'form))
  "ROWS below each other, each (LABEL FIELD), (NIL FIELD) with the field in the
field column, or (KEY) across both columns. The label column is as wide as its
widest label and no wider; the fields share what is left; a row's cells are
equally high. In a shortage labels give way before fields of the same kind,
both natural or both preferred, unless more labels than fields resist: these
constraints do not know the sizes. A minimum width on a label holds it."
  (check-name name)
  (unless (proper-list-p rows)
    (refuse rows :row))
  (dolist (row rows)
    (unless (and (proper-list-p row) (<= 1 (length row) 2) (car (last row)))
      (refuse row :row)))
  (let* ((column-gap (check-gap column-gap))
         (row-gap (check-gap row-gap))
         (pairs (remove-if-not #'rest rows))
         (labels (remove nil (mapcar #'first pairs)))
         (fields (mapcar #'second pairs))
         (across (mapcar #'first (remove-if #'rest rows))))
    (multiple-value-bind (top right bottom left) (check-padding padding)
      (when rows
        (multiple-value-bind (relations wishes)
            (cell-rows (mapcar (lambda (row) (remove nil row)) rows) 2 row-gap top bottom)
          (append (loop for label in labels collect `(= (left ,label) ,left))
                  (align 'width labels)
                  (loop for field in fields
                        collect `(= (left ,field)
                                    (+ ,(if labels `(right ,(first labels)) left)
                                       ,column-gap))
                        collect `(= (right ,field) (- (right :self) ,right)))
                  (stretched 'left 'right across left right)
                  relations
                  (wishes name
                          (append wishes
                                  ;; widening the column would please every
                                  ;; field that hugs its natural width
                                  (when labels
                                    `(((<= (width ,(first labels)) 0)
                                       (:weak ,(1+ (length fields))))))))))))))
