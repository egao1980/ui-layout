(in-package #:ui-layout)

;;; The vocabulary's containers as constraint sets (brief: "UY2 contract",
;;; Containers as constraint sets). STUBS: the contract is written, the code is
;;; not.

(defun not-implemented (name)
  "Signal that NAME, an exported name of the UY2 contract, has no code yet."
  (error "ui-layout: ~(~A~) is not implemented" name))

(defun stack-constraints (keys &key (direction :vertical) (gap 0) (padding 0)
                                 (align :stretch) fill (name 'stack))
  "KEYS one after another in DIRECTION, GAP between them, PADDING around them."
  (declare (ignore keys direction gap padding align fill name))
  (not-implemented 'stack-constraints))

(defun grid-constraints (keys &key (columns 1) (gap 0) (row-gap gap) (padding 0)
                                (name 'grid))
  "KEYS row by row in COLUMNS equal columns."
  (declare (ignore keys columns row-gap padding name))
  (not-implemented 'grid-constraints))

(defun split-constraints (first second &key (direction :horizontal) (position 50)
                                         (divider 0) (name 'split))
  "Two panes with DIVIDER between them, FIRST at POSITION percent."
  (declare (ignore first second direction position divider name))
  (not-implemented 'split-constraints))

(defun frame-constraints (body &key header footer (gap 0) (padding 0) (name 'frame))
  "A card's, a fieldset's or a dialog's frame: BODY fills what HEADER and FOOTER leave."
  (declare (ignore body header footer gap padding name))
  (not-implemented 'frame-constraints))

(defun tabs-constraints (tabs pane &key (gap 0) (tab-gap 0) (padding 0) (name 'tabs))
  "TABS in a strip, PANE below it."
  (declare (ignore tabs pane gap tab-gap padding name))
  (not-implemented 'tabs-constraints))

(defun form-constraints (rows &key (column-gap 0) (row-gap 0) (padding 0) (name 'form))
  "ROWS of (LABEL FIELD), (NIL FIELD) or (KEY), the labels in one column."
  (declare (ignore rows column-gap row-gap padding name))
  (not-implemented 'form-constraints))
