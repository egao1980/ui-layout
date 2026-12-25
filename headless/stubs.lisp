(in-package #:ui-layout/headless)

;;; Stubs of the UY contract (see src/stubs.lisp).

(defun headless-layout (run key-path &key (view :display) violation)
  (declare (ignore run key-path view violation))
  (error "ui-layout: ~S is not implemented" 'headless-layout))

(defun headless-rectangles (run &key (view :display) backend)
  (declare (ignore run view backend))
  (error "ui-layout: ~S is not implemented" 'headless-rectangles))
