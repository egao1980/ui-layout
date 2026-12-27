(in-package #:ui-layout/tests)

;;; A run and its views on the two ends of ui-wire, in one image. Sizes go up as the
;;; wire's facts, rectangles come back in its message LAYOUT (wire 1.3).

(defstruct run-end
  "The run's side: an endpoint whose AFTER-TURN brings the layouts up to date."
  endpoint layouts)

(defun lay-out-behind-wire (run)
  "-> a RUN-END, joined as the README of ui-layout says."
  (let ((end (make-run-end)))
    (setf (run-end-endpoint end)
          (ui-wire:make-wire-endpoint
           run :after-turn (lambda (lost)
                             (dolist (view lost)
                               (repeat-view-layouts (run-end-layouts end) view))
                             (update-view-layouts (run-end-layouts end))))
          (run-end-layouts end)
          (make-view-layouts
           run (lambda (view commit rectangles)
                 (ui-wire:wire-send-layout (run-end-endpoint end) view commit rectangles))))
    end))

(defclass noting-channel (ui-wire:wire-channel)
  ((inner :initarg :inner :reader inner-channel)
   (note :initarg :note :reader channel-note))
  (:documentation "INNER, with NOTE called on each text that is read from it."))

(defmethod ui-wire:channel-send ((channel noting-channel) text)
  (ui-wire:channel-send (inner-channel channel) text))

(defmethod ui-wire:channel-receive ((channel noting-channel) &key (timeout 0))
  (let ((text (ui-wire:channel-receive (inner-channel channel) :timeout timeout)))
    (when (stringp text)
      (funcall (channel-note channel) text))
    text))

(defmethod ui-wire:channel-close ((channel noting-channel))
  (ui-wire:channel-close (inner-channel channel)))

(defmethod ui-wire:channel-open-p ((channel noting-channel))
  (ui-wire:channel-open-p (inner-channel channel)))

(defstruct seat
  "A view behind a wire: ui-wire's view, its connection, its end of the channel, and how
many messages LAYOUT it has read."
  end view connection channel
  (steps 0))

(defun connect-seat (seat)
  "SEAT on a new channel: the first one, or a return."
  (multiple-value-bind (run-channel view-channel) (ui-wire:make-memory-channel-pair)
    (flet ((note (text)
             (when (equal "layout" (gethash "type" (json-protocol:decode text)))
               (incf (seat-steps seat)))))
      (setf (seat-connection seat)
            (ui-wire:wire-accept (run-end-endpoint (seat-end seat)) run-channel)
            (seat-channel seat)
            (make-instance 'noting-channel :inner view-channel :note #'note)))
    (ui-wire:wire-view-connect (seat-view seat) (seat-channel seat))
    seat))

(defun take-seat (end &rest options)
  "A view of wire 1.3, or as OPTIONS of MAKE-WIRE-VIEW say."
  (connect-seat (make-seat :end end
                           :view (apply #'ui-wire:make-wire-view
                                        (append options '(:minor 3))))))

(defun seat-report (seat key-path &rest plist)
  (loop for (what value) on plist by #'cddr
        do (ui-wire:wire-view-set-fact (seat-view seat) (layout-fact-name key-path what) value)))

(defun run-turn (seats)
  "The run reads what came and answers."
  (dolist (seat seats)
    (ui-wire:wire-pump (seat-connection seat))))

(defun turn (seats)
  "One turn of the run and of every view: a round trip."
  (run-turn seats)
  (dolist (seat seats)
    (ui-wire:wire-view-pump (seat-view seat))))

(defun seat-rectangle (seat run key-path)
  "Where SEAT was told to put the node of RUN at KEY-PATH, or NIL."
  (declare (ignore run))
  (ui-wire:wire-view-rectangle (seat-view seat) key-path))
