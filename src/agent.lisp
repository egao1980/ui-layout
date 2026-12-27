(in-package #:ui-layout)

;;; Constraints an agent wants (brief: "Layout rules contract", Agents).
;;;
;;; Rules of this file:
;;; - An agent reads the constraints of a node, rules included, with
;;;   UI-NODE-PROPS. It changes nothing itself: the program gets a message, if it
;;;   takes any, and decides what its next tree has.
;;; - Who may read and who may ask for a change is ui-protocol's to say; its
;;;   conditions pass.

(defgeneric layout-change-message (program key-path constraints)
  (:documentation "The message that tells PROGRAM an agent wants CONSTRAINTS for
the constrained node at KEY-PATH, or NIL: PROGRAM takes no such change. Called on
the thread of AGENT-CHANGE-CONSTRAINTS; it only makes data.")
  (:method (program key-path constraints)
    (declare (ignore program key-path constraints))
    nil))

(defun designated-run (run)
  "The live run RUN designates, as ui-protocol's agent functions have it: a run, its
name, or NIL for the current run, else the only live one. NIL when there is none."
  (cond ((stringp run) (ui-protocol:find-ui-run run))
        (run run)
        (ui-protocol:*ui* ui-protocol:*ui*)
        (t (let ((runs (ui-protocol:ui-runs)))
             (and runs (null (rest runs))
                  (ui-protocol:find-ui-run (getf (first runs) :name)))))))

(defun mentioned-subjects (constraints)
  "The subjects CONSTRAINTS name, those in the sets of elements included."
  (let ((subjects '()))
    (flet ((note (relation)
             (loop for (nil subject) in (relation-mentions relation)
                   do (pushnew subject subjects :test #'equal))))
      (dolist (constraint constraints)
        (if (element-p constraint)
            (dolist (set (ruleset-sets (parse-element constraint)))
              (loop for (nil relation) in (set-constraints set) do (note relation)))
            (note (nth-value 1 (constraint-parts constraint))))))
    (nreverse subjects)))

(defun agent-children (entry constraints)
  "The children an agent may name in the node ENTRY of UI-TREE is about: those it
sees there, and those the present CONSTRAINTS name, which may be hidden from it."
  (let ((children (loop for child in (getf entry :children)
                        collect (first (last (getf child :path))))))
    ;; a set that never applied may name what cannot be a child beside these
    (dolist (subject (mentioned-subjects constraints) children)
      (when (and (key-p subject)
                 (not (logic-protocol:logic-variable-p subject))
                 (not (member (subject-text subject) (cons :self children)
                              :key #'subject-text :test #'string=)))
        (setf children (append children (list subject)))))))

(defun agent-change-constraints (key-path constraints &key run)
  "Give the program of RUN the CONSTRAINTS an agent wants for the constrained node
at KEY-PATH, rules included. RUN is a run, its name, or NIL as for UI-TREE. -> T

The node is read as UI-NODE-PROPS reads it; one that is no constrained node, or is
or stands in a secret one, is refused (:node). CONSTRAINTS are checked as
CONSTRAINED checks them. A program for which LAYOUT-CHANGE-MESSAGE answers NIL
refuses them (:program). The :agent-access policy is asked for :CONSTRAIN. Then
the message is sent."
  (let* ((run (or (designated-run run) run))
         (present (getf (ui-protocol:ui-node-props key-path :run run) :constraints :none))
         (entry (ui-protocol:ui-tree :run run :root key-path :depth 1)))
    ;; the constraints of a secret node read as :REDACTED, or as NIL when it has
    ;; none; its name is :REDACTED either way
    (when (or (not (listp present)) (eq :redacted (getf entry :name)))
      (refuse key-path :node))
    (check-constraints constraints (agent-children entry present))
    (let ((message (layout-change-message (ui-protocol:ui-run-program run)
                                          key-path constraints)))
      (unless message
        (refuse key-path :program))
      (ui-protocol:ui-check-access run :constrain
                                   :resource (ui-protocol:ui-path-string key-path)
                                   :context '((role :group)))
      (ui-protocol:ui-send message run)
      t)))
