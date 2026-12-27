(in-package #:ui-layout/gallery)

;;; Gallery programs that use the CONSTRAINED container (brief: "UY contract",
;;; Gallery).
;;;
;;; Rules of this file:
;;; - A program is a class with UI-INIT, UI-UPDATE and UI-VIEW; its handlers
;;;   are messages as data. Constraints are built with ui-layout's helpers.
;;; - A script step is (:fire KEY-PATH EVENT . PAYLOAD) or (:view-fact NAME
;;;   VALUE); a check is (:prop KEY-PATH PROP VALUE), (:children KEY-PATH KEYS),
;;;   (:quit-p BOOLEAN), (:rectangles RECTANGLES) or (:infeasible KEY-PATH IDS).
;;;   Scripts and checks are fresh lists on every call.
;;; - A name is dispatched by EQL methods: an unknown name has no method,
;;;   which is an error.

(defun layout-gallery-names ()
  "The names of the gallery's programs."
  (list :workbench :dialog))

(defgeneric layout-gallery-program (name)
  (:documentation "A program for MAKE-HEADLESS-UI, by NAME."))

(defgeneric layout-gallery-script (name)
  (:documentation "The script of the program NAME: a fresh list of steps."))

(defgeneric layout-gallery-checks (name)
  (:documentation "What holds after the script of the program NAME: a fresh
list of checks."))

(defun fact-step (key-path what value)
  "The step in which the display reports the layout fact WHAT of KEY-PATH."
  (list :view-fact (layout:layout-fact-name key-path what) value))

(defun full-height (keys)
  "Constraints: every key spans the container from top to bottom."
  (append (layout:align 'layout:top (cons :self keys))
          (layout:align 'layout:bottom (cons :self keys))))

;;; ---- :workbench: panels in a row, a wished width, a panel that comes and goes ----

(defclass workbench ()
  ()
  (:documentation "Three panels in a row. The model is (:wish WIDTH :side
BOOLEAN): the wished width of the navigation and whether the side panel shows."))

(defmethod ui:ui-init ((program workbench))
  (list :wish 240 :side t))

(defgeneric workbench-after (kind model arguments)
  (:documentation "The workbench's MODEL after the message KIND with ARGUMENTS.")
  (:method (kind model arguments)
    (declare (ignore kind arguments))
    model)
  (:method ((kind (eql :nav-size)) model arguments)
    (list :wish (first arguments) :side (getf model :side)))
  (:method ((kind (eql :toggle-side)) model arguments)
    (declare (ignore arguments))
    (list :wish (getf model :wish) :side (not (getf model :side)))))

(defmethod ui:ui-update ((program workbench) model message)
  (if (consp message)
      (workbench-after (first message) model (rest message))
      (workbench-after message model '())))

(defun workbench-constraints (keys wish side-p)
  (append (layout:row keys :gap 8 :within :self)
          (full-height keys)
          `((>= (layout:width "editor") 400)
            ,@(when side-p
                '((:constraint equal-sides
                               (= (layout:width "nav") (layout:width "side"))
                   :strength :medium)))
            (:constraint nav-wide (= (layout:width "nav") ,wish) :strength :weak))))

(defmethod ui:ui-view ((program workbench) model)
  (let* ((wish (getf model :wish))
         (side-p (getf model :side))
         (keys (if side-p '("nav" "editor" "side") '("nav" "editor"))))
    (ui:window
     (list (ui:stack (list (ui:slider "nav-size" :key "nav-size" :label "Navigation width"
                                                 :value wish :on-change :nav-size)
                           (ui:button "Side panel" :key "toggle-side"
                                                   :on-click :toggle-side))
                     :key "tools" :direction :horizontal)
           (layout:constrained
            (list (ui:text "Files" :key "nav")
                  (ui:text "Editor" :key "editor")
                  (when side-p (ui:text "Outline" :key "side")))
            :key "work"
            :constraints (workbench-constraints keys wish side-p)))
     :key "main" :title "Workbench")))

(defmethod layout-gallery-program ((name (eql :workbench)))
  (make-instance 'workbench))

(defmethod layout-gallery-script ((name (eql :workbench)))
  (list (fact-step '("main" "work") :width 1000)
        (fact-step '("main" "work") :height 600)
        (list :fire (list "main" "tools" "nav-size") :change 300)
        (fact-step '("main" "work") :width 700)
        (list :fire (list "main" "tools" "toggle-side") :click)))

(defmethod layout-gallery-checks ((name (eql :workbench)))
  (list (list :children (list "main" "work") (list "nav" "editor"))
        (list :prop (list "main" "tools" "nav-size") :value 300)
        (list :rectangles (list (list (list "main" "work" "nav") 0 0 292 600)
                                (list (list "main" "work" "editor") 300 0 400 600)))
        (list :quit-p nil)))

;;; ---- :dialog: content sizes, and a width at which they cannot hold ----

(defclass dialog ()
  ()
  (:documentation "A label and a field on one line, two buttons at the bottom
right, placed by content sizes. The model is the field's value."))

(defmethod ui:ui-init ((program dialog))
  "")

(defmethod ui:ui-update ((program dialog) model message)
  (if (and (consp message) (eq :field (first message)))
      (second message)
      model))

(defun dialog-constraints ()
  (list '(= (layout:left "label") 12)
        '(= (layout:top "label") 12)
        '(= (layout:left "field") (+ (layout:right "label") 8))
        '(= (layout:right "field") (- (layout:width :self) 12))
        '(= (layout:center-y "field") (layout:center-y "label"))
        '(= (layout:right "ok") (- (layout:width :self) 12))
        '(= (layout:bottom "ok") (- (layout:height :self) 12))
        '(= (layout:right "cancel") (- (layout:left "ok") 8))
        '(= (layout:top "cancel") (layout:top "ok"))
        '(:constraint same-buttons (= (layout:width "cancel") (layout:width "ok"))
          :strength :medium)))

(defmethod ui:ui-view ((program dialog) model)
  (ui:window
   (list (layout:constrained
          (list (ui:text "Name" :key "label")
                (ui:text-input "field" :key "field" :value model :on-change :field)
                (ui:button "OK" :key "ok")
                (ui:button "Cancel" :key "cancel"))
          :key "form"
          :constraints (dialog-constraints)))
   :key "main" :title "Dialog"))

(defmethod layout-gallery-program ((name (eql :dialog)))
  (make-instance 'dialog))

(defmethod layout-gallery-script ((name (eql :dialog)))
  (let ((form '("main" "form")))
    (flet ((child (key) (append form (list key))))
      (list (fact-step form :width 320)
            (fact-step form :height 160)
            (fact-step (child "label") :natural-width 40)
            (fact-step (child "label") :min-width 40)
            (fact-step (child "label") :natural-height 16)
            (fact-step (child "field") :min-width 120)
            (fact-step (child "field") :natural-height 24)
            (fact-step (child "ok") :natural-width 60)
            (fact-step (child "ok") :natural-height 28)
            (fact-step (child "cancel") :natural-width 80)
            (fact-step (child "cancel") :natural-height 28)
            (list :fire (child "field") :change "Ada")
            (fact-step form :width 180)))))

(defmethod layout-gallery-checks ((name (eql :dialog)))
  (list (list :prop (list "main" "form" "field") :value "Ada")
        (list :infeasible (list "main" "form")
              (list :container-width 0 2 3
                    (layout:layout-content-id :min-width "label")
                    (layout:layout-content-id :min-width "field")))
        (list :quit-p nil)))

;;; ---- the names of ui-protocol/gallery ----
;;;
;;; What records or probes a gallery takes a program, its script and its checks
;;; by these names, from ui-protocol's package or from this one.

(defun gallery-names ()
  "As LAYOUT-GALLERY-NAMES."
  (layout-gallery-names))

(defun gallery-program (name)
  "As LAYOUT-GALLERY-PROGRAM."
  (layout-gallery-program name))

(defun gallery-script (name)
  "As LAYOUT-GALLERY-SCRIPT."
  (layout-gallery-script name))

(defun gallery-checks (name)
  "As LAYOUT-GALLERY-CHECKS."
  (layout-gallery-checks name))

(defun gallery-agent-script (name)
  "The script of the program NAME as an agent does it: a :FIRE step is
(:act KEY-PATH ACTION [VALUE]), for UI-ACT; a :VIEW-FACT step stays, a display
reports it. A fresh list."
  (loop for step in (layout-gallery-script name)
        collect (if (eq :fire (first step))
                    (cons :act (rest step))
                    step)))
