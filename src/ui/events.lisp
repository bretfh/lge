(defpackage #:lisp-graphics/ui/events
  (:use #:cl)
  (:documentation "The data delivered by a control at activation or text commit.")
  (:export #:event #:make-event #:event-id #:event-subject #:event-value))
(in-package #:lisp-graphics/ui/events)

(defstruct (event (:constructor make-event (id subject value)) (:copier nil))
  "One action on a visible control. The subject identifies what was edited."
  (id nil :read-only t) (subject nil :read-only t) (value nil :read-only t))

(setf (documentation 'make-event 'function) "An event as a control sends it, with the control's ID, its SUBJECT and its VALUE."
      (documentation 'event-id 'function) "Read the visible control ID at activation."
      (documentation 'event-subject 'function) "Read the subject supplied by the view when the interaction began."
      (documentation 'event-value 'function) "Read the button value or committed text. A field always returns a string.")
