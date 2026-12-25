(asdf:load-system "lisp-graphics/window")

(defpackage #:counter-demo
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui)
                    (#:window #:lisp-graphics/window)))
(in-package #:counter-demo)

(defclass counter (ui:component)
  ((total :initform 0 :accessor total)))

(defmethod ui:view ((self counter))
  (ui:column
   (list (ui:label (format nil "Total ~D" (total self)))
         (ui:button "Add two" :id "add" :on-activate :increment :value 2))
   :padding 20 :gap 10))

(defmethod ui:handle-action ((self counter) (verb (eql :increment)) event)
  (incf (total self) (ui:event-value event)))
