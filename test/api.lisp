(require :asdf)

(asdf:load-system "lisp-graphics/world")

(defpackage #:courtyard-demo
  (:use #:cl)
  (:local-nicknames (#:world #:lisp-graphics/world)))
(in-package #:courtyard-demo)

(let* ((project (world:load-project "examples/courtyard/project.json"))
       (level (world:make-world project))
       (gate (world:find-actor level "west")))
  (world:interact level :target gate)
  (world:advance level :seconds 1.0)
  (assert (= 1 (world:state-value gate "amount"))))

(let* ((project (world:load-project "examples/courtyard/project.json"))
       (level (world:make-world project)))
  (assert (null (world:find-actor level "absent")))
  (dolist (actor (list nil (world:find-actor (world:make-world project) "west")))
    (assert (handler-case (world:interact level :target actor) (error () t))))
  (assert (handler-case (progn (world:advance level :seconds -1) nil) (type-error () t))))
(assert (not (find-package :lisp-graphics/ui)))

(asdf:load-system "lisp-graphics/draft")

(defpackage #:editor-demo
  (:use #:cl)
  (:local-nicknames (#:world #:lisp-graphics/world)
                    (#:draft #:lisp-graphics/draft)))
(in-package #:editor-demo)

(let* ((project (world:load-project "examples/courtyard/project.json"))
       (draft (draft:open-draft project))
       (edit (draft:propose-property-change
              draft :scene "main" :node "west"
              :property "speed" :value 2 :unit "fraction/s")))
  (multiple-value-bind (proposal candidate) (draft:preview draft edit)
    (assert proposal)
    (assert (zerop (length (draft:history draft))))
    (let ((stale (draft:propose-property-change draft :scene "main" :node "west"
                                               :property "speed" :value 3)))
      (draft:commit draft edit)
      (assert (equalp candidate (draft:project draft)))
      (assert (handler-case (progn (draft:commit draft stale) nil) (draft:operation-error () t)))
      (draft:undo draft)
      (assert (equalp project (draft:project draft)))
      (draft:redo draft)
      (assert (equalp candidate (draft:project draft))))))
(asdf:load-system :lisp-graphics/game)
(assert (not (find-package :lisp-graphics/serve/socket)))
(assert (not (find-package :clack)))

(asdf:load-system "lisp-graphics/render")
(assert (not (find-package :clack)))
(assert (equal "triangle" (lisp-graphics/render:layout "triangle" '(position 3 :f32))))
(assert (= 12 (lisp-graphics/gl/layout:stride (lisp-graphics/gl/layout:named "triangle"))))

(asdf:load-system "lisp-graphics/ui")

(defpackage #:counter-demo
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui)))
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

(let ((c (make-instance 'counter)))
  (ui:with-view (host c)
    (ui:click host "add")
    (assert (= 2 (total c)))))
(assert (not (find-package :lisp-graphics/sdl)))

(defclass editor (ui:component)
  ((key :initform "speed" :accessor subject)
   (last :initform nil :accessor result)))

(defmethod ui:view ((self editor))
  (ui:column
   (list (ui:text-field "1" :id "field" :on-commit :edit :subject (subject self)))))

(defmethod ui:handle-action ((self editor) (verb (eql :edit)) event)
  (setf (result self) (list (ui:event-id event) (ui:event-subject event) (ui:event-value event))))

(let ((editor (make-instance 'editor)))
  (ui:with-view (host editor)
    (ui:click host "field")
    (ui:send-input host '(:text "7") '(:key 41 0))
    (assert (null (result editor)))
    (ui:click host "field")
    (ui:send-input host '(:composition "2") '(:text "2"))
    (setf (subject editor) "gravity")
    (ui:invalidate editor)
    (ui:send-input host)
    (ui:send-input host '(:key 40 0))
    (assert (equal (result editor) '("field" "speed" "2")))))
(format t "~&PASS public API, headless loads, click, edit identity, draft history and stale input~%")
