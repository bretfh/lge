(in-package #:lisp-graphics/studio)

(defvar *templates* nil)

(defun register-template (name title function)
  (setf *templates* (append (remove name *templates* :key #'first) (list (list name title function))))
  name)

(defun templates ()
  (loop for (name title) in *templates* collect (list name title)))

(defun template-files (template name &key (file name) pathname uses)
  (multiple-value-bind (depends components files)
      (funcall (or (third (assoc template *templates*)) (error "No template named ~S" template)) name file)
    (cons (format nil "(asdf:defsystem ~S
~@[  :pathname ~S~%~]  :depends-on (~{~S~^ ~})
  :entry-point \"~A:start\"
  :serial t
  :components (~{(:file ~S)~^~%               ~}))~%"
                  name pathname (append uses depends) name components)
          files)))

(defun package-file (name &rest nicknames)
  (format nil "(defpackage #:~A
  (:use #:cl)~@[
  (:local-nicknames ~{(#:~A #:~A)~^~%                    ~})~]
  (:export #:start))~%" name (loop for (nickname package) on nicknames by #'cddr
                                   append (list nickname package))))

(defun window-file (package class design &optional own-package)
  (format nil "~@[~A~%~](in-package #:~A)

(defclass ~A (ui:component) ())
~{~%~A~%~}" own-package package class (mapcar #'cdr (b::view-forms design class))))

(defun handler-text (class action &optional (body "(declare (ignore event))"))
  (format nil "(defmethod ui:handle-action ((self ~A) (action (eql :~A)) event)~%  ~A)~%" class action body))

(defun window-project (design-template)
  (lambda (name file)
    (values '("lisp-graphics/ui") (list "package" "main" file)
            (list (cons "package.lisp" (package-file name "ui" "lisp-graphics/ui" "app" "lisp-graphics/app"))
                  (cons "main.lisp" (window-file name "main" (b:new-design :name name :template design-template)))
                  (cons (format nil "~A.lisp" file)
                        (format nil "(in-package #:~A)

~A
(defun start ()
  (app:run (lambda () (make-instance 'main)) :backend :sdl :title ~S))~%"
                                name
                                (handler-text "main" "start"
                                              (format nil "(declare (ignore event))~%  (format t \"Hello from ~A~~%\")" name))
                                name))))))

(defun file-contents (project template name package owner)
  (let ((class (car (last (uiop:split-string name :separator "/")))))
    (ecase template
      (:blank (format nil "(in-package #:~A)~%" package))
      (:window
       (let* ((text (and owner (read-text (source-file-path owner))))
              (nickname (and text (search "(#:ui #:lisp-graphics/ui)" text :test #'char-equal)))
              (own (format nil "~A/~A" (project-name project) class))
              (design (b:new-design :name (string-capitalize (substitute #\Space #\- class)) :template :window)))
         (if nickname (window-file package class design)
             (window-file own class design
                          (format nil "(defpackage #:~A
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui))
  (:export #:~A))~%" own class))))))))

(register-template :blank "Blank"
  (lambda (name file)
    (values nil (list "package" file)
            (list (cons "package.lisp" (package-file name))
                  (cons (format nil "~A.lisp" file)
                        (format nil "(in-package #:~A)

(defun start ()
  )~%" name))))))

(register-template :window "Window" (window-project :window))
(register-template :illustration "Illustration" (window-project :illustration))

(register-template :2d "2D"
  (lambda (name file)
    (values '("lisp-graphics/render") (list "package" file)
            (list (cons "package.lisp" (package-file name "app" "lisp-graphics/app" "core" "lisp-graphics/core"
                                                     "render" "lisp-graphics/render"))
                  (cons (format nil "~A.lisp" file)
                        (format nil "(in-package #:~A)

(defparameter *width* 960)
(defparameter *height* 540)
(defparameter *speed* 320)

(defclass world (core:scene)
  ((x :initform (/ *width* 2) :accessor x)
   (y :initform (/ *height* 2) :accessor y)
   (dx :initform 0 :accessor dx)
   (dy :initform 0 :accessor dy)))

(defmethod core:enter ((self world) host)
  (loop for (key press release) in '((:left (:dx -1) (:dx 0)) (:right (:dx 1) (:dx 0))
                                     (:up (:dy -1) (:dy 0)) (:down (:dy 1) (:dy 0)))
        do (app:bind-action host press :key key)
           (app:bind-action host release :key key :edge :release)))

(defmethod core:handle-event ((self world) event)
  (when (consp event)
    (case (first event)
      (:dx (setf (dx self) (second event)))
      (:dy (setf (dy self) (second event))))))

(defmethod core:advance ((self world) seconds)
  (setf (x self) (max 20 (min (- *width* 20) (+ (x self) (* *speed* (dx self) seconds))))
        (y self) (max 20 (min (- *height* 20) (+ (y self) (* *speed* (dy self) seconds)))))
  (core:invalidate self))

(defmethod core:next-wakeup ((self world)) 1/60)

(defmethod core:render ((self world) (host app:context))
  (flet ((scale (value size) (round (* 65535 (/ value size)))))
    (render:sprites host \"player\"
                    (vector (scale (x self) *width*) (scale (y self) *height*) 0 40)
                    (vector #x81deca)
                    :width *width* :height *height* :clear #(0.06 0.08 0.12))))

(defun start ()
  (app:run (lambda () (make-instance 'world)) :backend :sdl :title ~S
           :width *width* :height *height*))~%" name name))))))

(defparameter *starting-scene* "{
  \"version\": 1,
  \"name\": ~S,
  \"entry\": \"main\",
  \"scenes\": [
    {
      \"id\": \"main\",
      \"name\": ~S,
      \"nodes\": [
        {\"id\": \"root\", \"type\": \"Group\", \"name\": ~S, \"props\": {}},
        {\"id\": \"floor\", \"type\": \"Box\", \"name\": \"Floor\", \"parent\": \"root\",
         \"props\": {\"y\": -0.2, \"width\": 10, \"height\": 0.4, \"depth\": 10, \"colour\": \"#3a4a5e\"}},
        {\"id\": \"player\", \"type\": \"Player\", \"name\": \"Player\", \"parent\": \"root\", \"props\": {\"y\": 0}}
      ]
    }
  ]
}
")

(register-template :3d "3D"
  (lambda (name file)
    (values '("lisp-graphics/scene") (list "package" file)
            (list (cons "package.lisp" (package-file name "app" "lisp-graphics/app" "core" "lisp-graphics/core"
                                                     "world" "lisp-graphics/world" "render" "lisp-graphics/render"))
                  (cons (format nil "~A.json" file) (format nil *starting-scene* name name name))
                  (cons (format nil "~A.lisp" file)
                        (format nil "(in-package #:~A)

(defparameter *scene*
  (uiop:read-file-string (asdf:system-relative-pathname ~S \"~A.json\")))

(defclass level (core:scene)
  ((world :initform (world:make-world (world:parse-project *scene*)) :reader world)
   (keys :initform nil :accessor keys)))

(defmethod core:handle-event ((self level) event)
  (when (consp event)
    (let ((key (app:key-name (second event))))
      (case (first event)
        (:key (pushnew key (keys self) :test #'equal))
        (:key-up (setf (keys self) (remove key (keys self) :test #'equal)))))))

(defmethod core:advance ((self level) seconds)
  (world:advance (world self) :seconds seconds :keys (keys self))
  (core:invalidate self))

(defmethod core:next-wakeup ((self level)) 1/60)

(defmethod core:render ((self level) (host app:context))
  (render:draw-world host (world self) :camera :fit))

(defun start ()
  (app:run (lambda () (make-instance 'level)) :backend :sdl :title ~S))~%" name name file name))))))

(register-template :console "Console"
  (lambda (name file)
    (values nil (list "package" file)
            (list (cons "package.lisp" (package-file name))
                  (cons (format nil "~A.lisp" file)
                        (format nil "(in-package #:~A)

(defun start ()
  (format t \"Hello from ~A~~%\"))~%" name name))))))
