(in-package #:lisp-graphics/studio)

(defclass template ()
  ((title :initarg :title :reader template-title)
   (uses :initarg :uses :initform nil :reader template-uses)
   (nicknames :initarg :nicknames :initform nil :reader template-nicknames)))

(defgeneric starting-code (template name file))
(defgeneric starting-files (template name file))
(defgeneric file-text (template project name package beside))

(defvar *templates* nil)
(defun templates () *templates*)
(defun register-template (name template)
  (setf *templates* (append (remove name *templates* :key #'car) (list (cons name template))))
  template)

(defgeneric template (designator)
  (:method ((template template)) template)
  (:method ((name symbol)) (or (cdr (assoc name *templates*)) (error "No template named ~S" name))))

(defun package-definition (name nicknames &optional (export "start"))
  (format nil "(defpackage #:~A
  (:use #:cl)~@[
  (:local-nicknames ~:{(#:~A #:~A)~:^~%                    ~})~]
  (:export #:~A))~%" name nicknames export))

(defun in-package-text (package) (format nil "(in-package #:~A)~%" package))

(defmethod starting-files ((template template) name file)
  (list (cons (format nil "~A.lisp" file)
              (format nil "~A~A~%~A~%" (package-definition name (template-nicknames template))
                      (in-package-text name) (starting-code template name file)))))

(defmethod file-text ((template template) project name package beside)
  (declare (ignore project name beside))
  (in-package-text package))

(defun system-definition (template name file &key directory uses)
  (format nil "(asdf:defsystem ~S
~@[  :pathname ~S~%~]  :depends-on (~{~S~^ ~})
  :entry-point \"~A:start\"
  :serial t
  :components (~{(:file ~S)~^~%               ~}))~%"
          name directory (append uses (template-uses template)) name
          (loop for (file) in (starting-files template name file)
                when (equal "lisp" (pathname-type file)) collect (pathname-name file))))

(defun new-project (name &key (in (uiop:getcwd)) (template :window))
  (let* ((name (check-name name)) (template (template template))
         (parent (uiop:ensure-directory-pathname (if (stringp in) (native-path in) in)))
         (directory (uiop:subpathname (merge-pathnames parent (uiop:getcwd)) name :type :directory)))
    (when (uiop:directory-exists-p directory) (error "~A exists. Open it or choose another name." directory))
    (loop for (file . text) in (acons (format nil "~A.asd" name) (system-definition template name name)
                                      (starting-files template name name))
          do (write-text (merge-pathnames file directory) text))
    (asdf:clear-source-registry)
    (open-project directory)))

(defclass blank-template (template) ())
(defmethod starting-code ((template blank-template) name file)
  (declare (ignore name file))
  "(defun start ()
  )")

(defclass console-template (template) ())
(defmethod starting-code ((template console-template) name file)
  (declare (ignore file))
  (format nil "(defun start ()
  (format t \"Hello from ~A~~%\"))" name))

(defclass window-template (template)
  ((artwork :initarg :artwork :initform nil :reader template-artwork)))

(defun window-code (class title &optional artwork)
  (let ((prefix (if (equal class "main") "" (format nil "~A-" class))))
    (format nil "(defclass ~A (ui:component) ())

(defparameter *~Astyles*
  (ui:stylesheet
   '(\".window\" :color \"#30304c\" :background-color \"#fff3de\" :text-align \"center\")
   '(\".title\" :font-family \"Serif\" :font-size 32 :font-weight \"bold\")
   '(\".primary\" :background-color \"#373961\" :color \"#fffaf0\" :border-radius 20 :font-size 15 :font-weight \"bold\")
   '(\".primary:hover\" :background-color \"#555887\")
   '(\".primary:active\" :background-color \"#252743\")))

~@[~A
~](defmethod ui:view ((self ~A))
  (ui:column
   (list ~:[~*~;(ui:picture 320 180 ~A :height 200)
         ~](ui:label ~S :class \"title\" :width :grow :height 50)
         (ui:button \"Start\" :id \"start\" :class \"primary\" :on-activate :start :width 182 :height 42))
   :class \"window\" :stylesheet *~Astyles* :align :center :justify :center
   :gap 10 :padding 18 :width :grow :height :grow))
" class prefix
            (when artwork (b:artwork-definition "*artwork*" (b:starting-artwork))) class artwork "*artwork*" title prefix)))

(defun window-text (package class title)
  (format nil "~A~%~A" (in-package-text package) (window-code class title)))

(defun handler-text (class action &optional (body "(declare (ignore event))"))
  (format nil "(defmethod ui:handle-action ((self ~A) (action (eql :~A)) event)~%  ~A)~%" class action body))

(defmethod starting-code ((template window-template) name file)
  (declare (ignore file))
  (format nil "~A
~A
(defun start ()
  (app:run (lambda () (make-instance 'main)) :backend :sdl :title ~S))"
          (window-code "main" name (template-artwork template))
          (handler-text "main" "start" (format nil "(declare (ignore event))~%  (format t \"Hello from ~A~~%\")" name))
          name))

(defmethod file-text ((template window-template) project name package beside)
  (let* ((class (car (last (uiop:split-string name :separator "/"))))
         (title (string-capitalize (substitute #\Space #\- class)))
         (own (format nil "~A/~A" (project-name project) class)))
    (if (and beside (search "(#:ui #:lisp-graphics/ui)" beside :test #'char-equal))
        (window-text package class title)
        (concatenate 'string (package-definition own '(("ui" "lisp-graphics/ui")) class)
                     (window-text own class title)))))

(defclass sprite-template (template) ())
(defmethod starting-code ((template sprite-template) name file)
  (declare (ignore file))
  (format nil "(defparameter *width* 960)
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
           :width *width* :height *height*))" name))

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

(defclass scene-template (template) ())
(defmethod starting-code ((template scene-template) name file)
  (format nil "(defparameter *scene*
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
  (app:run (lambda () (make-instance 'level)) :backend :sdl :title ~S))" name file name))
(defmethod starting-files ((template scene-template) name file)
  (acons (format nil "~A.json" file) (format nil *starting-scene* name name name) (call-next-method)))

(loop for (name class . initargs) in
      '((:blank blank-template :title "Blank")
        (:window window-template :title "Window" :uses ("lisp-graphics/ui" "lisp-graphics/canvas")
         :nicknames (("ui" "lisp-graphics/ui") ("app" "lisp-graphics/app")
                     ("core" "lisp-graphics/core") ("canvas" "lisp-graphics/canvas")))
        (:illustration window-template :title "Illustration" :artwork t :uses ("lisp-graphics/ui" "lisp-graphics/canvas")
         :nicknames (("ui" "lisp-graphics/ui") ("app" "lisp-graphics/app")
                     ("core" "lisp-graphics/core") ("canvas" "lisp-graphics/canvas")))
        (:2d sprite-template :title "2D" :uses ("lisp-graphics/render")
         :nicknames (("app" "lisp-graphics/app") ("core" "lisp-graphics/core") ("render" "lisp-graphics/render")))
        (:3d scene-template :title "3D" :uses ("lisp-graphics/scene")
         :nicknames (("app" "lisp-graphics/app") ("core" "lisp-graphics/core")
                     ("world" "lisp-graphics/world") ("render" "lisp-graphics/render")))
        (:console console-template :title "Console"))
      do (register-template name (apply #'make-instance class initargs)))
