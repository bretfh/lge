(require :asdf)
(asdf:load-system :lisp-graphics/app-sdl)
(defpackage #:lisp-graphics/native
  (:use #:cl)
  (:local-nicknames (#:app #:lisp-graphics/app) (#:scene #:lisp-graphics/scene)))
(in-package #:lisp-graphics/native)

(defun option (key)
  (let ((s (uiop:getenv key))) (and s (plusp (length s)) s)))

(defun exported-symbol (name package)
  (multiple-value-bind (symbol status) (find-symbol (string-upcase name) package)
    (when (eq status :external) symbol)))

(defun application-factory (name)
  "Resolve a public factory or root class, or snapshot an explicitly selected project."
  (let ((project (option "PROJECT")) (rig (option "LGE_RIG")))
    (when project
      (when rig (scene:load-rig rig))
      (return-from application-factory (scene:project-factory (scene:load-project project))))
    (asdf:load-system (or (option "SYSTEM") (format nil "~A/application" name)))
    (let* ((package (string-upcase (or (option "PACKAGE") name)))
           (factory (option "FACTORY"))
           (symbol (exported-symbol (or factory (format nil "make-~A" name)) package))
           (root (exported-symbol name package)))
      (cond ((and symbol (fboundp symbol)) (symbol-function symbol))
            (factory (error "No exported function ~A:~A" package factory))
            ((and root (find-class root nil)) (lambda () (make-instance root)))
            (t (error "Expected a public root class or factory in ~A" package))))))

(defvar *name* (or (option "GAME") (if (option "PROJECT") "scene" (error "Supply GAME or PROJECT"))))
(defvar *factory* (application-factory *name*))

(defvar *revision* (if (option "REVISION") (option "REVISION") ""))
(defun reporting (function)
  (lisp-graphics/run/report:call-with-reports function :application *name* :revision *revision*))

(defun start ()
  "Run the chosen application on the SDL main thread, including in a saved image."
  (let ((check (member "--self-test" #+miser (miser-sys:program-arguments)
                                     #-miser (uiop:command-line-arguments) :test #'equal))
        (frames 0))
    (reporting (lambda () (app:run *factory* :backend :sdl :title *name* :seed (when check 42)
      :frames (when check 2)
      :capture (when check
                 (lambda (host)
                   (multiple-value-bind (pixels width height) (lisp-graphics/app-sdl:read-pixels host)
                     (assert (= (length pixels) (* width height 4)))
                     (assert (loop for i below (length pixels) by 4
                                   thereis (/= (aref pixels i) (aref pixels 0))))
                     (incf frames)))))))
    (when check
      (assert (= frames 2))
      (format t "~&PASS ~A SDL application on ~A~%" *name* (lisp-implementation-type)))))

(case (intern (string-upcase (or (option "LGE_ACTION") "play")) :keyword)
  (:save
   #+miser (miser-exe:save-the-world (or (option "LGE_EXECUTABLE") (error "Missing LGE_EXECUTABLE"))
                                       :toplevel 'start :exit t)
   #-miser (error "Run the Miser build with LGE_LISP=miser"))
  (:load)
  (:play (start))
  (t (error "Unknown LGE_ACTION")))
