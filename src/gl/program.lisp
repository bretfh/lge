(defpackage #:lisp-graphics/gl/program
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:wire #:lisp-graphics/wire/shaders))
  (:documentation "Shader programs, declared in the image and sent as a frame.

The client compiles whatever it is handed and holds it by name; it has no shader
source of its own. Editing a shader is therefore a redefinition and a resend
rather than a cross-compile, which is the difference between trying a fog curve
in a second and trying one in ninety.

DEFPROGRAM registers, and its options are open: the macro is two lines over a
function that does the work, so a game adds a program without the engine
learning anything about it.")
  (:export #:program #:defprogram #:programs #:named #:forget
           #:name #:vertex #:fragment #:vertex-body #:fragment-body #:uniforms #:attributes
           #:source #:frame #:array-uniforms #:*version* #:*precision*))
(in-package #:lisp-graphics/gl/program)

(defvar *programs* (d:table))

(defparameter *version* "#version 300 es"
  "Must be the literal first line of a shader with nothing before it, not even a
comment, which is why SOURCE puts it there and no body below ever contains one.")

(defparameter *precision*
  "precision highp float;
precision highp int;
precision highp sampler2DArray;")

(defclass program ()
  ((name :initarg :name :reader name)
   (vertex :initarg :vertex :reader vertex-body)
   (fragment :initarg :fragment :reader fragment-body)
   (uniforms :initarg :uniforms :reader uniforms :initform '())
   (attributes :initarg :attributes :reader attributes :initform '()))
  (:documentation "One linked program, as the client will be told about it. The
uniform list is not documentation: the client caches locations by exactly these
names, so a uniform left off resolves to nothing and every write to it is
silently dropped."))

(defmethod print-object ((p program) stream)
  (print-unreadable-object (p stream :type t)
    (write-string (name p) stream)))

(defun source (body)
  (format nil "~a~%~a~%~a" *version* *precision* body))

(defun vertex (program) (source (vertex-body program)))
(defun fragment (program) (source (fragment-body program)))

(defun array-uniforms (name n)
  "The element names of a uniform array: u_thing[0] and so on."
  (loop :for i :below n :collect (format nil "~a[~d]" name i)))

(defun program (name &key vertex fragment uniforms attributes)
  "Declare NAME as a program, and say so once it is declared.

The notification goes out after the KEEP! and not before, so a listener that
resends looks NAME up and finds the source it was just given. Editing a shader
IS this call, so this is the notification that carries a live shader edit to
every browser."
  (d:keep! *programs* name
           (make-instance 'program :name name
                                   :vertex vertex
                                   :fragment fragment
                                   :uniforms uniforms
                                   :attributes attributes))
  (registry:changed :program name)
  name)

(defmacro defprogram (name &body options)
  `(program ,name ,@options))

(defun forget (name)
  "Drop the program called NAME, and say so, because a client still holding it
would go on binding a program this image no longer declares."
  (d:drop! *programs* name)
  (registry:changed :program name))

(defun named (name)
  (d:at (d:all *programs*) name))

(defun programs ()
  (sort (d:vals (d:all *programs*)) #'string< :key #'name))

(defun %table (p)
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "name" table) (name p)
          (gethash "vertex" table) (vertex p)
          (gethash "fragment" table) (fragment p)
          (gethash "uniforms" table) (coerce (uniforms p) 'vector)
          (gethash "attributes" table) (coerce (attributes p) 'vector))
    table))

(defun frame ()
  (wire:shaders :programs (coerce (mapcar #'%table (programs)) 'vector)))
