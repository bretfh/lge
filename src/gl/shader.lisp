(defpackage #:lge2/gl/shader
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:program #:lge2/gl/program))
  (:documentation "A shader written down as a class hierarchy.

The idea is Trial's, and its shape is worth naming: a class carries GLSL of its
own, and what a class actually compiles to is every fragment along its class
precedence list, in priority order. Composition is inheritance, so a lighting
model or a fog curve is a mixin and a thing that is lit and fogged is a class
with two superclasses.

What is different here is where it ends up. Trial recompiles a program inside
its own image; this derives the SOURCE and puts it on the wire, so redefining a
mixin changes the shader in every connected browser without anything being
rebuilt. That is the whole engine's argument applied to the one part of a game
that is most painful to iterate on.

Recomputation hangs off FINALIZE-INHERITANCE, so it happens because a class
changed and not because anybody remembered to ask.")
  (:export #:shader-class #:define-shader-entity #:define-class-shader
           #:class-shader #:direct-shaders #:effective-shaders #:inhibited
           #:effective-source #:shader-entities #:entity-program #:frame-for
           #:*on-change* #:recompute))
(in-package #:lge2/gl/shader)

(defvar *on-change* nil
  "Called with a class name whenever its shaders are re-derived. Where the
serve layer hangs a resend, so an edit at the REPL reaches the browser.")

(defvar *entities* (d:table))

(defclass shader-class (standard-class)
  ((direct :initform '() :accessor direct-shaders)
   (effective :initform '() :accessor effective-shaders)
   (inhibited :initform '() :accessor inhibited))
  (:documentation "The metaclass of anything carrying GLSL.

DIRECT is what this class says itself, as a plist of shader type to a list of
(priority text). EFFECTIVE is what it comes to once the precedence list has been
walked, as a plist of type to an ordered list of text."))

(defmethod sb-mop:validate-superclass ((class shader-class) (super standard-class))
  t)

(defun class-shader (type class)
  (getf (direct-shaders class) type))

(defun (setf class-shader) (value type class)
  (setf (getf (direct-shaders class) type) value)
  (recompute-users class)
  value)

(defun %supers (class)
  "The precedence list, least specific first, and only the ones carrying GLSL.

Least specific first because a fragment declares things a more specific one
uses. Reversing that would put a function after its caller, which GLSL will not
have."
  (reverse (remove-if-not (lambda (c) (typep c 'shader-class))
                          (sb-mop:compute-class-precedence-list class))))

(defun compute-effective-shaders (class)
  "Every fragment along CLASS's precedence list, by shader type, in order.

Sorted by priority and STABLY, so fragments that said nothing about priority
keep the order inheritance gave them. An inhibit names a (class . type) pair and
drops exactly that one, which is how a derived class refuses something a mixin
insists on."
  (let ((supers (%supers class))
        (stop (inhibited class))
        (out '()))
    (dolist (super supers)
      (dolist (extra (inhibited super))
        (pushnew extra stop :test #'equal)))
    (dolist (super supers)
      (loop :for (type chunks) :on (direct-shaders super) :by #'cddr
            :unless (member (cons (class-name super) type) stop :test #'equal)
              :do (setf (getf out type)
                        (append (getf out type) chunks))))
    (loop :for (type chunks) :on out :by #'cddr
          :do (setf (getf out type)
                    (mapcar #'second (stable-sort (copy-list chunks) #'<
                                                  :key #'first))))
    out))

(defun recompute (class)
  "Work out what CLASS compiles to, and say so.

Finalising if it has not been: a class nobody has instantiated is not finalised,
and the whole point of declaring one is that it is real from the moment it is
declared rather than from the first time something asks."
  (let ((class (if (symbolp class) (find-class class) class)))
    (if (sb-mop:class-finalized-p class)
        (progn
          (setf (effective-shaders class) (compute-effective-shaders class))
          (when *on-change*
            (funcall *on-change* (class-name class))))
        (sb-mop:finalize-inheritance class))
    (effective-shaders class)))

(defun recompute-users (changed)
  "CHANGED and everything under it. A mixin edited at the REPL has to move every
class that inherits from it, not only itself."
  (recompute changed)
  (d:do-map (name class (d:all *entities*))
    (declare (ignore name))
    (when (and (not (eq class changed))
               (member changed (sb-mop:compute-class-precedence-list class)))
      (recompute class))))

(defmethod sb-mop:finalize-inheritance :after ((class shader-class))
  (setf (effective-shaders class) (compute-effective-shaders class))
  (when *on-change*
    (funcall *on-change* (class-name class))))

(defun shader-entities ()
  (sort (d:keys (d:all *entities*)) #'string< :key #'symbol-name))

(defun effective-source (name type)
  "What class NAME compiles to for TYPE, as one piece of GLSL.

The BODY, with no version line: PROGRAM:SOURCE puts that on, and it has to go on
exactly once. Adding it here as well is how a shader ends up declaring its
version on line five, which the driver reports and nothing else does."
  (let ((class (find-class name)))
    (unless (sb-mop:class-finalized-p class)
      (sb-mop:finalize-inheritance class))
    (let ((chunks (getf (effective-shaders class) type)))
      (when chunks
        (format nil "~{~a~^~%~}" chunks)))))

(defmacro define-shader-entity (name supers slots &rest options)
  "A class that carries GLSL. Otherwise an ordinary DEFCLASS."
  `(progn
     (defclass ,name ,supers ,slots
       ,@(unless (find :metaclass options :key #'car)
           '((:metaclass shader-class)))
       ,@options)
     (d:keep! *entities* ',name (find-class ',name))
     (sb-mop:finalize-inheritance (find-class ',name))
     (recompute ',name)
     ',name))

(defmacro define-class-shader ((name type &optional (priority 0)) &body chunks)
  "Give class NAME a fragment of TYPE, at PRIORITY.

Lower priority comes first, which is to say nearer the top of the file the
compiler sees. Redefining this is what a live shader edit IS: it re-derives
every class that inherits from NAME and tells whoever is listening."
  `(setf (class-shader ,type (find-class ',name))
         (list (list ,priority (format nil "~{~a~^~%~}" (list ,@chunks))))))

(defun entity-program (name &key (uniforms '()) (attributes '()))
  "Declare a program from what class NAME compiles to, under its own name."
  (program:program (string-downcase (symbol-name name))
                   :vertex (or (effective-source name :vertex) "")
                   :fragment (or (effective-source name :fragment) "")
                   :uniforms uniforms
                   :attributes attributes))

(defun frame-for (name &key (uniforms '()) (attributes '()))
  (entity-program name :uniforms uniforms :attributes attributes)
  (program:frame))
