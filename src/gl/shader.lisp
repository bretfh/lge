(defpackage #:lge2/gl/shader
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:fault #:lge2/run/fault)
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
           #:*on-change* #:watch #:unwatch #:recompute))
(in-package #:lge2/gl/shader)

(defvar *listeners* (d:table)
  "Named listeners, each called with a class name whenever its shaders are
re-derived. Where the serve layer hangs a resend, so an edit at the REPL reaches
the browser.

A table and not one function slot because there is more than one subscriber. A
game watches for the classes its own program is built from; the 3D layer watches
for its own. Under a single slot the second one to start silently replaced the
first, and what you saw was a shader edit that reached the browser until the
afternoon you added a second thing that cared.")

(defvar *on-change* nil
  "One listener, for the length of one form.

Kept alongside WATCH because they are different tools and both are worth having.
A LET around a redefinition is how a REPL or a test hears exactly the changes
that form caused and nothing else, with no name to invent and nothing to unwind.
WATCH is for anything that outlives a form: it registers under a name, next to
everyone else, and can be taken back off by that name. This one runs first, and
throwing out of it is on the caller, since the caller is the form it is bound
around.")

(defun watch (name function)
  "Call FUNCTION with a class name whenever that class's shaders are re-derived.

NAME is the listener's own, and registering twice under one name replaces rather
than doubles, so reloading the file that calls WATCH does not leave two."
  (d:keep! *listeners* name function)
  name)

(defun unwatch (name)
  (d:drop! *listeners* name)
  nil)

(defun %changed (name)
  "Tell everyone listening that class NAME was re-derived.

Every listener runs under FAULT:ATTEMPT, because a listener that throws is one
subscriber's resend failing and it must not cost the others theirs: a game whose
socket has gone away would otherwise stop the 3D layer from ever hearing about a
shader again. ATTEMPT and not IGNORE-ERRORS, so what threw is in FAULT:FAULTS
under the listener's own name instead of being a change that quietly did not
arrive."
  (when *on-change*
    (funcall *on-change* name))
  (d:do-map (who listener (d:all *listeners*))
    (fault:attempt (lambda () (funcall listener name)) who)))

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
          (%changed (class-name class)))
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
  (%changed (class-name class)))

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
