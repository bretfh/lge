(defpackage #:lisp-graphics/gl/shader
  (:use #:cl)
  (:local-nicknames (#:mop #+sbcl #:sb-mop #+miser #:miser-mop)
                    (#:d #:lisp-graphics/data)
                    (#:fault #:lisp-graphics/run/fault)
                    (#:program #:lisp-graphics/gl/program)
                    (#:uniform #:lisp-graphics/gl/uniform))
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
changed and not because anybody remembered to ask.

A SLOT MAY DECLARE A UNIFORM, AND ONE DECLARATION BUYS BOTH ENDS OF IT. The
GLSL line, the name the client caches a location under and the channel the value
travels on all come off :UNIFORM, so there is no second place holding the same
name that can drift. Trial's version of this generates the setter and not the
declaration and says so in its own manual, which is why its examples write every
uniform name twice; generating both costs nothing extra and is the reason to do
this at all.

THE UNIFORM LIST IS COMPUTED AT FINALISATION AND CACHED, exactly as
EFFECTIVE-SHADERS is. Trial's note on its own version reads \"this is slow. We
could COMPILE on finalize-inheritance, but that would be ugly\" -- it walks
CLASS-SLOTS with a TYPEP per slot per entity per frame. The hook is already here
and already fires for the right reason, so the walk happens when a class
changes and never when a frame is drawn.")
  (:export #:shader-class #:define-shader-entity #:define-class-shader
           #:class-shader #:direct-shaders #:effective-shaders #:inhibited
           #:effective-source #:shader-entities #:entity-program #:frame-for
           #:*on-change* #:watch #:unwatch #:recompute
           #:uniform-slot #:effective-uniforms #:compute-effective-uniforms
           #:uniform-names #:uniforms-frame #:uniform-rows-frame))
(in-package #:lisp-graphics/gl/shader)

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
  (fault:attempt (lambda () (%remake name)) "re-declaring a program")
  (d:do-map (who listener (d:all *listeners*))
    (fault:attempt (lambda () (funcall listener name)) who)))

(defvar *entities* (d:table))

(defclass shader-class (standard-class)
  ((direct :initform '() :accessor direct-shaders)
   (effective :initform '() :accessor effective-shaders)
   (uniforms :initform '() :accessor effective-uniforms)
   (inhibited :initform '() :accessor inhibited))
  (:documentation "The metaclass of anything carrying GLSL.

DIRECT is what this class says itself, as a plist of shader type to a list of
(priority text). EFFECTIVE is what it comes to once the precedence list has been
walked, as a plist of type to an ordered list of text. UNIFORMS is every uniform
its slots declare, its own and its mixins', worked out at the same moment and
held for the same reason."))

(defmethod mop:validate-superclass ((class shader-class) (super standard-class))
  t)

(defclass uniform-slot (mop:standard-direct-slot-definition)
  ((uniform :initarg :uniform :initform nil :reader slot-uniform-type)
   (uniform-name :initarg :uniform-name :initform nil
                 :reader slot-uniform-name)
   (uniform-count :initarg :uniform-count :initform 1
                  :reader slot-uniform-count)
   (uniform-rate :initarg :uniform-rate :initform nil
                 :reader slot-uniform-rate))
  (:documentation "A slot that also names a uniform.

:UNIFORM carries the TYPE and not a T, which is the whole difference from
Trial's: knowing the type is what lets the declaration be generated rather than
typed out again in the GLSL. :UNIFORM-NAME overrides the derived name and
:UNIFORM-COUNT makes it an array. :UNIFORM-RATE names another slot, of the same
shape, holding how far the value moves per second: the page integrates it on
its own clock between frames -- see UNIFORM:VALUES-FRAME."))

(defmethod mop:direct-slot-definition-class ((class shader-class)
                                                &rest initargs)
  "Give a slot that declares a uniform a slot definition that can hold one, and
refuse a type outside the table here, where the DEFCLASS form is.

The check is a call to UNIFORM:VALIDATE and not a look at a list, so the table
lives in one file and a type nobody listed stops the class being defined instead
of reaching a shader as the word NIL."
  (let ((type (getf initargs :uniform)))
    (cond ((null type) (call-next-method))
          (t (uniform:validate type (getf initargs :uniform-count 1)
                               (getf initargs :uniform-rate))
             (find-class 'uniform-slot)))))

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
                          (mop:compute-class-precedence-list class))))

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

(defun %direct-uniforms (class)
  (loop :for slot :in (mop:class-direct-slots class)
        :when (typep slot 'uniform-slot)
          :collect (uniform:uniform (mop:slot-definition-name slot)
                                    (slot-uniform-type slot)
                                    :name (slot-uniform-name slot)
                                    :count (slot-uniform-count slot)
                                    :rate (slot-uniform-rate slot))))

(defun compute-effective-uniforms (class)
  "Every uniform CLASS's slots declare, its mixins' included, once each.

Walked least specific first, so a mixin's uniforms are declared before the class
that uses them, which is the order GLSL wants for the same reason the fragments
are in that order.

DUPLICATES ARE DROPPED KEEPING THE MOST SPECIFIC, by slot and then by uniform
name. A subclass that restates an inherited slot means to replace it, and two
declarations of one name in one shader is a compile error out of the driver
naming a line the author never wrote."
  (let ((out '()))
    (dolist (super (%supers class))
      (setf out (append out (%direct-uniforms super))))
    (remove-duplicates
     (remove-duplicates out :key #'uniform:uniform-slot :test #'eq)
     :key #'uniform:uniform-name :test #'string=)))

(defun %derive (class)
  (setf (effective-shaders class) (compute-effective-shaders class)
        (effective-uniforms class) (compute-effective-uniforms class)))

(defun recompute (class)
  "Work out what CLASS compiles to, and say so.

Finalising if it has not been: a class nobody has instantiated is not finalised,
and the whole point of declaring one is that it is real from the moment it is
declared rather than from the first time something asks."
  (let ((class (if (symbolp class) (find-class class) class)))
    (if (mop:class-finalized-p class)
        (progn (%derive class)
               (%changed (class-name class)))
        (mop:finalize-inheritance class))
    (effective-shaders class)))

(defun recompute-users (changed)
  "CHANGED and everything under it. A mixin edited at the REPL has to move every
class that inherits from it, not only itself."
  (recompute changed)
  (d:do-map (name class (d:all *entities*))
    (declare (ignore name))
    (when (and (not (eq class changed))
               (member changed (mop:compute-class-precedence-list class)))
      (recompute class))))

(defmethod mop:finalize-inheritance :after ((class shader-class))
  (%derive class)
  (%changed (class-name class)))

(defun shader-entities ()
  (sort (d:keys (d:all *entities*)) #'string< :key #'symbol-name))

(defun %finalised (name)
  (let ((class (if (symbolp name) (find-class name) name)))
    (unless (mop:class-finalized-p class)
      (mop:finalize-inheritance class))
    class))

(defun effective-source (name type)
  "What class NAME compiles to for TYPE, as one piece of GLSL.

The BODY, with no version line: PROGRAM:SOURCE puts that on, and it has to go on
exactly once. Adding it here as well is how a shader ends up declaring its
version on line five, which the driver reports and nothing else does.

THE DECLARED UNIFORMS GO ON TOP, and on top of every stage the class has
fragments for. Declaring one name in two stages is legal GLSL sharing one
location, and it is what makes a bone matrix array reachable from a vertex
shader and a fog colour from a fragment one without the author saying which
stage a slot belongs to. A stage the class says nothing about still answers
nothing at all: a class carrying uniforms and no vertex source has no vertex
source, and a file that was only ever declarations would link to nothing."
  (let* ((class (%finalised name))
         (chunks (getf (effective-shaders class) type))
         (declared (uniform:block-of (effective-uniforms class))))
    (when chunks
      (format nil "~{~a~^~%~}" (if declared (cons declared chunks) chunks)))))

(defun uniform-names (name)
  "Every uniform name class NAME's slots declare, arrays already spread into
their elements, in the shape PROGRAM's uniform list wants."
  (uniform:names (effective-uniforms (%finalised name))))

(defun uniforms-frame (passes object)
  "What OBJECT currently holds for every uniform its class declares, as the
frame for PASSES: a list of pass names, or one name.

The uniform list is read off the class and never recomputed here. That is the
whole point of caching it at finalisation: this runs once per pass per tick and
the walk it would otherwise do runs with it."
  (uniform:values-frame (if (listp passes) passes (list passes))
                        (effective-uniforms (%finalised (class-of object)))
                        object))

(defun uniform-rows-frame (passes object)
  "The row table alone for the same block; see LISP-GRAPHICS/WIRE/UNIFORMS:ROWS-KEY."
  (nth-value 1 (uniforms-frame passes object)))

(defmacro define-shader-entity (name supers slots &rest options)
  "A class that carries GLSL. Otherwise an ordinary DEFCLASS.

RECOMPUTE-USERS AND NOT RECOMPUTE, because redefining a class is a live edit
like any other and a mixin that gained a uniform has to move every class under
it. Redefining one at the REPL leaves its subclasses finalised against the old
slots otherwise, and what you see is a declaration that reached the mixin's own
shader and none of the shaders that inherit it."
  `(progn
     (defclass ,name ,supers ,slots
       ,@(unless (find :metaclass options :key #'car)
           '((:metaclass shader-class)))
       ,@options)
     (d:keep! *entities* ',name (find-class ',name))
     (mop:finalize-inheritance (find-class ',name))
     (recompute-users (find-class ',name))
     ',name))

(defmacro define-class-shader ((name type &optional (priority 0)) &body chunks)
  "Give class NAME a fragment of TYPE, at PRIORITY.

Lower priority comes first, which is to say nearer the top of the file the
compiler sees. Redefining this is what a live shader edit IS: it re-derives
every class that inherits from NAME and tells whoever is listening."
  `(setf (class-shader ,type (find-class ',name))
         (list (list ,priority (format nil "~{~a~^~%~}" (list ,@chunks))))))

(defvar *made* (d:table)
  "Which classes have been turned into a program, and with what.

Kept so a class can be turned into one again by itself. A REPL edit to a mixin
re-derives every class under it, but nothing was re-declaring the PROGRAM: a
shader class change and a program change are different registries, and only
ENTITY-PROGRAM joins them. Remembering the options here is what lets that join
happen without a game being the one to remember.")

(defun %remake (name)
  "Re-declare the program for class NAME, if it was ever made into one.

THIS IS THE JOIN THAT WAS MISSING. Redefining a shader mixin fired this file's
listeners and nothing under src/ subscribed to them, so the only thing that ever
turned a re-derived class back into a program was a game calling ENTITY-PROGRAM
by hand out of its own watcher. Two of the three examples did not, and a shader
edit in either of them silently did nothing in the browser. Re-declaring here
calls PROGRAM:PROGRAM, which announces to the registry, which the engine is
already listening to -- so one edit reaches the page through machinery that
already existed and was not connected at one end."
  (let ((how (d:at (d:all *made*) name)))
    (when how
      (apply #'entity-program name how))))

(defun entity-program (name &key (uniforms '()) (attributes '()) &allow-other-keys)
  "Declare a program from what class NAME compiles to, under its own name.

WHAT THE SLOTS DECLARED JOINS THE UNIFORM LIST HERE. The client caches locations
by exactly the names on that list, so a generated declaration whose name never
reached it is a uniform the shader has and nothing can write. UNIFORMS is what
the caller adds on top -- the engine's own five and anything a game writes by
hand -- and a name given twice is kept once, the caller's first."
  (program:program (string-downcase (symbol-name name))
                   :vertex (or (effective-source name :vertex) "")
                   :fragment (or (effective-source name :fragment) "")
                   :uniforms (remove-duplicates
                              (append uniforms (uniform-names name))
                              :test #'string= :from-end t)
                   :attributes attributes)
  (d:keep! *made* name (list :uniforms uniforms :attributes attributes))
  name)

(defun frame-for (name &key (uniforms '()) (attributes '()))
  (entity-program name :uniforms uniforms :attributes attributes)
  (program:frame))
