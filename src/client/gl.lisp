(defpackage #:lisp-graphics/client/gl
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:complain #:say #:+true+ #:+false+ #:aget
                #:alen)
  (:export #:init #:watch-context #:context #:add-program #:use #:program-named #:location
           #:viewport #:clear #:bits #:constant #:constant-named
           #:set-1f #:set-2f #:set-3f #:set-4f #:set-1i #:set-mat4
           #:set-2i #:set-3i #:set-4i #:set-mat3 #:set-many #:set-matrices))
(in-package #:lisp-graphics/client/gl)

(defvar *gl* nil)
(defvar *constants* '())
(defvar *by-name* (new #j:Object))
(defvar *programs* '())
(defvar *program-at* (new #j:Object)
  "A PROPERTY LOOKUP AND NOT A LIST WALK, like *LOCATIONS* below and for the same
measurement: read once per pass per frame, and ASSOC with STRING= walks the
alist and then the name a character at a time.")
(defvar *in-use* nil)

(defvar *locations* (new #j:Object)
  "Program name to a JS object of uniform name to location.

TWO PROPERTY LOOKUPS AND NOT A LIST WALK. This was one flat alist holding every
(program . uniform) pair for every program the client had compiled, with a test
that ran STRING= twice per entry -- and LOCATION is reached from %WRITE, which
is every uniform setter, which runs for every uniform of every pass of every
frame. Measured on the compound: about 118 entries against roughly 110 writes a
frame, and Chrome's sampling profiler over eight seconds on the card put
LOCATION, its test lambda, ASSOC, STRING= and CHAR= together at about two thirds
of a 36 millisecond frame. A JSCL string is an array of characters, so STRING=
walks them one JSCL call at a time; there is nothing cheap about a hundred of
those per uniform.

THE KEYS ARE THE WIRE'S OWN JS STRINGS AND ARE NEVER CONVERTED. JSCL:OGET on a
Lisp string calls INTERNALS.XSTRING, which JOINS the character array into a JS
string on every single lookup -- so keying this with converted names would have
replaced one per-call cost with another. The shaders frame's uniform list and
the uniforms frame's row names are both JSON strings, they compare by value in a
property lookup, and LISP-GRAPHICS/CLIENT/UNIFORMS:WRITE-VALUES now carries the row's
name through as it arrived rather than calling CLSTRING on it.")

(defparameter +constant-names+
  '((:array-buffer . "ARRAY_BUFFER")
    (:dynamic-draw . "DYNAMIC_DRAW")
    (:triangles . "TRIANGLES")
    (:float . "FLOAT")
    (:blend . "BLEND")
    (:src-alpha . "SRC_ALPHA")
    (:one-minus-src-alpha . "ONE_MINUS_SRC_ALPHA")
    (:color-buffer-bit . "COLOR_BUFFER_BIT")
    (:vertex-shader . "VERTEX_SHADER")
    (:fragment-shader . "FRAGMENT_SHADER")
    (:compile-status . "COMPILE_STATUS")
    (:link-status . "LINK_STATUS")
    (:element-array-buffer . "ELEMENT_ARRAY_BUFFER")
    (:static-draw . "STATIC_DRAW")
    (:depth-test . "DEPTH_TEST")
    (:depth-buffer-bit . "DEPTH_BUFFER_BIT")
    (:less . "LESS")
    (:lequal . "LEQUAL")
    (:cull-face . "CULL_FACE")
    (:back . "BACK")
    (:front . "FRONT")
    (:ccw . "CCW")
    (:cw . "CW")
    (:byte . "BYTE")
    (:unsigned-byte . "UNSIGNED_BYTE")
    (:short . "SHORT")
    (:unsigned-short . "UNSIGNED_SHORT")
    (:int . "INT")
    (:unsigned-int . "UNSIGNED_INT")
    (:never . "NEVER") (:equal . "EQUAL") (:greater . "GREATER")
    (:notequal . "NOTEQUAL") (:gequal . "GEQUAL") (:always . "ALWAYS")
    (:front-and-back . "FRONT_AND_BACK") (:one . "ONE")
    (:stencil-buffer-bit . "STENCIL_BUFFER_BIT")
    (:framebuffer . "FRAMEBUFFER") (:renderbuffer . "RENDERBUFFER")
    (:texture-2d . "TEXTURE_2D") (:texture0 . "TEXTURE0")
    (:color-attachment0 . "COLOR_ATTACHMENT0")
    (:depth-attachment . "DEPTH_ATTACHMENT")
    (:framebuffer-complete . "FRAMEBUFFER_COMPLETE")
    (:depth-component24 . "DEPTH_COMPONENT24")
    (:texture-min-filter . "TEXTURE_MIN_FILTER")
    (:texture-mag-filter . "TEXTURE_MAG_FILTER")
    (:texture-wrap-s . "TEXTURE_WRAP_S") (:texture-wrap-t . "TEXTURE_WRAP_T")
    (:nearest . "NEAREST") (:clamp-to-edge . "CLAMP_TO_EDGE")
    (:rgba . "RGBA") (:rgba8 . "RGBA8") (:rgb8 . "RGB8") (:r8 . "R8")
    (:rgba16f . "RGBA16F") (:rgba32f . "RGBA32F")
    (:r11f-g11f-b10f . "R11F_G11F_B10F")
    (:texture-2d-array . "TEXTURE_2D_ARRAY") (:linear . "LINEAR")
    (:nearest-mipmap-nearest . "NEAREST_MIPMAP_NEAREST")
    (:nearest-mipmap-linear . "NEAREST_MIPMAP_LINEAR")
    (:linear-mipmap-nearest . "LINEAR_MIPMAP_NEAREST")
    (:linear-mipmap-linear . "LINEAR_MIPMAP_LINEAR")
    (:repeat . "REPEAT") (:mirrored-repeat . "MIRRORED_REPEAT")
    (:rgb . "RGB") (:red . "RED"))
  "Every enum this client names, keyword to the name GL spells it under.

THE PASS AND TARGET ENUMS ARE HERE BECAUSE THE DECLARATIONS THAT NAME THEM ARE
CHECKED AGAINST THIS TABLE AND NOTHING ELSE. lisp-graphics/gl/pass offers eight depth
functions, three faces and three blend modes, and lisp-graphics/gl/target six colour
formats. Until this list grew, six of those depth functions, FRONT_AND_BACK, the
ONE factor that both non-alpha blend modes need, and every colour format were
absent from it, so a pass or a target declaring one of them raised inside a
state call instead of setting the state it named.")

(defun constant (key)
  "A GL enum, read once at init.

On a WebGL2RenderingContext these are prototype getters, so reading one per draw
call is a property lookup through the prototype chain several times a frame for
a number that never changes."
  (let ((found (oget key "$gl")))
    (if (numberp found) found (error "no gl constant named ~a" key))))

(defun constant-named (text)
  "The GL enum whose name is TEXT, the way a layout's field spells its kind.

A layout arrives naming its types as strings -- FLOAT, UNSIGNED_SHORT -- because
a name is something both sides can check and a number is not. Resolving it
through CONSTANT rather than reading it straight off the context keeps
+CONSTANT-NAMES+ the one place an enum is declared: a name nobody listed is an
error here, where it says so, instead of an undefined read that reaches
vertexAttribPointer and configures an attribute out of NaN."
  (let ((found (oget *by-name* (jsstring text))))
    (if (numberp found) found (error "no gl constant is named ~a" text))))

(defun context () *gl*)

(defun bits (&rest names)
  "The union of the named buffer bits, for CLEAR."
  (let ((mask 0))
    (dolist (name names mask)
      (setf mask (logior mask (constant name))))))

(defun watch-context (canvas lost restored)
  "Allow WebGL to restore the context and tell the host when to rebuild its resources."
  ((oget canvas "addEventListener") "webglcontextlost"
   (lambda (event)
     ((oget event "preventDefault"))
     (funcall lost)))
  ((oget canvas "addEventListener") "webglcontextrestored"
   (lambda (event) (declare (ignore event)) (funcall restored))))

(defun init (canvas &optional preserve depth)
  "A WebGL2 context.

PRESERVE keeps the drawing buffer after a frame, which costs a copy and is off
unless something means to read the canvas back. A harness reading it without
this gets a blank image and no error, because the buffer it is asking about was
handed to the compositor and cleared.

DEPTH IS OFF BY DEFAULT AND THAT IS THE RIGHT DEFAULT, NOT AN OVERSIGHT. The
sprite path draws in one plane in the order it was given and has no use for a
depth buffer; a 3D pass asks for one by passing DEPTH. Nobody should later tidy
this to T. A context is created once per page and its attributes cannot be
changed afterwards, so a depth buffer nobody reads is memory held and a cost paid
on every clear for as long as the page is open -- and the two argument call the
sprite client already makes would start paying it without saying so.

Blend is left enabled, which is where the sprite path needs it, and that is the
last this file has to say about it: turning it off and back is a pass's business
and lives in state.lisp, whose cache is empty until something asks, so the first
BLEND call after this issues a real GL call whatever it asks for."
  (let* ((attrs (new #j:Object))
         (gl (progn (setf (oget attrs "antialias") +false+
                          (oget attrs "alpha") +false+
                          (oget attrs "depth") (if depth +true+ +false+)
                          (oget attrs "preserveDrawingBuffer")
                          (if preserve +true+ +false+))
                    ((oget canvas "getContext") "webgl2" attrs))))
    (when (or (eq gl nil) (eq gl #j:null))
      (error "this browser would not give a webgl2 context"))
    (setf *gl* gl
          *constants* (mapcar (lambda (pair)
                                (let ((value (oget gl (cdr pair))))
                                  (setf (oget (car pair) "$gl") value
                                        (oget *by-name* (jsstring (cdr pair))) value)
                                  (cons (car pair) value)))
                              +constant-names+)
          *programs* '()
          *locations* '()
          *in-use* nil)
    ((oget gl "enable") (constant :blend))
    ((oget gl "blendFunc") (constant :src-alpha) (constant :one-minus-src-alpha))
    gl))

(defun %shader (kind source &optional sibling)
  (let ((gl *gl*)
        (shader nil))
    (setf shader ((oget gl "createShader") (constant kind)))
    ((oget gl "shaderSource") shader source)
    ((oget gl "compileShader") shader)
    (unless (clbool ((oget gl "getShaderParameter") shader (constant :compile-status)))
      (let ((log ((oget gl "getShaderInfoLog") shader)))
        ((oget gl "deleteShader") shader)
        (when sibling ((oget gl "deleteShader") sibling))
        (error "~a" log)))
    shader))

(defun %missing (name uniforms)
  "Say which declared uniforms the card resolved to nothing.

SAID AND NOT COMPLAINED, because this cannot tell the two cases apart. A uniform
the shader never reads is optimised out and its location is null, which is
correct and harmless; a uniform whose name was mistyped is null for a completely
different reason and every write to it is dropped in silence. Both look like
this. A banner over the game for the harmless case is a banner that gets ignored
by the time the other one appears, so this goes to the console, where somebody
looking for a uniform that will not take a value will find it."
  (let ((text (concatenate 'string "program " name
                           " declares uniforms gl resolved to nothing, either"
                           " unused in the shader or misspelled here:")))
    (dolist (uniform uniforms)
      (setf text (concatenate 'string text " " uniform)))
    (say text)))

(defun add-program (name vertex fragment uniforms)
  "Compile and link a program the server described, and cache the location of
every uniform it declared.

The uniform list is the authority. getUniformLocation takes an array's element
and never the array, so a name left off resolves to nothing here and every write
to it later is dropped without a word.

A FRESH TABLE PER LINK, which is what dropping the old locations was: a resent
shader relinks under the same name and every location it held is stale. Its keys
are the wire's own JS strings and are never converted -- see *LOCATIONS*.

A NULL LOCATION IS REPORTED AND NOT RAISED. GL is entitled to optimise out a
uniform no code path reads, so a null is sometimes exactly right and sometimes a
misspelling, and only a person can tell which. Both this client and horror-lge
carried that fact as a comment and neither of them said anything at runtime;
horror's note on it reads: a black world and nothing anywhere saying why. So it
is said once, here, naming the program and every uniform that came back empty.

Registering also clears *IN-USE*. USE caches the name of the bound program, and a
resent shader replaces the handle under that same name, so without this a live
shader edit leaves the previous program bound and the edit looks like it did
nothing. It is masked today only because there is ever one program.

The program this replaces is deleted, its stale locations dropped, and both
shaders deleted once the link has taken its copy of them. Redefining a shader
and resending is the normal way to work here, so a program leaked per resend is
a leak per keystroke."
  (let* ((gl *gl*)
         (vs (%shader :vertex-shader vertex))
         (fs (%shader :fragment-shader fragment vs))
         (handle ((oget gl "createProgram")))
         (older (program-named name))
         (missing '()))
    ((oget gl "attachShader") handle vs)
    ((oget gl "attachShader") handle fs)
    ((oget gl "linkProgram") handle)
    ((oget gl "deleteShader") vs)
    ((oget gl "deleteShader") fs)
    (unless (clbool ((oget gl "getProgramParameter") handle (constant :link-status)))
      (let ((log ((oget gl "getProgramInfoLog") handle)))
        ((oget gl "deleteProgram") handle)
        (error "~a" log)))
    (when older ((oget gl "deleteProgram") older))
    (setf (oget *program-at* name) handle)
    (setf *programs* (cons (cons name handle)
                           (remove name *programs* :key #'car :test #'string=))
          *in-use* nil)
    (let ((table (new #j:Object)))
      (setf (oget *locations* name) table)
      (dotimes (i (alen uniforms))
        (let* ((uniform (aget uniforms i))
               (where ((oget gl "getUniformLocation") handle uniform)))
          (when (eq where #j:null)
            (setf missing (cons (clstring uniform) missing)))
          (setf (oget table uniform) where))))
    (when missing (%missing name (reverse missing)))
    handle))

(defun program-named (name)
  "A PROPERTY LOOKUP AND NOT A LIST WALK, like GL.LISP's *LOCATIONS* and for the
same measurement: this is read once per pass per frame, and ASSOC with
STRING= walks the alist and then the name a character at a time."
  (let ((found (oget *program-at* name)))
    (if (eq found #j:undefined) nil found)))

(defun location (name uniform)
  "Where UNIFORM lives in program NAME, or NIL if neither is held.

UNIFORM may be a JS string or a Lisp one. A Lisp one costs an XSTRING on the way
in, which is what the engine's own literal names -- u_time, u_camera -- pay and
what a game's per-frame rows deliberately do not: see *LOCATIONS*."
  (let ((table (oget *locations* name)))
    (if (or (null table) (eq table #j:undefined))
        nil
        (let ((where (oget table uniform)))
          (if (eq where #j:undefined) nil where)))))

(defun use (name)
  (let ((program (program-named name)))
    (unless (eq program *in-use*)
      (setf *in-use* program)
      ((oget *gl* "useProgram") program))))

(defun viewport (width height)
  ((oget *gl* "viewport") 0 0 width height))

(defun clear (r g b &optional (alpha 1.0) mask)
  "Clear the buffers MASK names to R G B ALPHA.

MASK defaults to the colour buffer alone, which is what the sprite path wants and
what this did before it took a mask at all. A 3D pass passes
(bits :color-buffer-bit :depth-buffer-bit): clearing colour and leaving depth
draws the new frame against last frame's depths, and most of it fails the test
and never appears."
  ((oget *gl* "clearColor") r g b alpha)
  ((oget *gl* "clear") (or mask (constant :color-buffer-bit))))

(defun %where (name uniform)
  "The location of UNIFORM in NAME, or NIL.

A program that never declared it answers NIL, and a uniform GL resolved to
nothing answers JS null -- which is an OBJECT here and therefore true to WHEN.
Both have to come back as NIL or a write lands at a location that is not one."
  (let ((found (location name uniform)))
    (if (or (null found) (eq found #j:null)) nil found)))

(defmacro %write (name uniform call &rest args)
  "Call the setter for an active location. Page overrides, builtins and
samplers invalidate only the server row they touch."
  `(let ((where (%where ,name ,uniform)))
     (when where
       (let ((owner (oget where "$serverOwner")) (entry (oget where "$serverEntry")))
         (unless (or (eq owner #j:undefined) (eq entry #j:undefined))
           (let ((cached (oget owner "$serverValues")))
             (when (and cached (not (eq cached #j:undefined))
                        (eq (oget entry "plan") (oget cached "plan"))
                        (not (eq t (oget entry "dirty"))))
               (setf (oget entry "dirty") t)
               ((oget (oget owner "$serverDirty") "push") entry)))))
       ((oget *gl* ,call) where ,@args))))

(defun set-1f (name uniform x) (%write name uniform "uniform1f" x))
(defun set-2f (name uniform x y) (%write name uniform "uniform2f" x y))
(defun set-3f (name uniform x y z) (%write name uniform "uniform3f" x y z))
(defun set-4f (name uniform x y z w) (%write name uniform "uniform4f" x y z w))
(defun set-2i (name uniform x y) (%write name uniform "uniform2i" x y))
(defun set-3i (name uniform x y z) (%write name uniform "uniform3i" x y z))
(defun set-4i (name uniform x y z w) (%write name uniform "uniform4i" x y z w))

(defun set-1i (name uniform x)
  "The integer X. A sampler's unit is an int, and uniform1f against a sampler
sets nothing and reads black."
  (%write name uniform "uniform1i" x))

(defun set-mat4 (name uniform m)
  "Write M, sixteen floats column-major, into UNIFORM.

+FALSE+ AND NOT NIL FOR THE TRANSPOSE FLAG. CL NIL reaches JS as the JSCL NIL
object, which is an object, which is truthy, so NIL there transposes every matrix
this client ever writes -- and nothing fails: the world draws inside out, or does
not draw, with no message anywhere. lisp-graphics/client/js's +FALSE+ has the rest of it.

M is passed straight through and must already be a Float32Array in column-major
order, which is what GL means by a matrix and what a shader's mat4 reads."
  (%write name uniform "uniformMatrix4fv" +false+ m))

(defun set-mat3 (name uniform m)
  "M, nine floats column-major. +FALSE+ AND NOT NIL, for SET-MAT4's reason."
  (%write name uniform "uniformMatrix3fv" +false+ m))

(defun set-many (name uniform call values)
  "VALUES, a typed array, through CALL: uniform1fv, uniform3iv and the rest.
CALL is named and not chosen here; lisp-graphics/wire/uniforms pairs a type with it."
  (%write name uniform call values))

(defun set-matrices (name uniform call values)
  "VALUES, several matrices' worth of floats, through CALL, +FALSE+ transpose."
  (%write name uniform call +false+ values))
