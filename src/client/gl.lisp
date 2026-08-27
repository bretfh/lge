(defpackage #:lge2/client/gl
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:complain #:+true+ #:+false+ #:aget #:alen)
  (:import-from #:lge2/shared/scalar #:sin* #:cos*)
  (:export #:init #:context #:add-program #:use #:program-named #:location
           #:viewport #:clear #:bits #:draw-quads #:constant #:constant-named
           #:set-1f #:set-2f #:set-3f #:set-4f #:set-1i #:set-mat4
           #:set-2i #:set-3i #:set-4i #:set-mat3 #:set-many #:set-matrices
           #:shape-of #:+packed-per-instance+))
(in-package #:lge2/client/gl)

(defvar *gl* nil)
(defvar *constants* '())
(defvar *programs* '())
(defvar *locations* '())
(defvar *buffer* nil)
(defvar *vao* nil)
(defvar *in-use* nil)
(defvar *scratch* nil)

(defparameter +floats-per-vertex+ 5
  "x, y, r, g, b. Two triangles or one, no index buffer, nothing to keep in
step.")

(defparameter +packed-per-instance+ 4
  "x, y, angle, size -- four sixteen-bit numbers, as the wire carries them.")

(defparameter +quad+
  '((-0.5 . -0.5) (0.5 . -0.5) (0.5 . 0.5)
    (-0.5 . -0.5) (0.5 . 0.5) (-0.5 . 0.5))
  "Six corners in the order two triangles want them, around the centre.")

(defparameter +dart+
  '((1.0 . 0.0) (-0.7 . 0.55) (-0.7 . -0.55))
  "One triangle, nose along the angle. What something that is going somewhere
looks like, and a square is not.")

(defun shape-of (name)
  (cond ((null name) +quad+)
        ((string= name "dart") +dart+)
        (t +quad+)))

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
CHECKED AGAINST THIS TABLE AND NOTHING ELSE. lge2/gl/pass offers eight depth
functions, three faces and three blend modes, and lge2/gl/target six colour
formats. Until this list grew, six of those depth functions, FRONT_AND_BACK, the
ONE factor that both non-alpha blend modes need, and every colour format were
absent from it, so a pass or a target declaring one of them raised inside a
state call instead of setting the state it named.")

(defun constant (key)
  "A GL enum, read once at init.

On a WebGL2RenderingContext these are prototype getters, so reading one per draw
call is a property lookup through the prototype chain several times a frame for
a number that never changes."
  (let ((found (assoc key *constants*)))
    (if found (cdr found) (error "no gl constant named ~a" key))))

(defun constant-named (text)
  "The GL enum whose name is TEXT, the way a layout's field spells its kind.

A layout arrives naming its types as strings -- FLOAT, UNSIGNED_SHORT -- because
a name is something both sides can check and a number is not. Resolving it
through CONSTANT rather than reading it straight off the context keeps
+CONSTANT-NAMES+ the one place an enum is declared: a name nobody listed is an
error here, where it says so, instead of an undefined read that reaches
vertexAttribPointer and configures an attribute out of NaN."
  (dolist (pair +constant-names+ (error "no gl constant is named ~a" text))
    (when (string= text (cdr pair))
      (return (constant (car pair))))))

(defun context () *gl*)

(defun bits (&rest names)
  "The union of the named buffer bits, for CLEAR."
  (let ((mask 0))
    (dolist (name names mask)
      (setf mask (logior mask (constant name))))))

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
          *constants* (mapcar (lambda (pair) (cons (car pair) (oget gl (cdr pair))))
                              +constant-names+)
          *programs* '()
          *locations* '()
          *in-use* nil)
    ((oget gl "enable") (constant :blend))
    ((oget gl "blendFunc") (constant :src-alpha) (constant :one-minus-src-alpha))
    (setf *vao* ((oget gl "createVertexArray"))
          *buffer* ((oget gl "createBuffer")))
    gl))

(defun %shader (kind source)
  (let ((gl *gl*)
        (shader nil))
    (setf shader ((oget gl "createShader") (constant kind)))
    ((oget gl "shaderSource") shader source)
    ((oget gl "compileShader") shader)
    (unless (clbool ((oget gl "getShaderParameter") shader (constant :compile-status)))
      (let ((log ((oget gl "getShaderInfoLog") shader)))
        ((oget gl "deleteShader") shader)
        (error "~a" log)))
    shader))

(defun %missing (name uniforms)
  (let ((text (concatenate 'string "program " name
                           " declares uniforms gl resolved to nothing:")))
    (dolist (uniform uniforms)
      (setf text (concatenate 'string text " " uniform)))
    (complain text)))

(defun add-program (name vertex fragment uniforms)
  "Compile and link a program the server described, and cache the location of
every uniform it declared.

The uniform list is the authority. getUniformLocation takes an array's element
and never the array, so a name left off resolves to nothing here and every write
to it later is dropped without a word.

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
         (fs (%shader :fragment-shader fragment))
         (handle ((oget gl "createProgram")))
         (older (program-named name))
         (missing '()))
    ((oget gl "attachShader") handle vs)
    ((oget gl "attachShader") handle fs)
    ((oget gl "linkProgram") handle)
    ((oget gl "deleteShader") vs)
    ((oget gl "deleteShader") fs)
    (unless (clbool ((oget gl "getProgramParameter") handle (constant :link-status)))
      (error "~a" ((oget gl "getProgramInfoLog") handle)))
    (when older ((oget gl "deleteProgram") older))
    (setf *programs* (cons (cons name handle)
                           (remove name *programs* :key #'car :test #'string=))
          *locations* (remove name *locations*
                              :key (lambda (row) (car (car row)))
                              :test #'string=)
          *in-use* nil)
    (dotimes (i (alen uniforms))
      (let* ((uniform (aget uniforms i))
             (text (clstring uniform))
             (where ((oget gl "getUniformLocation") handle uniform)))
        (when (eq where #j:null)
          (setf missing (cons text missing)))
        (setf *locations* (cons (cons (cons name text) where) *locations*))))
    (when missing (%missing name (reverse missing)))
    handle))

(defun program-named (name)
  (cdr (assoc name *programs* :test #'string=)))

(defun location (name uniform)
  (cdr (assoc (cons name uniform) *locations*
              :test (lambda (a b) (and (string= (car a) (car b))
                                       (string= (cdr a) (cdr b)))))))

(defun use (name)
  (unless (equal name *in-use*)
    (setf *in-use* name)
    ((oget *gl* "useProgram") (program-named name))))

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
  "ARGS through CALL, if UNIFORM has a location in NAME. Every setter below is
this, and a dozen copies of the guard is a dozen chances to miss it."
  `(let ((where (%where ,name ,uniform)))
     (when where ((oget *gl* ,call) where ,@args))))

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
not draw, with no message anywhere. lge2/client/js's +FALSE+ has the rest of it.

M is passed straight through and must already be a Float32Array in column-major
order, which is what GL means by a matrix and what a shader's mat4 reads."
  (%write name uniform "uniformMatrix4fv" +false+ m))

(defun set-mat3 (name uniform m)
  "M, nine floats column-major. +FALSE+ AND NOT NIL, for SET-MAT4's reason."
  (%write name uniform "uniformMatrix3fv" +false+ m))

(defun set-many (name uniform call values)
  "VALUES, a typed array, through CALL: uniform1fv, uniform3iv and the rest.
CALL is named and not chosen here; lge2/wire/uniforms pairs a type with it."
  (%write name uniform call values))

(defun set-matrices (name uniform call values)
  "VALUES, several matrices' worth of floats, through CALL, +FALSE+ transpose."
  (%write name uniform call +false+ values))

(defun %ensure-scratch (floats)
  (when (or (eq *scratch* nil)
            (< (alen *scratch*) floats))
    (setf *scratch* (new #j:Float32Array floats)))
  *scratch*)

(defun %corner (into at x y r g b)
  (setf (oget into at) x
        (oget into (+ at 1)) y
        (oget into (+ at 2)) r
        (oget into (+ at 3)) g
        (oget into (+ at 4)) b)
  (+ at +floats-per-vertex+))

(defun %expand (packed tints count shape width height)
  "Four sixteen-bit numbers and one packed colour a thing, into SHAPE's corners.

The wire carries one row per thing and the GPU wants triangles, and turning one
into the other is the client's whole job here. Sending vertices instead would be
three to six times the bytes to say the same thing, every frame.

Positions arrive quantised against the world's own size and are scaled back
here. Rotation is done here rather than in the vertex shader because the
alternative is an angle per vertex: the same arithmetic once per corner instead
of once per thing, plus the bytes to carry it."
  (let* ((corners (length shape))
         (verts (%ensure-scratch (* count corners +floats-per-vertex+)))
         (sx (/ width 65535.0))
         (sy (/ height 65535.0))
         (at 0))
    (dotimes (i count verts)
      (let* ((base (* i +packed-per-instance+))
             (x (* (aget packed base) sx))
             (y (* (aget packed (+ base 1)) sy))
             (angle (- (/ (aget packed (+ base 2)) 10430.0) 3.14159265))
             (size (aget packed (+ base 3)))
             (colour (aget tints i))
             (r (/ (logand (ash colour -16) 255) 255.0))
             (g (/ (logand (ash colour -8) 255) 255.0))
             (b (/ (logand colour 255) 255.0))
             (cs (* size (cos* angle)))
             (sn (* size (sin* angle))))
        (dolist (corner shape)
          (let ((lx (car corner))
                (ly (cdr corner)))
            (setf at (%corner verts at
                              (+ x (- (* lx cs) (* ly sn)))
                              (+ y (+ (* lx sn) (* ly cs)))
                              r g b))))))))

(defun draw-quads (name packed tints count width height &optional shape-name)
  (when (plusp count)
    (let* ((gl *gl*)
           (shape (shape-of shape-name))
           (corners (length shape))
           (verts (%expand packed tints count shape width height))
           (stride (* 4 +floats-per-vertex+)))
      (use name)
      (set-2f name "u_resolution" width height)
      ((oget gl "bindVertexArray") *vao*)
      ((oget gl "bindBuffer") (constant :array-buffer) *buffer*)
      ((oget gl "bufferData") (constant :array-buffer)
       ((oget verts "subarray") 0 (* count corners +floats-per-vertex+))
       (constant :dynamic-draw))
      ((oget gl "enableVertexAttribArray") 0)
      ((oget gl "vertexAttribPointer") 0 2 (constant :float) +false+ stride 0)
      ((oget gl "enableVertexAttribArray") 1)
      ((oget gl "vertexAttribPointer") 1 3 (constant :float) +false+ stride 8)
      ((oget gl "drawArrays") (constant :triangles) 0 (* count corners)))))
