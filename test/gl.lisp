(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/gl
  (:use #:cl)
  (:local-nicknames (#:blob #:lisp-graphics/wire/blob)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:layout #:lisp-graphics/gl/layout)
                    (#:program #:lisp-graphics/gl/program)
                    (#:mesh #:lisp-graphics/gl/mesh)
                    (#:target #:lisp-graphics/gl/target)
                    (#:pass #:lisp-graphics/gl/pass)))
(in-package #:lisp-graphics/test/gl)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defmacro refused (&body body)
  "Whether BODY signalled. A declaration that must not register is not tested
by its answer: MESH answers a name and FORGET answers NIL, so IGNORE-ERRORS
cannot tell a refusal from a success."
  `(handler-case (progn ,@body nil)
     (error () t)))

(defun octets (n &optional (from 0))
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (mod (+ i from) 256)))))

(layout:deflayout "gl-vertex" (pos 3 :f32) (uv 2 :f32))
(layout:deflayout "gl-instance" (offset 3 :f32) (tint 4 :u8 :normalise t))

(program:defprogram "gl-probe"
  :vertex "void main() { gl_Position = vec4(0.0, 0.0, 0.0, 1.0); }"
  :fragment "out vec4 frag; void main() { frag = vec4(1.0); }")

(target:deftarget "gl-half" :width 320 :height 180 :colour :rgba8 :depth t)

(defparameter +quad-verts+ (octets 80 7))
(defparameter +quad-indices+ #(0 1 2 0 2 3))
(defparameter +quad-bounds+ #(-1.0 -1.0 0.0 1.0 1.0 0.0))

(defun declare-mesh (&key (name "gl-bad") (layout "gl-vertex")
                       (verts +quad-verts+) (indices +quad-indices+)
                       (bounds +quad-bounds+))
  (mesh:mesh name :layout layout :verts verts :indices indices :bounds bounds))

(check "a layout of five floats is twenty bytes a row"
       (= 20 (layout:stride (layout:named "gl-vertex"))))

(check "a vertex blob that is not a whole number of rows is refused"
       (and (refused (declare-mesh :verts (octets 81)))
            (null (mesh:named "gl-bad"))))

(check "an index past the last vertex is refused"
       (and (refused (declare-mesh :indices #(0 1 4 0 2 3)))
            (null (mesh:named "gl-bad"))))

(check "an index count that is not a whole number of triangles is refused"
       (and (refused (declare-mesh :indices #(0 1 2 0)))
            (null (mesh:named "gl-bad"))))

(check "a negative index is refused"
       (and (refused (declare-mesh :indices #(0 1 -1)))
            (null (mesh:named "gl-bad"))))

(check "a mesh naming a layout that is not declared is refused"
       (and (refused (declare-mesh :layout "nonesuch"))
            (null (mesh:named "gl-bad"))))

(check "a box that is not six numbers is refused"
       (and (refused (declare-mesh :bounds #(0.0 0.0 0.0)))
            (null (mesh:named "gl-bad"))))

(check "a mesh that passes every check registers, and counts its own rows"
       (progn (declare-mesh :name "gl-quad")
              (let ((m (mesh:named "gl-quad")))
                (and m (= 4 (mesh:vertices m)) (= 2 (mesh:tris m))))))

(check "the encoded payload is computed once and reused"
       (eq (mesh:frame "gl-quad") (mesh:frame "gl-quad")))

(defun json-frame (frame)
  "Exercise the text transport, which encodes raw buffers during serialization."
  (com.inuoe.jzon:parse (com.inuoe.jzon:stringify frame)))

(check "the payload holds the vertices, encoded, and the triangle count"
       (let ((f (json-frame (mesh:frame "gl-quad"))))
         (and (string= (blob:u8-blob +quad-verts+) (gethash "verts" f))
              (string= (blob:u32-blob +quad-indices+) (gethash "indices" f))
              (eql 2 (gethash "tris" f)))))

(check "a mesh names its layout rather than carrying a copy of one"
       (string= "gl-vertex" (gethash "layout" (mesh:frame "gl-quad"))))

(check "forget removes a mesh from the registry and from the plural"
       (progn (declare-mesh :name "gl-gone")
              (mesh:forget "gl-gone")
              (and (null (mesh:named "gl-gone"))
                   (notany (lambda (m) (string= "gl-gone" (mesh:name m)))
                           (mesh:meshes))
                   (refused (mesh:frame "gl-gone")))))

(check "the frame that takes a mesh away names it"
       (string= "gl-gone" (gethash "name" (mesh:unmesh-frame "gl-gone"))))

(check "the default framebuffer is declared without anyone declaring it"
       (let ((s (target:named target:+screen+)))
         (and s (target:screenp s) (zerop (target:width s))
              (zerop (target:height s)))))

(check "the default framebuffer cannot be forgotten"
       (and (refused (target:forget target:+screen+))
            (target:named target:+screen+)))

(check "a colour format that is not a format is refused"
       (and (refused (target:target "gl-bad-target" :colour :rgba9))
            (null (target:named "gl-bad-target"))))

(check "a target carries its format as a gl enum name"
       (string= "RGBA8" (gethash "colour" (target:wire (target:named "gl-half")))))

(check "a pass naming a program that is not declared is refused"
       (and (refused (pass:pass "gl-bad-pass" :program "nonesuch"
                                             :target target:+screen+))
            (null (pass:named "gl-bad-pass"))))

(check "a pass naming a target that is not declared is refused"
       (and (refused (pass:pass "gl-bad-pass" :program "gl-probe"
                                             :target "nonesuch"))
            (null (pass:named "gl-bad-pass"))))

(check "a pass of a kind that is not a kind is refused"
       (and (refused (pass:pass "gl-bad-pass" :program "gl-probe"
                                             :target target:+screen+
                                             :kind :compute))
            (null (pass:named "gl-bad-pass"))))

(check "a depth function, winding or blend mode that is not one is refused"
       (and (refused (pass:pass "gl-bad-pass" :program "gl-probe"
                                             :target target:+screen+
                                             :depth-func :sooner))
            (refused (pass:pass "gl-bad-pass" :program "gl-probe"
                                             :target target:+screen+
                                             :winding :widdershins))
            (refused (pass:pass "gl-bad-pass" :program "gl-probe"
                                             :target target:+screen+
                                             :blend :multiply))
            (null (pass:named "gl-bad-pass"))))

(check "clearing the colour buffer with no colour to clear it to is refused"
       (and (refused (pass:pass "gl-bad-pass" :program "gl-probe"
                                             :target target:+screen+
                                             :clear-mask '(:colour)))
            (null (pass:named "gl-bad-pass"))))

(pass:defpass "gl-present"
  :program "gl-probe" :target target:+screen+ :priority 100 :kind :fullscreen
  :depth-test nil :depth-write nil :cull nil)

(pass:defpass "gl-opaque"
  :program "gl-probe" :target "gl-half" :priority 10
  :clear '(0.0 0.0 0.0 1.0) :clear-mask '(:colour :depth)
  :depth-test t :depth-write t :cull :back :winding :ccw)

(pass:defpass "gl-overlay"
  :program "gl-probe" :target "gl-half" :priority 50
  :depth-test nil :depth-write nil :blend :alpha)

(check "passes come back in priority order"
       (equal '("gl-opaque" "gl-overlay" "gl-present")
              (mapcar #'pass:name (pass:passes))))

(check "a pass inserted between two others needs no renumbering"
       (progn (pass:defpass "gl-shadow" :program "gl-probe" :target "gl-half"
                                        :priority 5)
              (prog1 (equal '("gl-shadow" "gl-opaque" "gl-overlay" "gl-present")
                            (mapcar #'pass:name (pass:passes)))
                (pass:forget "gl-shadow"))))

(check "a pass carries its own state and inherits none"
       (let ((opaque (pass:wire (pass:named "gl-opaque")))
             (overlay (pass:wire (pass:named "gl-overlay"))))
         (and (eq t (gethash "depth-write" opaque))
              (null (gethash "blend" opaque))
              (string= "BACK" (gethash "cull" opaque))
              (string= "CCW" (gethash "winding" opaque))
              (null (gethash "depth-write" overlay))
              (equalp #("SRC_ALPHA" "ONE_MINUS_SRC_ALPHA")
                      (gethash "blend" overlay)))))

(check "a clear mask travels as gl bit names"
       (equalp #("COLOR_BUFFER_BIT" "DEPTH_BUFFER_BIT")
               (gethash "clear-mask" (pass:wire (pass:named "gl-opaque")))))

(check "a fullscreen pass says so"
       (string= "fullscreen" (gethash "kind" (pass:wire (pass:named "gl-present")))))

(check "the render frame carries the layouts, the targets and the passes"
       (let ((f (pass:frame)))
         (and (string= "render" (frame:frame-type f))
              (find "gl-vertex" (gethash "layouts" f)
                    :key (lambda (l) (gethash "name" l)) :test #'string=)
              (find "gl-instance" (gethash "layouts" f)
                    :key (lambda (l) (gethash "name" l)) :test #'string=)
              (find target:+screen+ (gethash "targets" f)
                    :key (lambda (tg) (gethash "name" tg)) :test #'string=)
              (equal '("gl-opaque" "gl-overlay" "gl-present")
                     (map 'list (lambda (p) (gethash "name" p))
                          (gethash "passes" f))))))

(check "the mesh frame round-trips"
       (let ((f (json-frame
                 (frame:build "mesh" :name "m" :layout "gl-vertex"
                              :verts (octets 20) :indices #(0 1 2)
                              :bounds +quad-bounds+ :tris 1))))
         (and (string= "mesh" (frame:frame-type f))
              (string= "m" (frame:read-of "mesh" "name" f))
              (string= "gl-vertex" (frame:read-of "mesh" "layout" f))
              (string= (blob:u8-blob (octets 20))
                       (frame:read-of "mesh" "verts" f))
              (string= (blob:u32-blob #(0 1 2))
                       (frame:read-of "mesh" "indices" f))
              (string= (blob:f32-blob +quad-bounds+)
                       (frame:read-of "mesh" "bounds" f))
              (eql 1 (frame:read-of "mesh" "tris" f)))))

(check "the unmesh frame round-trips"
       (let ((f (frame:build "unmesh" :name "m")))
         (and (string= "unmesh" (frame:frame-type f))
              (string= "m" (frame:read-of "unmesh" "name" f)))))

(check "the render frame round-trips"
       (let* ((ls (vector "l")) (ts (vector "t")) (ps (vector "p"))
              (f (frame:build "render" :layouts ls :targets ts :passes ps)))
         (and (string= "render" (frame:frame-type f))
              (eq ls (frame:read-of "render" "layouts" f))
              (eq ts (frame:read-of "render" "targets" f))
              (eq ps (frame:read-of "render" "passes" f)))))

(check "the view frame round-trips"
       (let* ((m (make-array 16 :initial-element 1.0))
              (eye #(1.0 2.0 3.0))
              (f (json-frame (frame:build "view" :projection m :camera m :eye eye))))
         (and (string= "view" (frame:frame-type f))
              (string= (blob:f32-blob m) (frame:read-of "view" "projection" f))
              (string= (blob:f32-blob m) (frame:read-of "view" "camera" f))
              (string= (blob:f32-blob eye) (frame:read-of "view" "eye" f)))))

(check "the draws frame round-trips"
       (let ((f (json-frame
                 (frame:build "draws" :pass "gl-opaque" :mesh "gl-quad"
                              :instances 3 :layout "gl-instance"
                              :data (octets 48)))))
         (and (string= "draws" (frame:frame-type f))
              (string= "gl-opaque" (frame:read-of "draws" "pass" f))
              (string= "gl-quad" (frame:read-of "draws" "mesh" f))
              (eql 3 (frame:read-of "draws" "instances" f))
              (string= "gl-instance" (frame:read-of "draws" "layout" f))
              (string= (blob:u8-blob (octets 48))
                       (frame:read-of "draws" "data" f)))))

(check "the look frame round-trips, and is the one the client builds"
       (let ((f (frame:build "look" :dx 1.5 :dy -2.5 :buttons 1)))
         (and (string= "look" (frame:frame-type f))
              (= 1.5 (frame:read-of "look" "dx" f))
              (= -2.5 (frame:read-of "look" "dy" f))
              (eql 1 (frame:read-of "look" "buttons" f))
              (fboundp 'lisp-graphics/wire/view::look-dx)
              (not (fboundp 'lisp-graphics/wire/view::look)))))

(check "every frame this file declares is in the schema"
       (every #'frame:frame-declared-p
              '("mesh" "unmesh" "render" "view" "draws" "look")))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
