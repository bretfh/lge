(require :asdf)
(asdf:load-system :lisp-graphics/browser)
(load (merge-pathnames "live-harness.lisp" *load-truename*))

(defpackage #:lisp-graphics/test/live
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:page #:lisp-graphics/test/live-harness)
                    (#:build #:lisp-graphics/build/client)
                    (#:game #:lisp-graphics/game/protocol)
                    (#:serve #:lisp-graphics/game/serve)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:layout #:lisp-graphics/gl/layout)
                    (#:target #:lisp-graphics/gl/target)
                    (#:pass #:lisp-graphics/gl/pass)
                    (#:geometry #:lisp-graphics/gl/mesh)
                    (#:picture #:lisp-graphics/gl/texture)
                    (#:program #:lisp-graphics/gl/program)
                    (#:shader #:lisp-graphics/gl/shader)
                    (#:blob #:lisp-graphics/wire/blob)
                    (#:view #:lisp-graphics/wire/view)
                    (#:wire #:lisp-graphics/wire/frame)
                    (#:scene #:lisp-graphics/wire/scene)
                    (#:keys #:lisp-graphics/game/keymap)
                    (#:sock #:lisp-graphics/serve/socket)))
(in-package #:lisp-graphics/test/live)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (if ,form
                            (format t "~&  ok  ~a~%" ,name)
                            (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun report-and-exit ()
  (format t "~&~d checks, ~d failures~%" *checks* *failures*)
  (finish-output)
  (sb-ext:exit :code (if (plusp *failures*) 1 0)))

(setf *random-state* (make-random-state t))
(defparameter +port+ (+ 8300 (random 20))
  "Its own range. test/serve.lisp holds 8600-8689 and the two overlapped for a
while, which never bit only because verify runs them one after another.")
(defparameter +debug-port+ (+ 8360 (random 20)))

;;; the game the browser is pointed at

(shader:define-shader-entity tinted () ())

(shader:define-class-shader (tinted :fragment 10)
  "vec3 tint(vec3 c) { return c; }")

(shader:define-shader-entity surface (tinted)
  ((glow :initform (vector 0.25 0.5 0.75) :accessor glow :uniform :vec3)))

(shader:define-class-shader (surface :vertex)
  "layout(location = 0) in vec2 a_pos;"
  "layout(location = 1) in vec2 a_offset;"
  "void main() { gl_Position = vec4(a_pos * 0.35 + a_offset, 0.0, 1.0); }")

(shader:define-class-shader (surface :fragment 100)
  "out vec4 frag;"
  "void main() { frag = vec4(tint(u_glow), 1.0); }")

(shader:define-shader-entity present () ())

(shader:define-class-shader (present :vertex)
  "out vec2 v_uv;"
  "void main() {"
  "  vec2 corner = vec2(float((gl_VertexID << 1) & 2), float(gl_VertexID & 2));"
  "  v_uv = corner;"
  "  gl_Position = vec4(corner * 2.0 - 1.0, 0.0, 1.0);"
  "}")

(shader:define-class-shader (present :fragment)
  "uniform sampler2D u_offscreen;"
  "in vec2 v_uv;"
  "out vec4 frag;"
  "void main() { frag = vec4(texture(u_offscreen, v_uv).rgb, 1.0); }")

(defvar *surface* nil)

(defvar *acted* (d:box '())
  "Every action the server was told about, newest first.

What proves the loop closed. A page that resolves a key locally has resolved it
somewhere nobody can spend; the assertion worth making is that pressing the
newly bound key put the action on the socket and this image read it.")

(defun declare-keys (&rest bindings)
  "The map the page is given. Redeclared by the check below with another key in
it, which is the whole feature under test."
  (keys:keymap "live-keys"
               :bindings (or bindings '(("KeyW" :forward) ("KeyS" :back))))
  (keys:use "live-keys"))

(defun declare-programs ()
  (shader:entity-program 'surface :attributes (list "a_pos" "a_offset"))
  (shader:entity-program 'present :uniforms (list "u_offscreen")))

(defun quad-bytes (columns)
  "COLUMNS unit quads side by side, as vertex octets and indices.

Two numbers a vertex and six indices a quad, so the count the browser reports
back moves when COLUMNS does and moves by a number nothing else could produce."
  (let ((verts (make-array 0 :element-type '(unsigned-byte 8)
                             :adjustable t :fill-pointer 0))
        (indices (make-array 0 :element-type '(unsigned-byte 32)
                               :adjustable t :fill-pointer 0)))
    (flet ((f32 (x)
             (let ((bits (blob:single-bits (float x 1.0))))
               (dotimes (i 4)
                 (vector-push-extend (ldb (byte 8 (* i 8)) bits) verts)))))
      (dotimes (c columns)
        (let ((shift (* 1.2 (- c (/ (1- columns) 2.0))))
              (base (* 4 c)))
          (dolist (corner '((-0.5 -0.5) (0.5 -0.5) (0.5 0.5) (-0.5 0.5)))
            (f32 (+ (first corner) shift))
            (f32 (second corner)))
          (dolist (k '(0 1 2 0 2 3))
            (vector-push-extend (+ base k) indices)))))
    (values (coerce verts '(simple-array (unsigned-byte 8) (*)))
            (coerce indices '(simple-array (unsigned-byte 32) (*))))))

(defun declare-mesh (columns)
  (multiple-value-bind (verts indices) (quad-bytes columns)
    (geometry:defmesh "quad"
      :layout "verts" :verts verts :indices indices
      :bounds (list -4.0 -1.0 0.0 4.0 1.0 0.0))))

(defun rows-bytes (n)
  "N instance rows, each an offset in clip space."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0)))
    (flet ((f32 (x)
             (let ((bits (blob:single-bits (float x 1.0))))
               (dotimes (i 4)
                 (vector-push-extend (ldb (byte 8 (* i 8)) bits) out)))))
      (dotimes (i n)
        (f32 (- (* 0.3 i) 0.45))
        (f32 (* 0.12 (- (mod i 3) 1)))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun draws-frame (n)
  (view:draws :pass "world" :mesh "quad" :instances n
              :layout "rows" :data (rows-bytes n)))

(defun solid (width height)
  (make-array (* width height 4) :element-type '(unsigned-byte 8)
                                 :initial-element 180))

(defun declare-texture (side)
  (picture:deftexture "probe-tex"
    :kind :2d :width side :height side :layers 1
    :levels (list (solid side side))
    :min-filter :nearest :mag-filter :nearest
    :wrap-s :clamp-to-edge :wrap-t :clamp-to-edge))

(defun declare-graph ()
  (layout:deflayout "verts"
    (pos 2 :f32))
  (layout:deflayout "rows"
    (offset 2 :f32))
  (layout:deflayout "probe"
    (pad 2 :f32))
  (target:deftarget "screen"
    :width 640 :height 360)
  (target:deftarget "offscreen"
    :width 160 :height 90 :colour :rgba8 :depth nil)
  (pass:defpass "world"
    :program "surface" :target "offscreen" :priority 10 :kind :draws
    :clear (list 0.02 0.03 0.05 1.0) :clear-mask (list :colour)
    :depth-test nil :depth-func :lequal :depth-write nil
    :cull nil :winding :ccw :blend nil)
  (pass:defpass "present"
    :program "present" :target "screen" :priority 20 :kind :fullscreen
    :clear (list 0.0 0.0 0.0 1.0) :clear-mask (list :colour)
    :depth-test nil :depth-write nil :cull nil :blend nil))

(defclass live (game:game) ()
  (:default-initargs :name "live" :rate 30)
  (:documentation "One quad mesh drawn into a small target and put on the
screen. Everything it declares is here to be redeclared while a browser watches,
and it draws at all so that the pixels are worth reading."))

(defmethod game:setup ((g live))
  (declare (ignore g))
  (setf *surface* (make-instance 'surface))
  (declare-keys)
  (declare-programs)
  (declare-texture 8)
  (declare-graph)
  (declare-mesh 1)
  (shader:watch :lisp-graphics-live
                (lambda (name) (declare (ignore name)) (declare-programs))))

(defmethod game:teardown ((g live))
  (declare (ignore g))
  (shader:unwatch :lisp-graphics-live))

(defmethod game:shading ((g live))
  (declare (ignore g))
  (list (cons "world" *surface*)))

(defmethod game:greet ((g live) id)
  (call-next-method)
  (sock:send-to id (draws-frame 2)))

(defmethod game:tick ((g live) seconds)
  (declare (ignore seconds))
  (sock:broadcast (draws-frame 2)))

(defmethod game:act ((g live) id what)
  "Whatever the page sent, by action and never by code."
  (declare (ignore id))
  (when (and (string= "act" (wire:frame-type what)) (scene:act-down what))
    (d:swap! *acted*
             (let ((action (keys:action (scene:act-action what)))
                   (code (scene:act-name what)))
               (lambda (all) (cons (cons code action) all))))))

;;; what the page is asked

(defparameter +drawn-instances+
  "return L('(fourth (assoc \"world/quad\" lisp-graphics/client/render::*draws* :test (function string=)))')")

(defparameter +probe-stride+
  "return L('(lisp-graphics/client/render:layout-named \"probe\")').stride")

(defparameter +offscreen-width+
  "return L('(lisp-graphics/client/target:target-named \"offscreen\")').width")

(defparameter +world-depth-func+
  "return L('(lisp-graphics/client/bind:pass-named \"world\")')['depth-func']")

(defparameter +quad-indices+
  "return L('(lisp-graphics/client/mesh:mesh-named \"quad\")').count")

(defparameter +texture-width+
  "return L('(lisp-graphics/client/texture:texture-named \"probe-tex\")').width")

(defparameter +sin-yaw+
  "var c=L('lisp-graphics/client/view:*camera*');return c?c[2]:'none'")

(defparameter +glow-value+
  "var block=L('lisp-graphics/client/uniforms::*reads-at*').world;
   return L('lisp-graphics/client/uniforms::*held-at*')[block].$floats[0]")

(defparameter +live-uniform-linked+
  "var p=L('(lisp-graphics/client/gl:program-named \"surface\")');
   var gl=L('(lisp-graphics/client/gl:context)');
   return gl.getUniformLocation(p,'u_live')===null?0:1")

(defparameter +offscreen-red+
  "var px=L('(lisp-graphics/client/target:readback \"offscreen\" 0 0)');
   var sum=0;
   for(var i=0;i<px.length;i+=4){sum+=px[i]}
   return sum")

(defparameter +map-held+
  "return String(L('(lisp-graphics/client/input:keymap-of)'))")

(defun asks-action (code)
  "The action the page resolves CODE to, as a JS string.

STRING() AROUND IT because a CL string in the page is an array of characters and
returnByValue would hand back an array. Empty for a key nobody bound, which is
what the client answers and is not an error."
  (format nil "return String(L('(or (lisp-graphics/client/input:action-of ~s) \"\")'))"
          code))

(defun presses (code)
  "Press CODE in the page for real and answer whether FORWARD is held.

A dispatched KeyboardEvent goes through the page's own keydown listener, so what
is exercised is the client's resolution and its send, not a function called by
name from outside it."
  (format nil "window.dispatchEvent(new KeyboardEvent('keydown',{code:'~a'}));~
               return L('(if (lisp-graphics/client/input:held-p \"forward\") 1 0)')"
          code))

(defun releases (code)
  (format nil "window.dispatchEvent(new KeyboardEvent('keyup',{code:'~a'}));~
               return L('(if (lisp-graphics/client/input:held-p \"forward\") 1 0)')"
          code))

(defun heard-code (code &key (seconds 4.0))
  "Wait for CODE to turn up in what the page told the server, and answer the
pair it arrived as. Polled for the reason PAGE-UNTIL polls: a press and a socket
are a race, and a fixed wait is either slow or short."
  (loop :repeat (max 1 (round (/ seconds 0.1)))
        :for found := (assoc code (d:held *acted*) :test #'string=)
        :when found :do (return-from heard-code found)
        :do (sleep 0.1))
  nil)

(defun near (value want)
  (and (realp value) (< (abs (- value want)) 0.02)))

(defun changed-from (was)
  (lambda (v) (and (not (page:erred-p v)) (not (equal v was)))))

;;; the run

(let ((stale (build:stale-sources)))
  (when stale
    (format t "~&; the bundle is older than ~{~a~^, ~}; rebuilding it~%"
            (mapcar #'file-namestring stale))
    (lisp-graphics/build/jscl:compile-client)))

(serve:start 'live :port +port+)
(sleep 0.4)

(unwind-protect
     (let ((up (page:open-page (format nil "http://localhost:~a/" +port+)
                               +debug-port+)))

(check "a browser connects, is greeted, and holds a render graph" up)

(check "a shader entity composes through its precedence list"
       (let ((text (program:fragment (program:named "surface"))))
         (and (search "vec3 tint" text)
              (search "void main" text)
              (< (search "vec3 tint" text) (search "void main" text)))))

(check "the version line goes on once, and first"
       (let ((text (program:fragment (program:named "surface"))))
         (and (zerop (search "#version 300 es" text))
              (null (search "#version" text :start2 15)))))

(check "a redefined tick method is what the page's next frame draws"
       (let ((before (page:page-js +drawn-instances+)))
         (defmethod game:tick ((g live) seconds)
           (declare (ignore seconds))
           (sock:broadcast (draws-frame 5)))
         (and (eql before 2)
              (eql 5 (page:page-until +drawn-instances+
                                      (lambda (v) (eql v 5)))))))

(check "setf on a uniform slot changes the value the page holds for that pass"
       (let ((before (page:page-js +glow-value+)))
         (setf (glow *surface*) (vector 0.9 0.1 0.2))
         (and (near before 0.25)
              (near (page:page-until +glow-value+
                                     (lambda (v) (near v 0.9)))
                    0.9))))

(check "a redefined layout reaches the page as a new stride"
       (let ((before (page:page-js +probe-stride+)))
         (layout:deflayout "probe"
           (pad 2 :f32)
           (more 2 :f32))
         (and (eql before 8)
              (eql 16 (page:page-until +probe-stride+
                                       (lambda (v) (eql v 16)))))))

(check "a redefined target is rebuilt on the card at the new size"
       (let ((before (page:page-js +offscreen-width+)))
         (target:deftarget "offscreen"
           :width 192 :height 90 :colour :rgba8 :depth nil)
         (and (eql before 160)
              (eql 192 (page:page-until +offscreen-width+
                                        (lambda (v) (eql v 192)))))))

(check "a redefined pass reaches the page as new state in the pass list it walks"
       (let ((before (page:page-js +world-depth-func+)))
         (pass:defpass "world"
           :program "surface" :target "offscreen" :priority 10 :kind :draws
           :clear (list 0.02 0.03 0.05 1.0) :clear-mask (list :colour)
           :depth-test nil :depth-func :greater :depth-write nil
           :cull nil :winding :ccw :blend nil)
         (and (equal before "LEQUAL")
              (equal "GREATER"
                     (page:page-until +world-depth-func+
                                      (lambda (v) (equal v "GREATER")))))))

(check "a mesh and a texture the page already holds survive a graph resend"
       (and (eql 6 (page:page-js +quad-indices+))
            (eql 8 (page:page-js +texture-width+))))

(check "a redefined mesh is on the card with its new index count"
       (let ((before (page:page-js +quad-indices+)))
         (declare-mesh 3)
         (and (eql before 6)
              (eql 18 (page:page-until +quad-indices+
                                       (lambda (v) (eql v 18)))))))

(check "a redefined texture is on the card at its new dimensions"
       (let ((before (page:page-js +texture-width+)))
         (declare-texture 16)
         (and (eql before 8)
              (eql 16 (page:page-until +texture-width+
                                       (lambda (v) (eql v 16)))))))

(check "a redefined shader mixin is recompiled and relinked in the page"
       (let ((before (page:page-js +live-uniform-linked+)))
         (shader:define-class-shader (tinted :fragment 10)
           "uniform float u_live;"
           "vec3 tint(vec3 c) { return c.bgr * (1.0 - u_live); }")
         (and (eql before 0)
              (eql 1 (page:page-until +live-uniform-linked+
                                      (lambda (v) (eql v 1)))))))

(check "and the card drew the new shader, as pixels read back off the target"
       (let ((before (page:page-js +offscreen-red+)))
         (shader:define-class-shader (tinted :fragment 10)
           "uniform float u_live;"
           "vec3 tint(vec3 c) { return c.gbr * (1.0 - u_live); }")
         (let ((after (page:page-until +offscreen-red+ (changed-from before))))
           (and (realp before) (realp after) (/= before after)))))

(check "a browser is greeted with the current keymap and resolves a code by it"
       (and (equal "live-keys" (page:page-js +map-held+))
            (equal "forward" (page:page-js (asks-action "KeyW")))
            (equal "back" (page:page-js (asks-action "KeyS")))
            (equal "" (page:page-js (asks-action "KeyJ")))))

(check "a keymap redefined at the repl rebinds the page, and the new key works"
       (let ((before (page:page-js (asks-action "KeyJ"))))
         (declare-keys '("KeyJ" :forward) '("KeyS" :back))
         (let ((after (page:page-until (asks-action "KeyJ")
                                       (lambda (v) (equal v "forward")))))
           (d:put! *acted* '())
           (let* ((down (page:page-js (presses "KeyJ")))
                  (heard (heard-code "KeyJ"))
                  (up (page:page-js (releases "KeyJ"))))
             (and (equal before "")
                  (equal after "forward")
                  (equal "" (page:page-js (asks-action "KeyW")))
                  (eql down 1)
                  (eql up 0)
                  (equal (cons "KeyJ" :forward) heard))))))

(check "unwatching the engine's listener stops a redefinition reaching the page"
       (let ((listener (d:at (registry:listeners) :lisp-graphics-game))
             (before (page:page-js +quad-indices+)))
         (registry:unwatch :lisp-graphics-game)
         (declare-mesh 5)
         (let ((deaf (page:page-steady +quad-indices+ 2.0)))
           (registry:watch :lisp-graphics-game listener)
           (declare-mesh 7)
           (let ((heard (page:page-until +quad-indices+
                                         (lambda (v) (eql v 42)))))
             (and (eql before 18)
                  (eql deaf 18)
                  (eql heard 42))))))

(check "a view with a pose is finished on the page, a look turns it before any answer, and the answer settles it"
       (progn
         (sock:broadcast (view:steer :yaw-per-count -0.1 :pitch-per-count -0.1
                                     :pitch-min -1.5 :pitch-max 1.5)
                         :key view:+steer-key+)
         (sock:broadcast (view:view :eye (vector 0.0 0.0 0.0) :yaw 0.5 :pitch 0.0
                                    :seq 0)
                         :key view:+view-key+)
         (let ((held (page:page-until +sin-yaw+ (lambda (v) (near v 0.479)))))
           (page:page-js "L('(lisp-graphics/client/view:turn 10 0)');L('(lisp-graphics/client/view:compose)');return 1")
           (let ((guessed (page:page-js +sin-yaw+)))
             (sock:broadcast (view:view :eye (vector 0.0 0.0 0.0) :yaw -0.5
                                        :pitch 0.0 :seq 1)
                             :key view:+view-key+)
             (sleep 0.4)
             (let ((agreed (page:page-js +sin-yaw+)))
               (sock:broadcast (view:view :eye (vector 0.0 0.0 0.0) :yaw 0.5
                                          :pitch 0.0 :seq 1)
                               :key view:+view-key+)
               (let ((snapped (page:page-until +sin-yaw+
                                               (lambda (v) (near v 0.479)))))
                 (and (near held 0.479)
                      (near guessed -0.479)
                      (near agreed -0.479)
                      (near snapped 0.479))))))))

(check "a page whose socket the server drops reloads itself and is back"
       (progn
         (page:page-js "window.__mark=1;return 1")
         (let ((was sock:*idle-seconds*))
           (setf sock:*idle-seconds* -1)
           (unwind-protect
                (page:page-until "return window.__mark?0:1"
                                 (lambda (v) (eql v 1)) :seconds 20)
             (setf sock:*idle-seconds* was)))
         (eql 1 (page:page-until
                 "return L('(lisp-graphics/client/render:graph-p)')===L('nil')?0:1"
                 (lambda (v) (eql v 1)) :seconds 30))))

       nil)
  (progn (ignore-errors
          (format *error-output* "~&      fault  ~s~%" (page:fault-text)))
         (page:close-page)
         (serve:stop)))

(when (plusp *failures*)
  (format *error-output* "~&      the page said:~%")
  (dolist (line (page:said))
    (format *error-output* "        ~a~%" line)))

(report-and-exit)
