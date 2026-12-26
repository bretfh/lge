(require :asdf)
(load (merge-pathnames "common.lisp" *load-truename*))
(asdf:load-system :lisp-graphics/workspace)
(asdf:load-system :lisp-graphics/browser-scene)
(load (merge-pathnames "../live-harness.lisp" *load-truename*))
(defpackage #:lisp-graphics/test/baseline/picking
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/test/baseline)
  (:local-nicknames (#:browser #:lisp-graphics/test/live-harness) (#:game #:lisp-graphics/game/protocol)
                    (#:s #:lisp-graphics/scene/display) (#:rig #:lisp-graphics/scene/rig)
                    (#:serve #:lisp-graphics/game/serve) (#:program #:lisp-graphics/gl/program)
                    (#:glb #:lisp-graphics/gl/gltf) (#:mesh #:lisp-graphics/gl/mesh)
                    (#:pick #:lisp-graphics/studio/picking) (#:pose #:lisp-graphics/wire/pose)))
(in-package #:lisp-graphics/test/baseline/picking)

(defclass id-game (lisp-graphics/browser-scene:browser-game) ((palettes :initarg :palettes :reader palettes)))

(defmethod game:setup :after ((g id-game))
  "Keep the production vertex transforms and depth test. Encode part and actor in RGB."
  (let* ((program (program:named "skin-preview")) (source (program:vertex program))
         (at (search "gl_Position=u_projection" source)))
    (assert at)
    (program:program "skin-preview" :uniforms (program:uniforms program)
      :vertex (concatenate 'string (subseq source (length (program:source "")) at)
                           "rgb=vec3((part+1.)/255.,base.x<0.?0.:1.,1.);"
                           (subseq source at))
      :fragment "in vec3 rgb; out vec4 frag; void main(){frag=vec4(rgb,1.);}"))
  (setf (s:camera g) #(0 0 2.6 0 0) (s:dirty g) nil))

(defmethod game:greet :after ((g id-game) id)
  "Freeze a known presentation sample in the client while the server holds the latest pose."
  (let* ((palette (apply #'concatenate '(simple-array single-float (*)) (palettes g)))
         (slot (rig:rig-stream (first (rig:rigs)))) (n (/ (length palette) 16)))
    (lisp-graphics/serve/socket:send-to id (pose:pose :skeleton slot :clip "source" :joints n
                                            :palette (pose:pack-palette palette n))
                              :key (concatenate 'string "pose/" slot))))

(defun two-figures (kind clip-name)
  (let ((clip (position clip-name (field (rig-info) "clips") :test #'equal)))
    (assert clip () "Missing fixture clip ~A" clip-name)
    (flet ((figure (id x phase)
             (object "id" id "type" kind "name" id "parent" "root"
                     "props" (object "clip" clip "phase" phase "x" x "y" .53))))
      (instantiate
       (object "version" 1 "name" "Picking" "entry" "main"
               "scenes" (vector (object "id" "main" "name" "Main" "nodes"
                   (vector (object "id" "root" "name" "Root" "type" "Group" "props" (object))
                           (figure "left" -.57 .29) (figure "right" .57 .43)))))))))

(defun midpoint (world)
  "Apply the client's elementwise interpolation to two poses 1/30 second apart."
  (let ((old (loop for a in (rig:figures world) collect (copy-seq (figure-palette a world)))))
    (advance world (/ 1.0 30))
    (loop for a in (rig:figures world) for first in old
          collect (lisp-graphics/shared/mix:mix-floats first first (figure-palette a world) .5 (length first)))))

(defun verify-buffer (file model)
  "Check every packed joint against the original GLB joint name, including remapped slots."
  (let* ((bytes (glb::%slurp file)) (mesh (mesh:named (rig:rig-kind (first (rig:rigs)))))
         (verts (mesh:verts mesh)) (indices (mesh:indices mesh))
         (base 0) (cursor 0) (part 0) (remapped 0) (prims (glb:model-prims model)))
    (multiple-value-bind (doc bin) (glb::%chunks bytes)
      (let* ((nodes (glb::%get doc "skins" 0 "joints"))
             (map (map 'vector (lambda (n) (glb:joint-of model (glb::%get doc "nodes" n "name"))) nodes)))
        (loop for m across (field doc "meshes") do
          (loop for raw across (field m "primitives") for prim = (nth part prims)
                for js = (glb::%accessor doc bytes bin (glb::%get raw "attributes" "JOINTS_0"))
                for ix = (glb::%accessor doc bytes bin (field raw "indices")) do
            (dotimes (i (glb:prim-count prim))
              (let ((at (* 48 (+ base i))))
                (assert (= part (glb::%f32 verts (+ at 44))))
                (dotimes (j 4)
                  (let* ((old (aref js (+ (* 4 i) j))) (new (aref map old)))
                    (assert (= new (glb::%f32 verts (+ at 12 (* j 4)))))
                    (unless (= old new) (incf remapped))))))
            (loop for index across ix do (assert (= (+ base index) (aref indices cursor))) (incf cursor))
            (incf base (glb:prim-count prim)) (incf part)))))
    (assert (= cursor (length indices)))
    (assert (= base (mesh:vertices mesh)))
    (when (equal (pathname-name file) "reordered") (assert (plusp remapped)))
    (let ((materials (length (remove-duplicates prims :key #'glb:prim-material :test #'equal))))
      (assert (> part materials))
      (record :packed :name (file-namestring file) :parts part :materials materials
              :vertices base :indices cursor :remapped-slots remapped))))

(defun displayed-hit (g u v)
  "Test the existing triangle routines against the retained frame instead of the live world."
  (let ((model (rig:rig-model (first (rig:rigs)))) (best 400d0) (hit nil))
    (loop for a in (rig:figures (s:live-world g)) for frame in (palettes g) do
      (loop for prim in (glb:model-prims model) for i from 0
            for p = (pick::project-primitive prim frame a (s:camera g) u v)
            for d = (pick::triangle-depth (glb:prim-indices prim) p best)
            when (< d best) do (setf best d hit (list (actor-path a) i))))
    hit))

(defun pixels (image w h)
  "Pick one interior pixel per visible actor/part. Avoid antialiasing and silhouettes."
  (let ((found (make-hash-table :test #'equal)))
    (flet ((id (x y)
             (let* ((i (* 4 (+ x (* w y)))) (r (aref image i)) (g (aref image (+ 1 i))))
               (when (and (= 255 (aref image (+ i 2))) (or (= g 0) (= g 255))
                          (<= 1 r (length (field (rig-info) "parts"))))
                 (list (if (zerop g) "left" "right") (1- r))))))
      (loop for y from 2 below (- h 2) do
        (loop for x from 2 below (- w 2) for key = (id x y)
              when (and key (not (gethash key found))
                        (loop for i from -2 to 2 always
                          (loop for j from -2 to 2 always (equal key (id (+ x i) (+ y j))))))
                do (setf (gethash key found) (list x y)))))
    (loop for key being the hash-keys in found using (hash-value xy)
          collect (cons key xy))))

(defun test-pixels (g samples file)
  (let ((retained 0) (live 0) (report nil) (remaining (copy-list samples)))
    (measure :live-pick
      (lambda ()
        (destructuring-bind (expected x y) (pop remaining)
          (let* ((u (* 2.6 (- (/ (+ x .5) 1280) .5)))
                 (v (* 2.6 (/ (- 399.5 y) 1280)))
                 (result (pick:pick-figure g (object "u" u "v" v "limit" 400)))
                 (actual (list (field result "path") (field result "part"))))
            (when (equal expected actual) (incf live))
            (push (list expected x y u v actual) report))))
      (length samples))
    (with-open-file (s (path (format nil "~A-picks.sexp" (pathname-name file)))
                       :direction :output :if-exists :error)
      (loop for (expected x y u v actual) in (reverse report) for from-frame = (displayed-hit g u v) do
        (when (equal expected from-frame) (incf retained))
        (format s "~S~%" (list x y :gpu expected :latest actual :displayed from-frame))))
    (record :picking :rig (file-namestring file) :samples (length samples)
            :matched-latest live :matched-displayed retained)
    (assert (= retained (length samples)))))

(defun capture (g file)
  (let ((shot (path (format nil "~A-parts.png" (pathname-name file)))))
    (loop repeat 24 do (sleep .4)
          (multiple-value-bind (img w h) (lisp-graphics/gl/png:png-octets-of (browser:shoot shot))
            (assert (and (= 1280 w) (= 800 h)))
            (let ((samples (pixels img w h)))
              (when (and (> (length samples) 10)
                         (every (lambda (name) (find name samples :test #'equal :key #'caar))
                                '("left" "right")))
                (return (test-pixels g samples file)))))
          finally (error "No figure IDs in ~A. ~S" shot (browser:said)))))

(defun check (file clip)
  (let* ((world (two-figures (load-rig file) clip)) (frames (midpoint world))
         (port (parse-integer (or (uiop:getenv "A01_PORT") "8498")))
         (debug (1+ port)))
    (setf lisp-graphics/build/client:*root* (path "scene-client/"))
    (unless (probe-file (path "scene-client/static/client.js"))
      (lisp-graphics/build/jscl:compile-client))
    (serve:start 'id-game :name "Studio A01" :port port :world world :playing nil :palettes frames)
    (unwind-protect
         (progn
           (verify-buffer file (rig:rig-model (first (rig:rigs))))
           (browser::launch (format nil "http://127.0.0.1:~D/" port) debug)
           (browser::connect (browser::page-socket debug))
           (browser::ask "Runtime.enable")
           (browser::ask "Emulation.setDeviceMetricsOverride"
                         (object "width" 1280 "height" 800 "deviceScaleFactor" 1
                                 "mobile" (com.inuoe.jzon:parse "false")))
           (capture (serve:current) file))
      (unwind-protect (browser:close-page debug) (serve:stop)))))

(destructuring-bind (name clip) (uiop:command-line-arguments)
  (record :presentation :name name :clip clip :phases '(.29 .43) :step (/ 1.0 30) :blend .5)
  (check (path name) clip))
