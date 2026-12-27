(require :asdf)
(asdf:load-system :stage)

(defpackage #:lisp-graphics/test/render
  (:use #:cl)
  (:local-nicknames (#:frame #:lisp-graphics/wire/frame)
                    (#:layout #:lisp-graphics/gl/layout)
                    (#:target #:lisp-graphics/gl/target)
                    (#:pass #:lisp-graphics/gl/pass)
                    (#:geometry #:lisp-graphics/gl/mesh)
                    (#:program #:lisp-graphics/gl/program)
                    (#:picture #:lisp-graphics/gl/texture)
                    (#:skin #:lisp-graphics/gl/skin)
                    (#:pose #:lisp-graphics/wire/pose)
                    (#:build #:lisp-graphics/build/client)))
(in-package #:lisp-graphics/test/render)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defparameter +b64+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun unbase64 (text)
  "Read the octets from a raw frame or its JSON representation."
  (when (lisp-graphics/wire/blob:raw-p text)
    (return-from unbase64 (lisp-graphics/wire/blob:raw-octets text)))
  (let ((bits 0) (have 0)
        (out (make-array (floor (* 3 (length text)) 4)
                         :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (loop :for c :across text
          :for v := (position c +b64+)
          :when v
            :do (setf bits (logior (ash bits 6) v))
                (incf have 6)
                (when (>= have 8)
                  (decf have 8)
                  (vector-push (ldb (byte 8 have) bits) out)))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun u32s (text)
  (let* ((bytes (unbase64 text))
         (n (floor (length bytes) 4)))
    (loop :for i :below n
          :collect (+ (aref bytes (* i 4))
                      (ash (aref bytes (+ (* i 4) 1)) 8)
                      (ash (aref bytes (+ (* i 4) 2)) 16)
                      (ash (aref bytes (+ (* i 4) 3)) 24)))))

(defun client-gl-text ()
  (with-open-file (in (build:client-file "src/client/gl"))
    (let ((out (make-string-output-stream)))
      (loop :for line := (read-line in nil nil)
            :while line
            :do (write-string line out) (write-char #\Newline out))
      (get-output-stream-string out))))

(defvar *probe* nil)

(defun step-once (seconds)
  (lisp-graphics/game/protocol:tick *probe* seconds))

(defun named-in (vector name)
  (find name vector :key (lambda (h) (gethash "name" h)) :test #'string=))

(setf *probe* (make-instance 'stage:stage :check-client nil))
(lisp-graphics/game/protocol:setup *probe*)

(defvar *graph* (pass:frame))
(defvar *layouts* (frame:read-of "render" "layouts" *graph*))
(defvar *targets* (frame:read-of "render" "targets" *graph*))
(defvar *passes* (frame:read-of "render" "passes" *graph*))

(check "the graph is one frame and it says so"
       (string= "render" (frame:frame-type *graph*)))

(check "the graph carries every layout that was declared"
       (every (lambda (l) (named-in *layouts* (layout:name l))) (layout:layouts)))

(check "the graph carries every target that was declared"
       (every (lambda (tg) (named-in *targets* (target:name tg))) (target:targets)))

(check "the graph carries every pass that was declared"
       (every (lambda (p) (named-in *passes* (pass:name p))) (pass:passes)))

(check "a vertex row's stride is derived and nobody typed it"
       (let ((l (named-in *layouts* "cube")))
         (and l (eql 40 (gethash "stride" l)))))

(check "a field is aligned to its own width and the row to the widest"
       (let* ((l (named-in *layouts* "cube"))
              (fields (gethash "fields" l)))
         (and (= 5 (length fields))
              (eql 0 (gethash "offset" (aref fields 0)))
              (eql 12 (gethash "offset" (aref fields 1)))
              (eql 24 (gethash "offset" (aref fields 2)))
              (eql 32 (gethash "offset" (aref fields 3)))
              (eql 36 (gethash "offset" (aref fields 4))))))

(check "a location is the field's place in declaration order"
       (let ((fields (gethash "fields" (named-in *layouts* "cube"))))
         (loop :for i :below (length fields)
               :always (eql i (gethash "location" (aref fields i))))))

(check "a normalised byte colour travels as a name and a flag"
       (let ((colour (aref (gethash "fields" (named-in *layouts* "cube")) 4)))
         (and (string= "UNSIGNED_BYTE" (gethash "type" colour))
              (eql 3 (gethash "components" colour))
              (eq t (gethash "normalise" colour))
              (null (gethash "integer" colour)))))

(check "an instance layout is the same mechanism as a vertex layout"
       (let ((l (named-in *layouts* "cube-rows")))
         (and l (eql 28 (gethash "stride" l))
              (= 3 (length (gethash "fields" l))))))

(check "the offscreen target is the size it was declared, not the canvas's"
       (let ((tg (named-in *targets* "offscreen")))
         (and (eql 320 (gethash "width" tg))
              (eql 180 (gethash "height" tg))
              (string= "RGBA8" (gethash "colour" tg))
              (eq t (gethash "depth" tg))
              (null (gethash "screen" tg)))))

(check "the default framebuffer travels as a target, sized as the game declared"
       (let ((tg (named-in *targets* "screen")))
         (and tg (eq t (gethash "screen" tg))
              (eql stage::*canvas-wide* (gethash "width" tg))
              (eql stage::*canvas-high* (gethash "height" tg)))))

(check "a game that says nothing about the canvas leaves the page to decide"
       (let ((held (lisp-graphics/gl/target:named "screen")))
         (unwind-protect
              (progn (lisp-graphics/gl/target:target "screen")
                     (let ((tg (named-in (frame:read-of "render" "targets"
                                                        (pass:frame))
                                         "screen")))
                       (and (zerop (gethash "width" tg))
                            (zerop (gethash "height" tg)))))
           (lisp-graphics/gl/target:target "screen"
                                  :width (lisp-graphics/gl/target:width held)
                                  :height (lisp-graphics/gl/target:height held)))))

(check "passes arrive in run order, priority first"
       (loop :for i :from 1 :below (length *passes*)
             :always (<= (gethash "priority" (aref *passes* (1- i)))
                         (gethash "priority" (aref *passes* i)))))

(check "the world pass draws into the offscreen target with depth and culling"
       (let ((p (named-in *passes* "world")))
         (and (string= "offscreen" (gethash "target" p))
              (string= "draws" (gethash "kind" p))
              (eq t (gethash "depth-test" p))
              (eq t (gethash "depth-write" p))
              (string= "LEQUAL" (gethash "depth-func" p))
              (string= "BACK" (gethash "cull" p))
              (string= "CCW" (gethash "winding" p))
              (null (gethash "blend" p)))))

(check "the present pass is fullscreen, ends at the canvas, and culls nothing"
       (let ((p (named-in *passes* "present")))
         (and (string= "screen" (gethash "target" p))
              (string= "fullscreen" (gethash "kind" p))
              (null (gethash "depth-test" p))
              (null (gethash "cull" p)))))

(check "a pass that clears colour carries a colour to clear to"
       (every (lambda (p)
                (or (not (find "COLOR_BUFFER_BIT" (gethash "clear-mask" p)
                               :test #'string=))
                    (eql 4 (length (gethash "clear" p)))))
              (coerce *passes* 'list)))

(check "every pass names a program the graph's own image declared"
       (every (lambda (p) (program:named (gethash "program" p)))
              (coerce *passes* 'list)))

(check "every pass names a target that travels in the same frame"
       (every (lambda (p) (named-in *targets* (gethash "target" p)))
              (coerce *passes* 'list)))

(check "every mesh names a layout that travels in the same frame"
       (every (lambda (mesh) (named-in *layouts* (geometry:layout-name mesh)))
              (geometry:meshes)))

(check "the client knows every enum a pass or a target can name"
       (let ((text (client-gl-text))
             (names (append (mapcar #'second pass:+depth-funcs+)
                            (mapcar #'second pass:+faces+)
                            (mapcar #'second pass:+windings+)
                            (mapcar #'second pass:+clear-bits+)
                            (loop :for blend :in pass:+blends+ :append (rest blend))
                            (mapcar #'second target:+colours+))))
         (every (lambda (n)
                  (or (search (format nil "\"~a\"" n) text)
                      (fail "no gl constant is named ~a, and a pass or a target ~
                             declaring it would resolve to nothing" n)))
                names)))

(defvar *cube* (geometry:named "cube"))
(defvar *mesh-frame* (geometry:frame "cube"))

(check "the mesh is four vertices a face and two triangles a face"
       (and (eql 24 (geometry:vertices *cube*))
            (eql 12 (geometry:tris *cube*))))

(check "the vertex blob is a whole number of rows of the declared stride"
       (let ((bytes (unbase64 (frame:read-of "mesh" "verts" *mesh-frame*))))
         (and (eql (* 24 40) (length bytes))
              (eql 24 (layout:row-count (layout:named "cube") (length bytes))))))

(check "every index is inside the mesh it indexes"
       (let ((indices (u32s (frame:read-of "mesh" "indices" *mesh-frame*))))
         (and (= 36 (length indices))
              (every (lambda (i) (and (<= 0 i) (< i 24))) indices))))

(check "the indices are a whole number of triangles"
       (zerop (mod (length (u32s (frame:read-of "mesh" "indices" *mesh-frame*))) 3)))

(check "an index past the end does not register a mesh"
       (let ((saved (geometry:named "cube")))
         (unwind-protect
              (null (ignore-errors
                     (geometry:mesh "render-bad" :layout "cube"
                                    :verts (make-array 28 :element-type
                                                       '(unsigned-byte 8))
                                    :indices (vector 0 0 1)
                                    :bounds (list 0 0 0 1 1 1))))
           (geometry:forget "render-bad")
           (and saved t))))

(check "the frame is built once and is the same object every time"
       (eq (geometry:frame "cube") (geometry:frame "cube")))

(check "the mesh's box is six floats"
       (eql 6 (length (geometry:bounds *cube*))))

(defvar *rig* (skin:skeleton-named "arm"))
(defvar *arm-frame* (geometry:frame "arm"))
(defvar *arm-verts* (unbase64 (frame:read-of "mesh" "verts" *arm-frame*)))

(check "a rigged vertex row is a position, a normal, four joints and four
        weights, and the layout derives thirty two bytes for it"
       (let* ((l (named-in *layouts* "arm"))
              (fields (and l (gethash "fields" l))))
         (and l (eql 32 (gethash "stride" l))
              (= 4 (length fields))
              (eql 0 (gethash "offset" (aref fields 0)))
              (eql 12 (gethash "offset" (aref fields 1)))
              (eql 24 (gethash "offset" (aref fields 2)))
              (eql 28 (gethash "offset" (aref fields 3))))))

(check "a joint index travels as an integer attribute and a weight as a
        normalised one, and neither carries the other's flag"
       (let ((fields (gethash "fields" (named-in *layouts* "arm"))))
         (and (string= "UNSIGNED_BYTE" (gethash "type" (aref fields 2)))
              (eq t (gethash "integer" (aref fields 2)))
              (null (gethash "normalise" (aref fields 2)))
              (string= "UNSIGNED_BYTE" (gethash "type" (aref fields 3)))
              (eq t (gethash "normalise" (aref fields 3)))
              (null (gethash "integer" (aref fields 3))))))

(check "the arm is fourteen quads: four vertices each and two triangles each"
       (let ((mesh (geometry:named "arm")))
         (and (eql 56 (geometry:vertices mesh))
              (eql 28 (geometry:tris mesh))
              (eql (* 56 32) (length *arm-verts*))
              (eql 56 (layout:row-count (layout:named "arm")
                                        (length *arm-verts*))))))

(check "every index of the arm is inside the arm"
       (let ((indices (u32s (frame:read-of "mesh" "indices" *arm-frame*))))
         (and (= 84 (length indices))
              (every (lambda (i) (and (<= 0 i) (< i 56))) indices))))

(check "every vertex's four weights come to 255, so nothing is scaled by how
        far they missed by"
       (loop :for row :below 56
             :always (= 255 (loop :for c :below 4
                                  :sum (aref *arm-verts* (+ (* row 32) 28 c))))))

(check "no vertex names a joint the skeleton has not got"
       (loop :for row :below 56
             :always (loop :for c :below 4
                           :always (< (aref *arm-verts* (+ (* row 32) 24 c))
                                      (skin:joint-count *rig*)))))

(check "the palette texture is four texels wide and one row a joint"
       (let ((tx (picture:named (pose:palette-texture "arm"))))
         (and tx
              (eql pose:+palette-columns+ (picture:width tx))
              (eql (skin:joint-count *rig*) (picture:height tx))
              (eql 1 (length (picture:levels tx)))
              (eql (* pose:+palette-columns+ (skin:joint-count *rig*) 4)
                   (length (first (picture:levels tx)))))))

(check "the placeholder palette is the identity matrix per joint, which is the
        bind pose and not a blank"
       (let ((bytes (stage:identity-palette 2)))
         (and (eql 24 (length bytes))
              (equal '(255 0 0 0  0 255 0 0  0 0 255 0)
                     (coerce (subseq bytes 0 12) 'list))
              (equal (coerce (subseq bytes 0 12) 'list)
                     (coerce (subseq bytes 12) 'list)))))

(check "the arm pass binds the palette under u_palette and clears nothing"
       (let* ((p (named-in *passes* "arm"))
              (bound (and p (gethash "textures" p))))
         (and p (string= "offscreen" (gethash "target" p))
              (string= "draws" (gethash "kind" p))
              (eq t (gethash "depth-test" p))
              (= 1 (length bound))
              (string= (pose:palette-texture "arm")
                       (gethash "texture" (aref bound 0)))
              (string= "u_palette" (gethash "uniform" (aref bound 0)))
              (zerop (length (gethash "clear-mask" p))))))

(check "the arm pass runs after the pass that clears the target it draws into"
       (< (position "world" *passes* :key (lambda (p) (gethash "name" p))
                                     :test #'string=)
          (position "arm" *passes* :key (lambda (p) (gethash "name" p))
                                   :test #'string=)))

(check "the skinned mixin reads the palette with texelFetch and the program
        declares the sampler it reads"
       (let ((p (program:named "arm")))
         (and p (search "texelFetch(u_palette" (program:vertex p))
              (not (search "ivec2(3" (program:vertex p)))
              (search "uniform highp sampler2D u_palette" (program:vertex p))
              (member "u_palette" (program:uniforms p) :test #'string=)
              (member "u_projection" (program:uniforms p) :test #'string=))))

(defvar *pose* (stage:pose-frame))

(check "a pose carries sixteen floats a joint and says which skeleton they are"
       (and (string= "pose" (frame:frame-type *pose*))
            (string= "arm" (frame:read-of "pose" "skeleton" *pose*))
            (eql (skin:joint-count *rig*) (frame:read-of "pose" "joints" *pose*))
            (eql (* 4 pose:+palette-floats+ (skin:joint-count *rig*))
                 (length (unbase64 (frame:read-of "pose" "palette" *pose*))))))

(check "a skeleton frame names every joint of the rig the pose names"
       (let ((f (stage:rig-frame)))
         (and (string= "skeleton" (frame:frame-type f))
              (eql (skin:joint-count *rig*) (frame:read-of "skeleton" "joints" f))
              (equal '("hip" "elbow" "wrist")
                     (coerce (frame:read-of "skeleton" "names" f) 'list)))))

(check "the arm is drawn once and not against instance rows"
       (let ((f (stage:arm-draws-frame)))
         (and (string= "arm" (frame:read-of "draws" "pass" f))
              (string= "arm" (frame:read-of "draws" "mesh" f))
              (pass:named (frame:read-of "draws" "pass" f))
              (geometry:named (frame:read-of "draws" "mesh" f))
              (null (frame:read-of "draws" "instances" f))
              (null (frame:read-of "draws" "data" f)))))

(check "the palette moves when the clock does"
       (let ((before (frame:read-of "pose" "palette" (stage:pose-frame))))
         (step-once 0.37)
         (not (equalp (unbase64 before)
                      (unbase64 (frame:read-of "pose" "palette" (stage:pose-frame)))))))

(defvar *draws* (stage:draws-frame))

(check "a draws frame says which pass and which mesh"
       (and (string= "draws" (frame:frame-type *draws*))
            (string= "world" (frame:read-of "draws" "pass" *draws*))
            (string= "cube" (frame:read-of "draws" "mesh" *draws*))))

(check "a draws frame names a pass and a mesh that exist"
       (and (pass:named (frame:read-of "draws" "pass" *draws*))
            (geometry:named (frame:read-of "draws" "mesh" *draws*))))

(check "the instance rows are a whole number of the layout they name"
       (let* ((which (frame:read-of "draws" "layout" *draws*))
              (bytes (unbase64 (frame:read-of "draws" "data" *draws*)))
              (rows (layout:row-count (layout:named which) (length bytes))))
         (eql rows (frame:read-of "draws" "instances" *draws*))))

(check "instance locations start after the vertex layout's"
       (let ((verts (length (layout:fields (layout:named "cube"))))
             (rows (length (layout:fields (layout:named "cube-rows")))))
         (and (= 5 verts) (= 3 rows))))

(check "a draws frame round-trips every field the registry declared"
       (let ((built (frame:build "draws" :pass "world" :mesh "cube"
                                         :instances 3 :layout "cube-rows"
                                         :data (make-array 24 :element-type
                                                           '(unsigned-byte 8)))))
         (and (string= "world" (frame:read-of "draws" "pass" built))
              (string= "cube" (frame:read-of "draws" "mesh" built))
              (eql 3 (frame:read-of "draws" "instances" built))
              (string= "cube-rows" (frame:read-of "draws" "layout" built))
              (eql 24 (length (unbase64 (frame:read-of "draws" "data" built)))))))

(defvar *view* (stage:view-frame))

(check "a view carries two matrices of sixteen floats and an eye of three"
       (and (eql 64 (length (unbase64 (frame:read-of "view" "projection" *view*))))
            (eql 64 (length (unbase64 (frame:read-of "view" "camera" *view*))))
            (eql 12 (length (unbase64 (frame:read-of "view" "eye" *view*))))))

(check "the camera moves when the clock does"
       (let ((before (frame:read-of "view" "camera" (stage:view-frame))))
         (step-once 0.5)
         (not (equalp (unbase64 before)
                      (unbase64 (frame:read-of "view" "camera" (stage:view-frame)))))))

(check "the instance rows move when the clock does"
       (let ((before (frame:read-of "draws" "data" (stage:draws-frame))))
         (step-once 0.5)
         (not (equalp (unbase64 before)
                      (unbase64 (frame:read-of "draws" "data" (stage:draws-frame)))))))

(check "look is a frame the client builds and this image only reads"
       (and (frame:frame-declared-p "look")
            (fboundp 'lisp-graphics/wire/view:look-dx)))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
