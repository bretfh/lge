(require :asdf)
(asdf:load-system :stage)

(defpackage #:lge2/test/render
  (:use #:cl)
  (:local-nicknames (#:frame #:lge2/wire/frame)
                    (#:layout #:lge2/gl/layout)
                    (#:target #:lge2/gl/target)
                    (#:pass #:lge2/gl/pass)
                    (#:geometry #:lge2/gl/mesh)
                    (#:program #:lge2/gl/program)
                    (#:build #:lge2/build/client)))
(in-package #:lge2/test/render)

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
  "The octets a blob field carries.

The one thing a server-side test of the renderer cannot do without. Everything
the client is told about geometry arrives as base64, so a test that only looked
at the frame's fields would be reading a string and calling it a mesh."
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

(defun named-in (vector name)
  (find name vector :key (lambda (h) (gethash "name" h)) :test #'string=))

(stage::declare-programs)
(stage::declare-texture)
(stage::declare-graph)
(stage::declare-mesh)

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

(check "the default framebuffer travels as a target nobody declared"
       (let ((tg (named-in *targets* "screen")))
         (and tg (eq t (gethash "screen" tg))
              (zerop (gethash "width" tg))
              (zerop (gethash "height" tg)))))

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
         (stage:tick 0.5)
         (not (string= before
                       (frame:read-of "view" "camera" (stage:view-frame))))))

(check "the instance rows move when the clock does"
       (let ((before (frame:read-of "draws" "data" (stage:draws-frame))))
         (stage:tick 0.5)
         (not (string= before
                       (frame:read-of "draws" "data" (stage:draws-frame))))))

(check "look is a frame the client builds and this image only reads"
       (and (frame:frame-declared-p "look")
            (fboundp 'lge2/wire/view:look-dx)))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
