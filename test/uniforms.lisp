(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/uniforms
  (:use #:cl)
  (:local-nicknames (#:frame #:lisp-graphics/wire/frame)
                    (#:blob #:lisp-graphics/wire/blob)
                    (#:wire #:lisp-graphics/wire/uniforms)
                    (#:uniform #:lisp-graphics/gl/uniform)
                    (#:program #:lisp-graphics/gl/program)
                    (#:shader #:lisp-graphics/gl/shader)))
(in-package #:lisp-graphics/test/uniforms)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun occurrences (needle text)
  (loop :with n := 0
        :with at := 0
        :for found := (search needle text :start2 at)
        :while found
        :do (incf n) (setf at (+ found (length needle)))
        :finally (return n)))

(shader:define-shader-entity lit () ())
(shader:define-class-shader (lit :fragment)
  "vec3 light(vec3 c) { return c * 2.0; }")

(shader:define-shader-entity fogged ()
  ((fog-colour :initform (vector 0.4 0.45 0.5) :accessor fog-colour
               :uniform :vec3)
   (fog-near :initform 4.0 :accessor fog-near :uniform :float)))
(shader:define-class-shader (fogged :fragment 10)
  "vec3 fog(vec3 c) { return mix(c, u_fog_colour, u_fog_near); }")

(shader:define-shader-entity world (lit fogged)
  ((tint :initform (vector 1 2 3 4) :accessor tint :uniform :ivec4)
   (atlas :initform 0 :accessor atlas :uniform :sampler-2d-array)
   (spelled :initform 7.0 :accessor spelled :uniform :float
            :uniform-name "u_written_out")
   (kernel :initform (vector 0.0 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)
           :accessor kernel :uniform :float :uniform-count 9)
   (bones :initform (vector (make-array 16 :initial-element 0.0)
                            (make-array 16 :initial-element 1.0))
          :accessor bones :uniform :mat4 :uniform-count 2)))
(shader:define-class-shader (world :fragment 100)
  "void main() { frag = vec4(fog(light(vec3(1.0))), 1.0); }")

(defun fragment-of (name)
  (shader:effective-source name :fragment))

(check "a slot declaring a type generates its declaration"
       (search "uniform vec3 u_fog_colour;" (fragment-of 'world)))

(check "a generated declaration appears exactly once"
       (and (= 1 (occurrences "uniform vec3 u_fog_colour;" (fragment-of 'world)))
            (= 1 (occurrences "uniform float u_fog_near;" (fragment-of 'world)))))

(check "a mixin's uniform is declared before the class that uses it"
       (let ((text (fragment-of 'world)))
         (< (search "uniform vec3 u_fog_colour;" text)
            (search "vec3 light" text))))

(check "a class with no shader of that type still answers nothing"
       (null (shader:effective-source 'world :vertex)))

(check "the name is derived from the slot name"
       (string= "u_fog_colour" (uniform:derived-name 'fog-colour)))

(check "a string overrides the derived name"
       (let ((text (fragment-of 'world)))
         (and (search "uniform float u_written_out;" text)
              (null (search "u_spelled" text)))))

(check "an array declares its count and resolves to its elements"
       (let ((text (fragment-of 'world)))
         (and (search "uniform float u_kernel[9];" text)
              (search "uniform mat4 u_bones[2];" text))))

(check "an array's element names are the ones program:array-uniforms makes"
       (let ((names (shader:uniform-names 'world)))
         (and (every (lambda (n) (member n names :test #'string=))
                     (program:array-uniforms "u_kernel" 9))
              (equal (program:array-uniforms "u_bones" 2)
                     (list "u_bones[0]" "u_bones[1]")))))

;;; AND THE ARRAY'S OWN NAME IS DECLARED TOO, which is the whole of why no array
;;; uniform ever reached a shader. This check asserted the opposite -- that
;;; u_kernel was NOT among the names -- and that assertion was the bug written
;;; down as a requirement.

(check "an array also declares its own name, which is what a row carries"
       (let ((names (shader:uniform-names 'world)))
         (and (member "u_kernel" names :test #'string=)
              (member "u_bones" names :test #'string=))))

;;; THE INVARIANT NOTHING WAS CHECKING, and the one that would have caught it:
;;; a client caches a location for every DECLARED name and then looks one up by
;;; the name it finds on a ROW. If a row can name something the declaration did
;;; not, LISP-GRAPHICS/CLIENT/GL:%WHERE answers NIL and %WRITE drops the write in
;;; silence -- no error, no console line, the uniform simply never arrives.

(check "every name a uniforms row carries has a location declared for it"
       (let* ((names (shader:uniform-names 'world))
              (frame (shader:uniform-rows-frame "world" (make-instance 'world)))
              (rows (frame:read-of "rows" "names" frame))
              (missing '()))
         (dotimes (i (length rows))
           (let ((n (gethash "name" (aref rows i))))
             (unless (member n names :test #'string=) (push n missing))))
         (when missing (fail "rows with no declared location: ~{~a~^ ~}" missing))
         (null missing)))

(shader:define-shader-entity turning ()
  ((angle :initform 1.5 :uniform :float :uniform-rate speed)
   (speed :initform 0.25)
   (drift :initform '(1.0 2.0 3.0) :uniform :vec3 :uniform-rate wind)
   (wind :initform '(0.1 0.2 0.3))
   (fixed :initform 7.0 :uniform :float)))
(shader:define-class-shader (turning :fragment) "void main() {}")

;;; A UNIFORM WITH A RATE GOES OUT WITH ITS SPEED BEHIND IT, and the row says
;;; where; the page adds speed times seconds on its own clock. What is checked
;;; is the shape the page reads: the rate's offset is an element index into the
;;; same floats, right after the value, and a row without one has no field.

(check "a rate rides in the floats right after its value, and the row says where"
       (let* ((frame (shader:uniforms-frame "world" (make-instance 'turning)))
              (rows (frame:read-of "rows" "names"
                                   (shader:uniform-rows-frame
                                    "world" (make-instance 'turning))))
              (floats (frame:read-of "uniforms" "floats" frame))
              (by (lambda (name)
                    (find name (coerce rows 'list)
                          :key (lambda (r) (gethash "name" r)) :test #'string=)))
              (angle (funcall by "u_angle"))
              (drift (funcall by "u_drift"))
              (fixed (funcall by "u_fixed")))
         (and angle drift fixed
              (= (gethash "offset" angle) 0)
              (= (gethash "rate" angle) 1)
              (= (gethash "offset" drift) 2)
              (= (gethash "rate" drift) 5)
              (= (gethash "offset" fixed) 8)
              (null (nth-value 1 (gethash "rate" fixed)))
              (string= (blob:raw-base64 floats)
                       (blob:f32-blob #(1.5 0.25 1.0 2.0 3.0 0.1 0.2 0.3 7.0))))))

(check "a rate declares nothing of its own in the GLSL"
       (let ((names (shader:uniform-names 'turning)))
         (and (member "u_angle" names :test #'string=)
              (not (member "u_speed" names :test #'string=)))))

(check "a rate on an integer or a matrix does not compile"
       (and (null (ignore-errors
                   (eval '(shader:define-shader-entity bad-rate-int ()
                           ((n :initform 1 :uniform :int :uniform-rate dn)
                            (dn :initform 1))))))
            (null (ignore-errors
                   (eval '(shader:define-shader-entity bad-rate-mat ()
                           ((m :initform nil :uniform :mat3 :uniform-rate dm)
                            (dm :initform nil))))))))

(check "a rate of the wrong shape is refused when the frame is built"
       (null (ignore-errors
              (shader:uniforms-frame
               "world" (let ((o (make-instance 'turning)))
                         (setf (slot-value o 'wind) '(0.1 0.2))
                         o)))))

(check "a type outside the table does not compile"
       (null (ignore-errors
              (eval '(shader:define-shader-entity bad-type ()
                      ((x :initform 0.0 :uniform :quaternion)))))))

(check "a count that is not a count does not compile"
       (null (ignore-errors
              (eval '(shader:define-shader-entity bad-count ()
                      ((x :initform 0.0 :uniform :float :uniform-count 0)))))))

(check "the type table refuses a type nobody listed"
       (and (null (ignore-errors (wire:type-row :quaternion)))
            (wire:type-row :mat3)))

(check "every declared type has a glsl spelling and a component count"
       (every (lambda (row)
                (and (stringp (wire:row-glsl row))
                     (plusp (wire:row-components row))
                     (wire:row-of-glsl (wire:row-glsl row))))
              wire:+types+))

(check "the name reaches the program's declared uniform list"
       (progn
         (shader:entity-program 'world :uniforms '("u_time"))
         (let ((declared (program:uniforms (program:named "world"))))
           (and (member "u_time" declared :test #'string=)
                (member "u_fog_colour" declared :test #'string=)
                (member "u_written_out" declared :test #'string=)
                (member "u_bones[1]" declared :test #'string=)))))

(check "a name given twice is on the list once"
       (progn
         (shader:entity-program 'world :uniforms '("u_fog_near"))
         (let ((declared (program:uniforms (program:named "world"))))
           (= 1 (count "u_fog_near" declared :test #'string=)))))

(check "the version line still goes on exactly once, and first"
       (let ((text (program:fragment (program:named "world"))))
         (and (zerop (search "#version 300 es" text))
              (null (search "#version" text :start2 15)))))

(check "the uniforms frame is declared"
       (frame:frame-declared-p "uniforms"))

(check "the values frame carries the passes and two blobs, and no names"
       (equal (frame:frame-fields "uniforms")
              '(("passes" . :vector)
                ("floats" . :f32-blob) ("ints" . :u32-blob) ("seq" . :int))))

(check "the row table is a frame of its own, under a key of its own"
       (and (frame:frame-declared-p "rows")
            (equal (frame:frame-fields "rows")
                   '(("passes" . :vector) ("names" . :raw)))
            (string= "uniform-rows/world,fog" (wire:rows-key '("world" "fog")))))

(defun packed ()
  (shader:uniform-rows-frame "fog" (make-instance 'world)))

(defun packed-values ()
  (shader:uniforms-frame "fog" (make-instance 'world)))

(check "changing values preserves the immutable row layout but changes the payload"
       (let ((object (make-instance 'world)))
         (multiple-value-bind (before rows) (shader:uniforms-frame '("layout-a" "layout-b") object)
           (setf (fog-near object) 9.0)
           (multiple-value-bind (after new-rows) (shader:uniforms-frame '("layout-a" "layout-b") object)
             (and (eq rows new-rows)
                  (not (equalp (blob:raw-octets (gethash "floats" before))
                               (blob:raw-octets (gethash "floats" after)))))))))

(check "row layouts preserve distinct pass destinations"
       (let ((a (shader:uniform-rows-frame "layout-a" (make-instance 'world)))
             (b (shader:uniform-rows-frame "layout-b" (make-instance 'world))))
         (and (equalp #("layout-a") (gethash "passes" a))
              (equalp #("layout-b") (gethash "passes" b)))))

(check "one object read by several passes is one frame under one joined key"
       (let ((f (shader:uniforms-frame '("world" "fog") (make-instance 'world))))
         (and (equal '("world" "fog") (coerce (gethash "passes" f) 'list))
              (string= "uniforms/world,fog" (wire:uniforms-key '("world" "fog")))
              (string= "world,fog" (wire:uniforms-block '("world" "fog")))
              (equal '("fog") (coerce (gethash "passes" (packed)) 'list)))))

(check "floats and ints land in their own blob"
       (let* ((f (packed))
              (rows (gethash "names" f))
              (by (lambda (name)
                    (find name rows :test #'string=
                                    :key (lambda (r) (gethash "name" r))))))
         (and (string= "vec3" (gethash "type" (funcall by "u_fog_colour")))
              (string= "ivec4" (gethash "type" (funcall by "u_tint")))
              (zerop (gethash "offset" (funcall by "u_fog_colour")))
              (zerop (gethash "offset" (funcall by "u_tint")))
              (= 9 (gethash "count" (funcall by "u_kernel")))
              (= 2 (gethash "count" (funcall by "u_bones"))))))

(check "a sampler is an int and takes no room among the floats"
       (let* ((f (packed))
              (rows (gethash "names" f))
              (atlas (find "u_atlas" rows :test #'string=
                                          :key (lambda (r) (gethash "name" r)))))
         (and atlas
              (string= "sampler2DArray" (gethash "type" atlas))
              (= 4 (gethash "offset" atlas)))))

(check "the float blob is what those floats encode to"
       (let ((f (packed-values)))
         (string= (blob:raw-base64 (gethash "floats" f))
                  (blob:f32-blob (concatenate 'vector
                                              #(0.4 0.45 0.5 4.0 7.0)
                                              #(0.0 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)
                                              (make-array 16 :initial-element 0.0)
                                              (make-array 16 :initial-element 1.0))))))

(check "the int blob is what those ints encode to"
       (string= (gethash "ints" (packed-values)) (blob:u32-blob #(1 2 3 4 0))))

(check "the frame round-trips through the registry"
       (let ((f (packed-values)))
         (and (equal '("fog") (coerce (frame:read-of "uniforms" "passes" f) 'list))
              (equal (gethash "floats" f)
                     (frame:read-of "uniforms" "floats" f)))))

(check "a slot holding the wrong number of numbers is refused"
       (let ((w (make-instance 'world)))
         (setf (fog-colour w) (vector 1.0 2.0))
         (prog1 (null (ignore-errors (shader:uniforms-frame "fog" w)))
           (setf (fog-colour w) (vector 0.4 0.45 0.5)))))

(check "a negative int survives the unsigned blob"
       (let ((w (make-instance 'world)))
         (setf (tint w) (vector -1 0 0 0))
         (prog1 (string= (gethash "ints" (shader:uniforms-frame "fog" w))
                         (blob:u32-blob #(4294967295 0 0 0 0)))
           (setf (tint w) (vector 1 2 3 4)))))

(check "redefining a mixin's slots moves everything under it"
       (let ((heard '()))
         (let ((shader:*on-change* (lambda (n) (push n heard))))
           (eval '(shader:define-shader-entity fogged ()
                   ((fog-colour :initform (vector 0.1 0.2 0.3)
                                :accessor fog-colour :uniform :vec3)
                    (fog-near :initform 4.0 :accessor fog-near :uniform :float)
                    (fog-far :initform 90.0 :accessor fog-far
                             :uniform :float)))))
         (and (member 'fogged heard)
              (search "uniform float u_fog_far;" (fragment-of 'world)))))

(check "the effective list is one object, not one per call"
       (let ((class (find-class 'world)))
         (eq (shader:effective-uniforms class)
             (shader:effective-uniforms class))))

(defun consed (thunk)
  (sb-ext:gc :full t)
  (let ((before (sb-ext:get-bytes-consed)))
    (funcall thunk)
    (- (sb-ext:get-bytes-consed) before)))

(check "reading the effective list ten thousand times conses nothing"
       (let ((class (find-class 'world))
             (sink nil))
         (setf sink (shader:effective-uniforms class))
         (and sink
              (< (consed (lambda ()
                           (dotimes (i 10000)
                             (setf sink (shader:effective-uniforms class)))))
                 4096))))

(check "computing it is what conses, and a read is not a computation"
       (let* ((class (find-class 'world))
              (sink nil)
              (fresh (consed (lambda ()
                               (dotimes (i 10000)
                                 (setf sink (shader:compute-effective-uniforms
                                             class))))))
              (cached (consed (lambda ()
                                (dotimes (i 10000)
                                  (setf sink (shader:effective-uniforms
                                              class)))))))
         (and sink (> fresh (* 1000 (max 1 cached))))))

(check "a frame's worth of writes recomputes nothing at all"
       (let ((calls 0)
             (real (symbol-function 'shader:compute-effective-uniforms))
             (w (make-instance 'world)))
         (setf (symbol-function 'shader:compute-effective-uniforms)
               (lambda (c) (incf calls) (funcall real c)))
         (unwind-protect
              (progn (dotimes (i 60)
                       (shader:uniforms-frame "fog" w)
                       (shader:uniform-names 'world))
                     (zerop calls))
           (setf (symbol-function 'shader:compute-effective-uniforms) real))))

(check "a uniform declared on a class nobody instantiated is already there"
       (progn
         (eval '(shader:define-shader-entity untouched ()
                 ((k :initform 1.0 :uniform :float))))
         (and (shader:effective-uniforms (find-class 'untouched)) t)))

(defun legacy-block (passes)
  (let ((out ""))
    (dolist (pass passes out)
      (setf out (if (string= out "") pass
                    (concatenate 'string out "," pass))))))

(check "block keys preserve order, Unicode and empty-name wire compatibility"
       (loop for names in '(nil ("") ("" "") ("world")
                            ("" "world" "" "fog" "")
                            ("fog" "world") ("灯" "κόσμος" "🌲")
                            ("a,b" "c") ("a" "b,c"))
             always (string= (legacy-block names) (wire:uniforms-block names))))

(check "large shared blocks keep identical keys with bounded allocation"
       (let* ((passes (loop for i below 4000 collect (format nil "world/pass/~d" i)))
              (expected (legacy-block passes))
              (sink nil)
              (bytes (consed (lambda ()
                               (dotimes (i 20)
                                 (setf sink (wire:uniforms-block passes)))))))
         (format t "~&shared block: ~d characters, ~d bytes / 20 builds~%"
                 (length expected) bytes)
         (and (string= expected sink)
              ;; Permit full Unicode storage plus allocator rounding; forbid
              ;; repeated copying proportional to the number of passes.
              (< bytes (+ 65536 (* 20 5 (length expected)))))))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
