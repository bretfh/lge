(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/pose
  (:use #:cl)
  (:local-nicknames (#:blob #:lisp-graphics/wire/blob)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:build #:lisp-graphics/build/client)
                    (#:picture #:lisp-graphics/gl/texture)
                    (#:skin #:lisp-graphics/gl/skin)
                    (#:pose #:lisp-graphics/wire/pose)))
(in-package #:lisp-graphics/test/pose)

(defvar *checks* 0)
(defvar *failures* 0)

(defparameter +eps+ 1.0e-5)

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

(defun single-of (bits)
  "The single float whose bit pattern is BITS.

The other half of BLOB:SINGLE-BITS, and it is here rather than there because
nothing in the engine ever needs it: floats only ever go out. A test asking
whether a palette arrives unchanged has to come back the other way, and doing it
by comparing base64 strings would be a test of the encoder and not of the
palette."
  (let ((sign (if (logbitp 31 bits) -1.0 1.0))
        (exponent (ldb (byte 8 23) bits))
        (fraction (ldb (byte 23 0) bits)))
    (if (zerop exponent)
        (* sign (scale-float (float fraction 1.0) -149))
        (* sign (scale-float (float (logior fraction (ash 1 23)) 1.0)
                             (- exponent 150))))))

(defun f32s (payload)
  "The floats a palette field carries, read back off the wire."
  (let* ((bytes (etypecase payload
                  (blob:raw (blob:raw-octets payload))
                  (string (unbase64 payload))))
         (n (floor (length bytes) 4)))
    (loop :for i :below n
          :collect (single-of (+ (aref bytes (* i 4))
                                 (ash (aref bytes (+ (* i 4) 1)) 8)
                                 (ash (aref bytes (+ (* i 4) 2)) 16)
                                 (ash (aref bytes (+ (* i 4) 3)) 24))))))

(defun same (got expect)
  (or (and (= (length got) (length expect))
           (loop :for a :in (coerce got 'list)
                 :for b :in (coerce expect 'list)
                 :always (< (abs (- a (float b 1.0))) +eps+)))
      (progn (format *error-output* "~&      wanted ~s~&      got    ~s~%"
                     (coerce expect 'list) (coerce got 'list))
             nil)))

(defun text-of (file)
  (with-open-file (in file)
    (let ((out (make-string-output-stream)))
      (loop :for line := (read-line in nil nil)
            :while line
            :do (write-string line out) (write-char #\Newline out))
      (get-output-stream-string out))))

(defparameter +identity+
  '(1 0 0 0  0 1 0 0  0 0 1 0  0 0 0 1))

(defun %move (x y z)
  "The matrix that moves a point by X Y Z, column-major, as a list."
  (list 1 0 0 0  0 1 0 0  0 0 1 0  x y z 1))

(skin:defskeleton "pose-two"
  :joints #("root" "tip")
  :parents #(-1 0)
  :inverses (vector (coerce +identity+ 'vector)
                    (coerce +identity+ 'vector)))

(skin:defclip "pose-still"
  :skeleton "pose-two"
  :duration 1.0
  :joints (list (list 0 :translate (list (list 0.0 2.0 3.0 4.0)))
                (list 1 :translate (list (list 0.0 1.0 0.0 0.0)))))

(skin:defskeleton "pose-five"
  :joints #("a" "b" "c" "d" "e")
  :parents #(-1 0 1 2 3)
  :inverses (coerce (loop :repeat 5 :collect (coerce +identity+ 'vector))
                    'vector))

(skin:defclip "pose-five-still"
  :skeleton "pose-five" :duration 1.0 :joints '())

(defvar *still* (skin:clip-named "pose-still"))
(defvar *frame* (skin:frame *still* 0.0))
(defvar *known* (append (%move 2 3 4) (%move 3 3 4))
  "The palette of POSE-STILL worked out by hand. The root stands at (2 3 4) and
the tip a metre along X from it, and both inverse binds are the identity, so
each joint's palette entry is its own world matrix and nothing else.")

(check "a pose frame is a pose and names its skeleton and its clip"
       (and (string= "pose" (frame:frame-type *frame*))
            (string= "pose-two" (gethash "skeleton" *frame*))
            (string= "pose-still" (gethash "clip" *frame*))
            (eql 2 (gethash "joints" *frame*))))

(defun packed-list (floats joints)
  (coerce (pose:pack-palette (map '(simple-array single-float (*))
                                  (lambda (x) (float x 1.0)) floats)
                             joints)
          'list))

(check "a palette of known matrices comes back off the wire as its three rows a joint"
       (same (f32s (gethash "palette" *frame*)) (packed-list *known* 2)))

(check "and it is the palette the clip actually computed"
       (same (f32s (gethash "palette" *frame*))
             (packed-list (skin:palette *still* 0.0) 2)))

(check "binary batches carry packed float octets"
       (and (eq :f32-blob (cdr (assoc "palette" (frame:frame-fields "pose")
                                      :test #'string=)))
            (blob:raw-p (gethash "palette" *frame*))))

(check "standalone JSON preserves the same palette as a base64 string"
       (let* ((text (com.inuoe.jzon:stringify *frame*))
              (field (gethash "palette" (com.inuoe.jzon:parse text))))
         (and (stringp field)
              (string= field (blob:f32-blob (pose:pack-palette (skin:palette *still* 0.0) 2)))
              (same (f32s field) (packed-list *known* 2)))))

(check "a palette is four octets a float and twelve floats a joint"
       (eql (* 4 pose:+palette-floats+ 2)
            (length (blob:raw-octets (gethash "palette" *frame*)))))

(check "the wire carries the three rows of what the skinning layer composes in sixteen"
       (and (eql 16 skin:+matrix-floats+)
            (eql 12 pose:+palette-floats+)
            (equal (packed-list +identity+ 1)
                   '(1.0 0.0 0.0 0.0  0.0 1.0 0.0 0.0  0.0 0.0 1.0 0.0))
            (equal (packed-list (%move 2 3 4) 1)
                   '(1.0 0.0 0.0 2.0  0.0 1.0 0.0 3.0  0.0 0.0 1.0 4.0))))

(check "an affine matrix is exactly three RGBA texels, which is what makes the
        palette a texture of this width at all"
       (eql pose:+palette-floats+ (* 4 pose:+palette-columns+)))

(defun palette-octets (joints)
  "How many RGBA8 octets a placeholder palette of JOINTS joints is, asked of the
texture layer rather than worked out here."
  (picture:level-bytes pose:+palette-columns+ joints 1 :rgba8 0))

(check "the palette texture is one row a joint, and its size follows the joint
        count and nothing else"
       (every (lambda (joints)
                (and (eql (* 4 pose:+palette-floats+ joints)
                          (* 4 (palette-octets joints)))
                     (eql (* pose:+palette-columns+ joints 4)
                          (palette-octets joints))))
              '(1 2 3 5 17 64)))

(check "a five joint rig's palette is five rows and a two joint rig's is two"
       (let ((five (skin:palette (skin:clip-named "pose-five-still") 0.0))
             (two (skin:palette *still* 0.0)))
         (and (eql (* skin:+matrix-floats+ 5) (length five))
              (eql (* skin:+matrix-floats+ 2) (length two))
              (eql (* pose:+palette-floats+ 5) (length (pose:pack-palette five 5)))
              (eql (* pose:+palette-floats+ 2) (length (pose:pack-palette two 2)))
              (eql 5 (floor (length (pose:pack-palette five 5)) pose:+palette-floats+))
              (eql 2 (floor (length (pose:pack-palette two 2)) pose:+palette-floats+)))))

(check "a declared placeholder of that shape is a texture the engine accepts"
       (let ((name (pose:palette-texture "pose-five")))
         (unwind-protect
              (progn
                (picture:texture name :width pose:+palette-columns+ :height 5
                                      :texel :rgba8 :min-filter :nearest
                                      :mag-filter :nearest
                                      :wrap-s :clamp-to-edge
                                      :wrap-t :clamp-to-edge
                                      :levels (list (make-array
                                                     (palette-octets 5)
                                                     :element-type
                                                     '(unsigned-byte 8))))
                (let ((tx (picture:named name)))
                  (and (eql pose:+palette-columns+ (picture:width tx))
                       (eql 5 (picture:height tx)))))
           (picture:forget name))))

(check "a placeholder whose height is not the joint count does not register"
       (let ((name (pose:palette-texture "pose-short")))
         (unwind-protect
              (null (ignore-errors
                     (picture:texture name :width pose:+palette-columns+
                                           :height 5 :texel :rgba8
                                           :min-filter :nearest
                                           :mag-filter :nearest
                                           :levels (list (make-array
                                                          (palette-octets 2)
                                                          :element-type
                                                          '(unsigned-byte 8))))))
           (picture:forget name))))

(check "a palette is held under a name derived from its skeleton and not a
        name anybody typed"
       (and (string= (pose:palette-texture "arm") (pose:palette-texture "arm"))
            (not (string= (pose:palette-texture "arm")
                          (pose:palette-texture "leg")))
            (search "arm" (pose:palette-texture "arm"))))

(check "a pose naming a skeleton the client does not hold is refused"
       (eq :unknown-skeleton
           (pose:pose-fault nil 3 (* pose:+palette-floats+ 3))))

(check "a pose whose joint count disagrees with the skeleton is refused"
       (eq :joint-count
           (pose:pose-fault 2 3 (* pose:+palette-floats+ 3))))

(check "a palette that is not a whole number of matrices is refused"
       (and (eq :palette-length (pose:pose-fault 3 3 47))
            (eq :palette-length (pose:pose-fault 3 3 0))
            (eq :palette-length
                (pose:pose-fault 3 3 (* pose:+palette-floats+ 2)))))

(check "a pose that agrees with its skeleton is not refused"
       (every (lambda (joints)
                (null (pose:pose-fault joints joints
                                       (* pose:+palette-floats+ joints))))
              '(1 2 3 5 17 64)))

(check "the refusal is one rule and not one rule per image"
       (let ((client (text-of (build:client-file "src/client/skin"))))
         (and (search "pose-fault" client)
              (search "#:pose-fault" client))))

(defun times (needle text)
  "How many times NEEDLE occurs in TEXT."
  (loop :with n := 0 :with at := 0
        :for found := (search needle text :start2 at)
        :while found
        :do (incf n) (setf at (+ found (length needle)))
        :finally (return n)))

(check "nothing reaches the card until the refusal has been asked about, and
        there is no second way in that skips the asking"
       (let* ((client (text-of (build:client-file "src/client/skin")))
              (accept (subseq client (search "(defun accept-pose" client)))
              (asked (search "(pose-fault" accept))
              (branch (search "(if fault" accept))
              (fresh (search "(%fresh" accept))
              (refill (search "(%refill" accept)))
         (and asked branch fresh refill
              (< asked branch) (< branch fresh) (< branch refill)
              (= 2 (times "%fresh" client))
              (= 2 (times "%refill " client)))))

(check "the client is built with a skinning layer at all, and after the
        texture layer it borrows its registry from"
       (let ((files build:*client-files*))
         (and (member "src/client/skin" files :test #'string=)
              (< (position "src/client/texture" files :test #'string=)
                 (position "src/client/skin" files :test #'string=))
              (< (position "src/client/skin" files :test #'string=)
                 (position "src/client/run" files :test #'string=)))))

(check "the page registers a handler for both frames, which is the whole point"
       (let ((run (text-of (build:client-file "src/client/run"))))
         (and (search "(on \"pose\"" run)
              (search "(on \"skeleton\"" run)
              (search "accept-pose" run)
              (search "accept-skeleton" run))))

(check "both frames are in the schema and counted by its hash"
       (and (frame:frame-declared-p "pose")
            (frame:frame-declared-p "skeleton")
            (search "pose:" (frame:schema-line
                             "pose" (frame:frame-fields "pose")))))

(check "a skeleton frame carries the joint count a pose is checked against"
       (let ((f (skin:skeleton-frame (skin:skeleton-named "pose-five"))))
         (and (string= "skeleton" (frame:frame-type f))
              (eql 5 (gethash "joints" f))
              (eql 5 (length (gethash "names" f))))))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
