(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/texture
  (:use #:cl)
  (:local-nicknames (#:frame #:lisp-graphics/wire/frame)
                    (#:blob #:lisp-graphics/wire/blob)
                    (#:build #:lisp-graphics/build/client)
                    (#:tex #:lisp-graphics/gl/texture)
                    (#:mip #:lisp-graphics/gl/mip)))
(in-package #:lisp-graphics/test/texture)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun root ()
  (asdf:system-source-directory :lisp-graphics))

(defun refused (thunk)
  "Whether THUNK signalled. What every declaration check below is asking."
  (handler-case (progn (funcall thunk) nil)
    (error () t)))

(defun octets (n &optional (fill 0))
  (make-array n :element-type '(unsigned-byte 8) :initial-element fill))

(defun rgba (width height &optional (layers 1) (alpha 255))
  (let ((out (octets (* width height layers 4))))
    (loop :for i :below (* width height layers)
          :do (setf (aref out (+ (* i 4) 3)) alpha))
    out))

(defun chain (width height &optional (layers 1))
  "A full chain of blank levels for WIDTH by HEIGHT by LAYERS, coarsest last."
  (loop :for level :below (tex:full-chain width height)
        :collect (octets (tex:level-bytes width height layers :rgba8 level))))

(check "a chain is counted down to one by one"
       (and (= 1 (tex:full-chain 1 1))
            (= 7 (tex:full-chain 64 64))
            (= 7 (tex:full-chain 64 3))
            (= 11 (tex:full-chain 1024 1024))))

(check "a level halves and stops at one"
       (and (equal '(64 64) (multiple-value-list (tex:level-dimensions 64 64 0)))
            (equal '(8 1) (multiple-value-list (tex:level-dimensions 64 3 3)))
            (equal '(1 1) (multiple-value-list (tex:level-dimensions 64 64 9)))))

(check "float textures retain all four IEEE components with the correct wire type"
       (progn
         (tex:texture "check-float" :width 2 :height 1 :texel :rgba32f
                      :min-filter :nearest :mag-filter :nearest :levels (list (octets 32)))
         (and (= 32 (tex:level-bytes 2 1 1 :rgba32f 0))
              (equal "FLOAT" (tex:texel-element :rgba32f))
              (equal "RGBA32F" (tex:texel-gl :rgba32f)))))

(check "a texture with one level and a plain filter registers"
       (progn (tex:forget "check-flat")
              (tex:deftexture "check-flat"
                :width 4 :height 4 :levels (list (octets 64))
                :min-filter :linear :mag-filter :linear)
              (let ((found (tex:named "check-flat")))
                (and found (= 4 (tex:width found)) (= 1 (tex:layers found))))))

(check "a level whose byte length disagrees with its dimensions is refused"
       (and (refused (lambda ()
                       (tex:texture "check-short"
                                    :width 4 :height 4 :min-filter :nearest
                                    :levels (list (octets 63)))))
            (null (tex:named "check-short"))))

(check "the complaint says how many octets the dimensions demanded"
       (handler-case
           (progn (tex:texture "check-short" :width 4 :height 4
                               :min-filter :nearest :levels (list (octets 63)))
                  nil)
         (error (e) (search "64" (princ-to-string e)))))

(check "a mip chain that stops short is refused"
       (and (refused (lambda ()
                       (tex:texture "check-stub" :width 64 :height 64
                                    :levels (butlast (chain 64 64)))))
            (null (tex:named "check-stub"))))

(check "a chain that reaches one by one registers"
       (progn (tex:forget "check-full")
              (tex:deftexture "check-full"
                :width 64 :height 64 :levels (chain 64 64))
              (= 7 (length (tex:levels (tex:named "check-full"))))))

(check "one level under a mipmap filter is refused"
       (refused (lambda ()
                  (tex:texture "check-lonely" :width 4 :height 4
                               :min-filter :nearest-mipmap-linear
                               :levels (list (octets 64))))))

(check "a filter outside the table is refused"
       (and (refused (lambda ()
                       (tex:texture "check-filter" :width 4 :height 4
                                    :min-filter :bilinear
                                    :levels (list (octets 64)))))
            (null (tex:named "check-filter"))))

(check "a mipmap mode as the magnification filter is refused"
       (refused (lambda ()
                  (tex:texture "check-mag" :width 64 :height 64
                               :mag-filter :linear-mipmap-linear
                               :levels (chain 64 64)))))

(check "a wrap outside the table is refused"
       (and (refused (lambda ()
                       (tex:texture "check-wrap" :width 4 :height 4
                                    :min-filter :nearest :wrap-s :clamp
                                    :levels (list (octets 64)))))
            (null (tex:named "check-wrap"))))

(check "a texel format outside the table is refused"
       (refused (lambda ()
                  (tex:texture "check-texel" :width 4 :height 4
                               :min-filter :nearest :texel :rgba16f
                               :levels (list (octets 64))))))

(check "a plain 2D texture with more than one layer is refused"
       (and (refused (lambda ()
                       (tex:texture "check-2d" :kind :2d :width 4 :height 4
                                    :layers 3 :min-filter :nearest
                                    :levels (list (octets 192)))))
            (null (tex:named "check-2d"))))

(check "an array texture with no layers at all is refused"
       (refused (lambda ()
                  (tex:texture "check-empty" :kind :2d-array :width 4 :height 4
                               :layers 0 :min-filter :nearest
                               :levels (list (octets 0))))))

(check "an array texture's levels are checked against its layer count"
       (progn (tex:forget "check-array")
              (tex:deftexture "check-array"
                :kind :2d-array :width 8 :height 8 :layers 3
                :levels (chain 8 8 3))
              (and (tex:named "check-array")
                   (= 768 (length (first (tex:levels (tex:named "check-array")))))
                   (refused (lambda ()
                              (tex:texture "check-array2" :kind :2d-array
                                           :width 8 :height 8 :layers 3
                                           :min-filter :nearest
                                           :levels (list (octets 256))))))))

(check "a size that is not a size is refused"
       (and (refused (lambda () (tex:texture "check-size" :width 0 :height 4
                                             :min-filter :nearest
                                             :levels (list (octets 0)))))
            (refused (lambda () (tex:texture "check-size" :width 4.0 :height 4
                                             :min-filter :nearest
                                             :levels (list (octets 64)))))))

(check "forgetting a texture drops it"
       (progn (tex:texture "check-gone" :width 4 :height 4 :min-filter :nearest
                           :levels (list (octets 64)))
              (tex:forget "check-gone")
              (null (tex:named "check-gone"))))

(defparameter +cut+ 64
  "The side of the cutout pattern the mip check is measured on.")

(defun stripes (size)
  "A cutout pattern: opaque on every third diagonal, a hole elsewhere.

Thin features on a diagonal, which is what a railing or a glazing bar is and
what a box filter destroys. Deterministic, so the numbers below are the numbers
every run gets."
  (let ((out (octets (* size size 4))))
    (dotimes (y size out)
      (dotimes (x size)
        (let ((at (* 4 (+ (* y size) x)))
              (solid (zerop (mod (+ x y) 3))))
          (setf (aref out at) 200
                (aref out (+ at 1)) 200
                (aref out (+ at 2)) 200
                (aref out (+ at 3)) (if solid 255 0)))))))

(defun box-chain (base size)
  "The same chain a plain box filter gives, which is what generateMipmap does."
  (let ((out (list base))
        (current base)
        (w size)
        (h size))
    (loop :until (and (= 1 w) (= 1 h))
          :do (multiple-value-setq (current w h) (mip:halve current w h 1))
              (push current out))
    (nreverse out)))

(defun coverages (levels size)
  (loop :for bytes :in levels
        :for level :from 0
        :collect (multiple-value-bind (w h) (tex:level-dimensions size size level)
                   (mip:coverage bytes 0 (* w h)))))

(defun drift (covers target)
  (reduce #'+ (mapcar (lambda (c) (abs (- c target))) covers)))

(let* ((base (stripes +cut+))
       (target (mip:coverage base 0 (* +cut+ +cut+)))
       (kept (coverages (mip:mips base +cut+ +cut+) +cut+))
       (boxed (coverages (box-chain base +cut+) +cut+)))
  (format t "~&coverage target ~,4f~%  mips ~{~,4f~^ ~}~%  box  ~{~,4f~^ ~}~%"
          target kept boxed)
  (format t "  total drift from the base: mips ~,4f, box ~,4f~%"
          (drift kept target) (drift boxed target))

  (check "the base of the chain is the base"
         (equalp base (first (mip:mips base +cut+ +cut+))))

  (check "the chain is a full chain, coarsest last"
         (= (tex:full-chain +cut+ +cut+) (length kept)))

  (check "a box filter loses the coverage of a cutout"
         (> (abs (- (second boxed) target)) 0.5))

  (check "the mip helper holds the coverage a box filter loses"
         (< (abs (- (second kept) target)) 0.01))

  (check "the mip helper drifts less than a box filter over the whole chain"
         (< (drift kept target) (* 0.25 (drift boxed target))))

  (check "a chain that holds its coverage is a texture that registers"
         (progn (tex:forget "check-cut")
                (tex:deftexture "check-cut"
                  :width +cut+ :height +cut+ :levels (mip:mips base +cut+ +cut+))
                (and (tex:named "check-cut") t))))

(check "a layer that is entirely solid is left alone"
       (let* ((base (rgba 8 8))
              (levels (mip:mips base 8 8)))
         (every (lambda (bytes)
                  (loop :for i :from 3 :below (length bytes) :by 4
                        :always (= 255 (aref bytes i))))
                levels)))

(check "each layer of an array keeps its own coverage"
       (let* ((size 32)
              (n (* size size))
              (base (octets (* n 2 4))))
         (dotimes (i (* n 2))
           (setf (aref base (+ (* i 4) 3))
                 (if (< i n)
                     255
                     (if (zerop (mod i 3)) 255 0))))
         (let ((levels (mip:mips base size size :layers 2)))
           (and (= 1.0 (mip:coverage (second levels) 0 (* 16 16)))
                (< (abs (- (mip:coverage (second levels) (* 16 16 4) (* 16 16))
                           (mip:coverage base (* n 4) n)))
                   0.02)))))

(defun scratch-png (path width height)
  "A PNG of known pixels: red across, green down, a fixed blue, opaque."
  (let ((image (opticl:make-8-bit-rgba-image height width)))
    (dotimes (y height)
      (dotimes (x width)
        (setf (opticl:pixel image y x)
              (values (* 10 x) (* 20 y) 7 255))))
    (opticl:write-png-file (namestring path) image)
    path))

(check "a png round-trips through opticl to the octets it was written from"
       (let ((path (merge-pathnames "test/scratch-texture.png" (root))))
         (unwind-protect
              (progn
                (scratch-png path 3 2)
                (multiple-value-bind (bytes width height) (tex:png-octets path)
                  (and (= 3 width)
                       (= 2 height)
                       (= 24 (length bytes))
                       (equalp bytes
                               (make-array 24 :element-type '(unsigned-byte 8)
                                              :initial-contents
                                              '(0 0 7 255 10 0 7 255 20 0 7 255
                                                0 20 7 255 10 20 7 255
                                                20 20 7 255))))))
           (when (probe-file path) (delete-file path)))))

(check "a png is a texture without anything in between"
       (let ((path (merge-pathnames "test/scratch-texture.png" (root))))
         (unwind-protect
              (progn
                (scratch-png path 4 4)
                (tex:forget "check-png")
                (multiple-value-bind (bytes width height) (tex:png-octets path)
                  (tex:deftexture "check-png"
                    :width width :height height
                    :levels (mip:mips bytes width height))
                  (= 3 (length (tex:levels (tex:named "check-png"))))))
           (when (probe-file path) (delete-file path)))))

(check "every texture frame the client will be sent is declared"
       (and (frame:frame-declared-p "texture")
            (frame:frame-declared-p "untexture")))

(check "the frame carries the fields the client reads"
       (equal '("name" "kind" "width" "height" "layers" "levels" "internal"
                "channels" "element" "min-filter" "mag-filter" "wrap-s"
                "wrap-t" "url")
              (mapcar #'car (frame:frame-fields "texture"))))

(tex:forget "check-wire")
(tex:deftexture "check-wire"
  :kind :2d-array :width 8 :height 8 :layers 2 :levels (chain 8 8 2)
  :min-filter :nearest-mipmap-linear :mag-filter :nearest
  :wrap-s :repeat :wrap-t :clamp-to-edge)

(check "a texture frame reads back as the declaration that built it"
       (let ((f (tex:frame "check-wire")))
         (and (string= "check-wire" (frame:read-of "texture" "name" f))
              (string= "TEXTURE_2D_ARRAY" (frame:read-of "texture" "kind" f))
              (= 8 (frame:read-of "texture" "width" f))
              (= 2 (frame:read-of "texture" "layers" f))
              (string= "RGBA8" (frame:read-of "texture" "internal" f))
              (string= "RGBA" (frame:read-of "texture" "channels" f))
              (string= "UNSIGNED_BYTE" (frame:read-of "texture" "element" f))
              (string= "NEAREST_MIPMAP_LINEAR"
                       (frame:read-of "texture" "min-filter" f))
              (string= "NEAREST" (frame:read-of "texture" "mag-filter" f))
              (string= "REPEAT" (frame:read-of "texture" "wrap-s" f))
              (string= "CLAMP_TO_EDGE" (frame:read-of "texture" "wrap-t" f)))))

(check "the levels are one base64 string each, coarsest last"
       (let ((levels (frame:read-of "texture" "levels" (tex:frame "check-wire"))))
         (and (= 4 (length levels))
              (every #'stringp (coerce levels 'list))
              (string= (blob:u8-blob (octets (* 8 8 2 4))) (aref levels 0))
              (string= (blob:u8-blob (octets (* 1 1 2 4)))
                       (aref levels 3)))))

(check "the registry builds the same texture frame the constructor does"
       (let* ((levels (coerce (mapcar #'blob:u8-blob
                                      (tex:levels (tex:named "check-wire")))
                              'vector))
              (a (tex:frame "check-wire"))
              (b (frame:build "texture" :name "check-wire"
                              :kind "TEXTURE_2D_ARRAY" :width 8 :height 8
                              :layers 2 :levels levels)))
         (and (equalp (frame:read-of "texture" "levels" a)
                      (frame:read-of "texture" "levels" b))
              (every (lambda (key) (equal (gethash key a) (gethash key b)))
                     '("type" "name" "kind" "width" "height" "layers")))))

(check "an untexture frame carries the name and nothing else"
       (let ((f (tex:untexture-frame "check-wire")))
         (and (string= "untexture" (frame:frame-type f))
              (string= "check-wire" (frame:read-of "untexture" "name" f)))))

(check "the frame for a texture nobody declared is an error"
       (refused (lambda () (tex:frame "check-nonesuch"))))

(check "every declared texture has a frame, in name order"
       (let ((names (mapcar #'tex:name (tex:textures))))
         (and (equal names (sort (copy-list names) #'string<))
              (= (length names) (length (tex:frames))))))

(check "the client knows every enum a texture can name"
       (let ((text (format nil "~{~a~%~}"
                           (with-open-file (in (build:client-file "src/client/gl"))
                             (loop :for line := (read-line in nil nil)
                                   :while line :collect line)))))
         (every (lambda (enum)
                  (or (search (format nil "\"~a\"" enum) text)
                      (fail "no gl constant is named ~a, which a texture can ~
                             ask for" enum)))
                (append (mapcar #'second tex:+kinds+)
                        (mapcar #'second tex:+filters+)
                        (mapcar #'second tex:+wraps+)
                        (mapcar #'third tex:+texels+)
                        (mapcar #'fourth tex:+texels+)
                        (mapcar #'fifth tex:+texels+)
                        '("TEXTURE0" "TEXTURE_MIN_FILTER" "TEXTURE_MAG_FILTER"
                          "TEXTURE_WRAP_S" "TEXTURE_WRAP_T")))))

(check "the client sources include the texture files, in load order"
       (let ((files build:*client-files*))
         (and (member "src/wire/texture" files :test #'string=)
              (member "src/client/texture" files :test #'string=)
              (< (position "src/wire/texture" files :test #'string=)
                 (position "src/client/texture" files :test #'string=))
              (< (position "src/client/gl" files :test #'string=)
                 (position "src/client/texture" files :test #'string=)))))

(dolist (name '("check-flat" "check-full" "check-array" "check-cut" "check-png"
                "check-wire"))
  (tex:forget name))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
