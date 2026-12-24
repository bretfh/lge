(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/font
  (:use #:cl)
  (:local-nicknames (#:tex #:lisp-graphics/gl/texture)
                    (#:mip #:lisp-graphics/gl/mip)
                    (#:glyphs #:lisp-graphics/gl/glyphs)
                    (#:font #:lisp-graphics/gl/font)
                    (#:text #:lisp-graphics/gl/text)
                    (#:layout #:lisp-graphics/gl/layout)))
(in-package #:lisp-graphics/test/font)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun refused (thunk)
  "Whether THUNK signalled. What every declaration check below is asking."
  (handler-case (progn (funcall thunk) nil)
    (error () t)))

(defun octets (n &optional (fill 0))
  (make-array n :element-type '(unsigned-byte 8) :initial-element fill))

(defun f32-at (bytes at)
  "The single float packed little-endian at octet AT, read back by hand so that
the check is over the bytes a card would read and not over the packer."
  (let ((bits (logior (aref bytes at)
                      (ash (aref bytes (+ at 1)) 8)
                      (ash (aref bytes (+ at 2)) 16)
                      (ash (aref bytes (+ at 3)) 24))))
    (sb-kernel:make-single-float
     (if (>= bits #x80000000) (- bits #x100000000) bits))))

(check "the built-in table is in code order and labelled for whoever edits it"
       (loop :for code :from glyphs:+first-code+ :to glyphs:+last-code+
             :always (string= (string (code-char code)) (glyphs:label-of code))))

(check "every glyph is five wide and eight tall, descender row included"
       (every (lambda (code)
                (let ((rows (glyphs:rows-of code)))
                  (and (= glyphs:+cell-height+ (length rows))
                       (every (lambda (r) (= glyphs:+cell-width+ (length r)))
                              rows))))
              (glyphs:codes)))

(check "a code the table does not hold reads as the box and not as an error"
       (equal (glyphs:rows-of glyphs:+tofu+) (glyphs:rows-of 9731)))

(tex:deftexture "check-font-sheet"
  :kind :2d :width 16 :height 16 :texel :r8 :levels (list (octets 256))
  :min-filter :nearest :mag-filter :nearest
  :wrap-s :clamp-to-edge :wrap-t :clamp-to-edge)

(defun one-glyph (&rest overrides)
  (or overrides '((65 4 0 5 8 6 0 1))))

(check "a font over a declared sheet registers and answers its atlas size"
       (progn (font:forget "check-small")
              (font:deffont "check-small"
                :texture "check-font-sheet" :glyphs (one-glyph)
                :line-height 10 :fallback 65)
              (let ((f (font:named "check-small")))
                (and f (= 16 (font:atlas-width f)) (= 16 (font:atlas-height f))
                     (= 1 (length (font:glyphs f)))))))

(check "a glyph whose rectangle runs off the right of the atlas is refused"
       (and (refused (lambda ()
                       (font:font "check-wide" :texture "check-font-sheet"
                                  :glyphs '((65 12 0 8 8 9 0 0))
                                  :line-height 10 :fallback 65)))
            (null (font:named "check-wide"))))

(check "a glyph whose rectangle runs off the bottom of the atlas is refused"
       (and (refused (lambda ()
                       (font:font "check-tall" :texture "check-font-sheet"
                                  :glyphs '((65 0 10 5 8 6 0 1))
                                  :line-height 10 :fallback 65)))
            (null (font:named "check-tall"))))

(check "the complaint says what the rectangle was and what the atlas is"
       (handler-case
           (progn (font:font "check-wide" :texture "check-font-sheet"
                             :glyphs '((65 12 0 8 8 9 0 0))
                             :line-height 10 :fallback 65)
                  nil)
         (error (e) (let ((text (princ-to-string e)))
                      (and (search "16x16" text) (search "8x8" text))))))

(check "a font naming a texture nobody declared is refused"
       (and (refused (lambda ()
                       (font:font "check-nosheet" :texture "check-nonesuch"
                                  :glyphs (one-glyph)
                                  :line-height 10 :fallback 65)))
            (null (font:named "check-nosheet"))))

(check "a font cut out of an array texture is refused"
       (progn (tex:deftexture "check-font-layers"
                :kind :2d-array :width 16 :height 16 :layers 2 :texel :r8
                :levels (list (octets 512))
                :min-filter :nearest :mag-filter :nearest)
              (refused (lambda ()
                         (font:font "check-layered" :texture "check-font-layers"
                                    :glyphs (one-glyph)
                                    :line-height 10 :fallback 65)))))

(check "a code declared twice is refused rather than one of them winning"
       (refused (lambda ()
                  (font:font "check-twice" :texture "check-font-sheet"
                             :glyphs '((65 0 0 5 8 6 0 1) (65 5 0 5 8 6 0 1))
                             :line-height 10 :fallback 65))))

(check "a fallback the font does not declare is refused"
       (refused (lambda ()
                  (font:font "check-lost" :texture "check-font-sheet"
                             :glyphs (one-glyph) :line-height 10 :fallback 66))))

(check "a line height that is not a whole number above zero is refused"
       (and (refused (lambda ()
                       (font:font "check-flat" :texture "check-font-sheet"
                                  :glyphs (one-glyph) :line-height 0
                                  :fallback 65)))
            (refused (lambda ()
                       (font:font "check-flat" :texture "check-font-sheet"
                                  :glyphs (one-glyph) :line-height 10.0
                                  :fallback 65)))))

(check "a glyph declared as something other than eight whole numbers is refused"
       (and (refused (lambda ()
                       (font:font "check-short" :texture "check-font-sheet"
                                  :glyphs '((65 0 0 5 8 6 0))
                                  :line-height 10 :fallback 65)))
            (refused (lambda ()
                       (font:font "check-frac" :texture "check-font-sheet"
                                  :glyphs '((65 0.5 0 5 8 6 0 1))
                                  :line-height 10 :fallback 65)))))

(check "forgetting a font drops it"
       (progn (font:font "check-gone" :texture "check-font-sheet"
                         :glyphs (one-glyph) :line-height 10 :fallback 65)
              (font:forget "check-gone")
              (null (font:named "check-gone"))))

(font:built-in)

(defparameter +f+ (font:named font:+built-in+))

(check "the built-in font declares an r8 atlas with a full chain under it"
       (let ((tx (tex:named font:+built-in-texture+)))
         (and tx
              (eq :r8 (tex:texel tx))
              (= 128 (tex:width tx))
              (= 64 (tex:height tx))
              (= (tex:full-chain 128 64) (length (tex:levels tx)))
              (tex:mip-filter-p (tex:min-filter tx))
              (not (tex:mip-filter-p (tex:mag-filter tx))))))

(check "the built-in font holds every printable character and the box"
       (and (= 96 (length (font:glyphs +f+)))
            (equal (glyphs:codes) (font:codes +f+))))

(check "a glyph's uv rectangle is whole texels over the atlas, never a fraction"
       (every (lambda (g)
                (and (= (font:glyph-u0 g)
                        (/ (float (font:glyph-x g) 1.0) (font:atlas-width +f+)))
                     (= (font:glyph-v0 g)
                        (/ (float (font:glyph-y g) 1.0) (font:atlas-height +f+)))
                     (= (font:glyph-u1 g)
                        (/ (float (+ (font:glyph-x g) (font:glyph-width g)) 1.0)
                           (font:atlas-width +f+)))
                     (= (font:glyph-v1 g)
                        (/ (float (+ (font:glyph-y g) (font:glyph-height g)) 1.0)
                           (font:atlas-height +f+)))))
              (font:glyphs +f+)))

(check "every glyph of the built-in font sits a texel clear of its neighbours"
       (every (lambda (g)
                (or (zerop (font:glyph-width g))
                    (and (= 5 (font:glyph-width g))
                         (= 8 (font:glyph-height g))
                         (= 1 (mod (font:glyph-x g) 8))
                         (= 1 (mod (font:glyph-y g) 10)))))
              (font:glyphs +f+)))

(check "a space has an advance and no ink, so it moves the pen and draws nothing"
       (let ((g (font:glyph-of +f+ (char-code #\Space))))
         (and (= 6 (font:glyph-advance g))
              (zerop (font:glyph-width g))
              (zerop (font:glyph-height g)))))

(check "HELLO measures 30 by 10: five glyphs of six advance on one line of ten"
       (multiple-value-bind (w h) (font:measure +f+ "HELLO")
         (and (= 30.0 w) (= 10.0 h))))

(check "the same five glyphs at a line of twenty measure 60 by 20"
       (multiple-value-bind (w h) (font:measure +f+ "HELLO" :size 20)
         (and (= 60.0 w) (= 20.0 h))))

(check "two lines are as wide as the wider and twice as tall"
       (multiple-value-bind (w h) (font:measure +f+ (format nil "AB~%C"))
         (and (= 12.0 w) (= 20.0 h))))

(check "an empty string is no width and still one line tall"
       (multiple-value-bind (w h) (font:measure +f+ "")
         (and (= 0.0 w) (= 10.0 h))))

(check "a character outside the alphabet falls back to the box, never erroring"
       (let ((g (font:glyph-of +f+ 233)))
         (and g
              (= glyphs:+tofu+ (font:glyph-code g))
              (eq g (font:fallback +f+))
              (= 12.0 (font:measure +f+ (coerce (list (code-char 233)
                                                      (code-char 9731))
                                                'string))))))

(check "wrap breaks between words, where the next one would not fit"
       (equal '("THE QUICK" "BROWN FOX" "JUMPS")
              (font:wrap +f+ "THE QUICK BROWN FOX JUMPS" 60)))

(check "a word longer than the column breaks between glyphs and loses none"
       (let ((lines (font:wrap +f+ "ABCDEFGHIJ" 30)))
         (and (equal '("ABCDE" "FGHIJ") lines)
              (string= "ABCDEFGHIJ"
                       (apply #'concatenate 'string lines)))))

(check "no wrapped line is wider than the column it was wrapped to"
       (every (lambda (line) (<= (font:measure +f+ line) 90))
              (font:wrap +f+ "WRAPPING IS A DECISION THIS IMAGE CAN MAKE BEFORE \
IT SENDS ANYTHING AT ALL" 90)))

(check "a break already in the string is kept and an empty line stays empty"
       (equal '("ONE" "" "TWO") (font:wrap +f+ (format nil "ONE~%~%TWO") 120)))

(text:declare-text)

(check "the quad and both layouts are declared, and the quad is two triangles"
       (let ((quad (lisp-graphics/gl/mesh:named text:+quad-mesh+)))
         (and (layout:named text:+quad-layout+)
              (layout:named text:+rows-layout+)
              quad
              (= 4 (lisp-graphics/gl/mesh:vertices quad))
              (= 2 (lisp-graphics/gl/mesh:tris quad)))))

(check "the row's stride is derived and is what the layout says"
       (= (text:stride) (layout:stride (layout:named text:+rows-layout+))))

(check "text-rows packs one row a glyph, less its spaces and its breaks"
       (multiple-value-bind (data count which)
           (text:text-rows +f+ (format nil "HI THERE~%YOU"))
         (and (= 10 count)
              (string= text:+rows-layout+ which)
              (= (length data) (* count (text:stride))))))

(check "a string of nothing but spaces packs nothing at all"
       (multiple-value-bind (data count) (text:text-rows +f+ "   ")
         (and (zerop count) (zerop (length data)))))

(check "the packed row is the glyph's rectangle in text space and in the atlas"
       (multiple-value-bind (data count) (text:text-rows +f+ "A")
         (let ((g (font:glyph-of +f+ (char-code #\A))))
           (and (= 1 count)
                (= 0.0 (f32-at data 0))
                (= 1.0 (f32-at data 4))
                (= 5.0 (f32-at data 8))
                (= 8.0 (f32-at data 12))
                (= (font:glyph-u0 g) (f32-at data 16))
                (= (font:glyph-v0 g) (f32-at data 20))
                (= (font:glyph-u1 g) (f32-at data 24))
                (= (font:glyph-v1 g) (f32-at data 28))
                (= 255 (aref data 32))))))

(check "the pen moves by the advance and the size scales everything together"
       (multiple-value-bind (data count) (text:text-rows +f+ "AA" :size 20)
         (and (= 2 count)
              (= 0.0 (f32-at data 0))
              (= 2.0 (f32-at data 4))
              (= 10.0 (f32-at data 8))
              (= 16.0 (f32-at data 12))
              (= 12.0 (f32-at data (text:stride))))))

(check "a newline returns the pen and drops it by one line"
       (multiple-value-bind (data count) (text:text-rows +f+ (format nil "A~%B")
                                                         :at '(4 7))
         (and (= 2 count)
              (= 4.0 (f32-at data 0))
              (= 8.0 (f32-at data 4))
              (= 4.0 (f32-at data (text:stride)))
              (= 18.0 (f32-at data (+ 4 (text:stride)))))))

(check "the colour travels per row, so two colours of text are still one draw"
       (multiple-value-bind (data count)
           (text:text-rows +f+ "A" :colour '(1.0 0.0 0.5 1.0))
         (and (= 1 count)
              (= 255 (aref data 32))
              (= 0 (aref data 33))
              (= 128 (aref data 34))
              (= 255 (aref data 35)))))

(check "a string of characters nobody declared packs boxes rather than erroring"
       (multiple-value-bind (data count)
           (text:text-rows +f+ (coerce (list (code-char 233) (code-char 9731))
                                       'string))
         (declare (ignore data))
         (= 2 count)))

(defparameter +side+ 32)

(defun ink (size)
  "An R8 sheet of one texel strokes: exactly the thin feature a box filter
destroys, and exactly what a glyph is made of. Every third diagonal, not every
fourth, for the reason lisp-graphics/test/texture uses three: on an even period the 2x2
blocks all hold the same count, level one comes out a flat grey, and no
multiplier moves a flat grey off one side of a threshold or the other."
  (let ((out (octets (* size size))))
    (dotimes (y size out)
      (dotimes (x size)
        (when (zerop (mod (+ x y) 3))
          (setf (aref out (+ (* y size) x)) 255))))))

(let* ((base (ink +side+))
       (target (mip:coverage base 0 (* +side+ +side+) mip:*cutout* 1))
       (levels (mip:mips base +side+ +side+ :texel :r8))
       (second (mip:coverage (second levels) 0 (* 16 16) mip:*cutout* 1))
       (boxed (mip:halve base +side+ +side+ 1 1)))
  (format t "~&r8 coverage target ~,4f, mips ~,4f, box ~,4f~%"
          target second (mip:coverage boxed 0 (* 16 16) mip:*cutout* 1))

  (check "an r8 chain is a full chain, coarsest last"
         (and (= (tex:full-chain +side+ +side+) (length levels))
              (equalp base (first levels))
              (= 1 (length (car (last levels))))))

  (check "the r8 chain holds the ink a box filter loses"
         (< (abs (- second target)) 0.01))

  (check "a box filter over one octet a texel loses it"
         (> (abs (- (mip:coverage boxed 0 (* 16 16) mip:*cutout* 1) target))
            0.2))

  (check "halving at one octet a texel halves both dimensions"
         (multiple-value-bind (out w h) (mip:halve base +side+ +side+ 1 1)
           (and (= 16 w) (= 16 h) (= 256 (length out))))))

(defun atlas-covers (levels count)
  (loop :for i :below count
        :collect (multiple-value-bind (w h) (tex:level-dimensions 128 64 i)
                   (mip:coverage (nth i levels) 0 (* w h) mip:*cutout* 1))))

(defun box-chain (base width height count)
  (let ((out (list base)) (current base) (w width) (h height))
    (dotimes (i (1- count) (nreverse out))
      (multiple-value-setq (current w h) (mip:halve current w h 1 1))
      (push current out))))

(defun drift (covers target)
  (reduce #'+ (mapcar (lambda (c) (abs (- c target))) covers)))

(let* ((levels (tex:levels (tex:named font:+built-in-texture+)))
       (target (first (atlas-covers levels 1)))
       (kept (atlas-covers levels 6))
       (boxed (atlas-covers (box-chain (first levels) 128 64 6) 6)))
  (format t "~&atlas coverage target ~,4f~%  mips ~{~,4f~^ ~}~%  box  ~{~,4f~^ ~}~%"
          target kept boxed)

  (check "the built-in atlas has ink in every level a reader could read"
         (every #'plusp kept))

  (check "a box chain over the same sheet loses the text entirely"
         (some #'zerop boxed))

  (check "the built-in atlas drifts less than a box filter over the chain"
         (< (drift kept target) (* 0.4 (drift boxed target)))))

(check "a texel with no coverage channel is refused a chain"
       (refused (lambda () (mip:mips (octets (* 8 8 3)) 8 8 :texel :rgb8))))

(check "an rgba8 chain still comes out of the same two functions"
       (let ((base (octets (* 8 8 4) 255)))
         (= (tex:full-chain 8 8) (length (mip:mips base 8 8)))))

(dolist (name '("check-small"))
  (font:forget name))
(dolist (name '("check-font-sheet" "check-font-layers"))
  (tex:forget name))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
