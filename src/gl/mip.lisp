(defpackage #:lisp-graphics/gl/mip
  (:use #:cl)
  (:local-nicknames (#:picture #:lisp-graphics/gl/texture))
  (:documentation "The chain under a level, built here and never by the driver.

THERE IS NO generateMipmap IN THIS ENGINE AND THERE WILL NOT BE ONE. Every level
is built here and sent. horror-lge wrote down what the other way costs:
box-filtering a cut surface's alpha averages its holes away, so a railing turns
solid at distance and splits back into bars as you walk up to it, and none of it
is an error -- the fence is simply a different substance a hundred metres out.
generateMipmap is that box filter with no way to say otherwise, so the chain is
built by MIPS, which rescales each level's coverage channel to hold the coverage
the base had. It costs bytes on the wire; a cutout stays a cutout.

A TEXEL IS ONE OCTET OR IT IS FOUR, AND THE COVERAGE CHANNEL IS THE LAST ONE. At
RGBA8 that is alpha. At R8 there is one channel and it IS the coverage, which is
what a glyph atlas is made of: a stroke one texel wide is exactly the thin
feature a box filter destroys, and horror-lge lost its EXIT sign to that
arithmetic twice -- once to letterforms computed at seven pixels tall, which
came out a red smear, and once to fractional texel bounds, which turned three
digits over a door into five thin scratches. A label that dims to a grey smudge
at three metres is a label nobody reads. RGB8 has no coverage channel at all and
is refused rather than quietly rescaled by its blue.

Split out of lisp-graphics/gl/texture because the two are different subjects -- that one
is a registry of declarations that holds no arithmetic, this one is arithmetic
that knows nothing about a registry -- and because together they were over the
line limit.")
  (:export #:mips #:halve #:coverage #:*cutout*))
(in-package #:lisp-graphics/gl/mip)

(defparameter *cutout* 0.22
  "Coverage below which a texel is a hole rather than a colour. Here rather than
in a game's config because MIPS preserves coverage against this exact number: a
shader that discards at a different one gets a chain held to the wrong one.")

(defun coverage (bytes at n &optional (cutout *cutout*) (stride 4))
  "The fraction of N texels of STRIDE octets, from octet AT, whose coverage
channel passes CUTOUT.

AT IS AN OCTET OFFSET AND N IS A TEXEL COUNT, which is the pair a layer of an
array wants: the caller already knows where the layer starts in bytes and how
many texels it holds, and asking it to convert one into the other is asking it
to write the stride down a second time."
  (let ((hit 0)
        (cut (* 255.0 cutout))
        (last (1- stride)))
    (dotimes (k n (/ (float hit 1.0) n))
      (when (>= (aref bytes (+ at (* k stride) last)) cut) (incf hit)))))

(defun halve (src width height layers &optional (stride 4))
  "One level down: a plain box filter over each 2x2 texel, every channel alike.
Answers the octets, the new width and the new height.

This is what generateMipmap does and what MIPS exists to correct; an odd
dimension clamps rather than reading past its row. STRIDE octets a texel, so one
channel of coverage halves by exactly the arithmetic four channels of colour do
and there is no second loop written out for it."
  (let* ((w (max 1 (floor width 2)))
         (h (max 1 (floor height 2)))
         (out (make-array (* layers w h stride)
                          :element-type '(unsigned-byte 8))))
    (dotimes (l layers (values out w h))
      (let ((sbase (* l width height stride))
            (dbase (* l w h stride)))
        (dotimes (y h)
          (dotimes (x w)
            (dotimes (c stride)
              (let ((sum 0))
                (dotimes (dy 2)
                  (dotimes (dx 2)
                    (let ((sy (min (1- height) (+ (* 2 y) dy)))
                          (sx (min (1- width) (+ (* 2 x) dx))))
                      (incf sum (aref src (+ sbase (* sy width stride)
                                             (* sx stride) c))))))
                (setf (aref out (+ dbase (* y w stride) (* x stride) c))
                      (floor sum 4))))))))))

(defun %scaled (value k)
  "VALUE times K as the octet it will be stored as."
  (min 255 (round (* k value))))

(defun %passing (bytes at n k cut stride)
  "The fraction of N coverage channels from AT that would pass CUT, scaled by K."
  (let ((hit 0)
        (last (1- stride)))
    (dotimes (p n (/ (float hit 1.0) n))
      (when (>= (%scaled (aref bytes (+ at (* p stride) last)) k) cut)
        (incf hit)))))

(defun %rescale (bytes width height layers targets cutout stride)
  "Scale each layer's coverage channel until the fraction passing CUTOUT is
TARGETS again.

WITHOUT THIS A CUT SURFACE CHANGES SUBSTANCE WITH DISTANCE. Box-filtering alpha
averages a railing's bars and gaps toward one half, and against a cutout of 0.22
one half passes everywhere: the fence is a solid panel a hundred metres out. On
a glyph atlas the same average runs the other way -- a stroke one texel wide
against three texels of paper lands under the cutout and the letter is gone.

A bisection on the multiplier and not a formula: what is solved for is the count
of texels over a threshold after a clamp to 255, a step function with no inverse
to write down. A layer whose base was entirely solid or entirely cut is left
alone, because no multiplier moves a coverage of one or of zero.

THE SEARCH ASKS ABOUT THE OCTET THAT WILL BE WRITTEN AND NOT ABOUT THE PRODUCT,
and answers with whichever end of the bracket lands nearer the target rather
than the midpoint between them. Both are the same bug: bisection converges ON
the boundary, where a value times the multiplier is the cutout to within a
rounding, so rounding the wrong way there takes the whole layer across at once.
On a 64 pixel diagonal cutout that turned a level holding 0.333 into 0.000."
  (let ((n (* width height))
        (cut (* 255.0 cutout))
        (last (1- stride)))
    (dotimes (l layers bytes)
      (let ((at (* l n stride))
            (target (nth l targets))
            (lo 0.05)
            (hi 12.0))
        (when (and target (< 0.001 target 0.999))
          (dotimes (step 24)
            (let ((k (/ (+ lo hi) 2.0)))
              (if (> (%passing bytes at n k cut stride) target)
                  (setf hi k)
                  (setf lo k))))
          (let ((k (if (< (abs (- (%passing bytes at n lo cut stride) target))
                          (abs (- (%passing bytes at n hi cut stride) target)))
                       lo
                       hi)))
            (dotimes (p n)
              (setf (aref bytes (+ at (* p stride) last))
                    (%scaled (aref bytes (+ at (* p stride) last)) k)))))))))

(defun mips (base width height &key (layers 1) (cutout *cutout*) (texel :rgba8))
  "BASE and every level below it down to 1x1, coarsest last, ready for LEVELS.

RGBA8 AND R8, BECAUSE COVERAGE IS THE WHOLE POINT OF IT and those are the two
texels that carry one. Each level is halved with a box filter and its coverage
channel then rescaled to hold the coverage the base had, which is the one thing
generateMipmap cannot be asked to do. RGB8 is refused: it has no coverage
channel, so a chain over it is the box filter this exists to replace.

The target is measured once, off the base, and every level held to it: level by
level would compound, each preserving the coverage of the one above."
  (let ((stride (picture:texel-bytes texel)))
    (when (= 3 stride)
      (error "mips over ~a has no coverage channel to hold. A chain of colour ~
              alone is exactly what generateMipmap already builds, and building ~
              it here would only cost the wire"
             (picture:texel-gl texel)))
    (let* ((n (* width height))
           (targets (loop :for l :below layers
                          :collect (coverage base (* l n stride) n cutout
                                             stride)))
           (current base)
           (w width)
           (h height)
           (out (list base)))
      (loop :until (and (= 1 w) (= 1 h))
            :do (multiple-value-setq (current w h)
                  (halve current w h layers stride))
                (%rescale current w h layers targets cutout stride)
                (push current out))
      (nreverse out))))
