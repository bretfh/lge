(in-package #:lisp-graphics/ui)

(defun blend-pixel (dst src opacity mode)
  (if (or (null dst) (and (= opacity 100) (eq mode :normal))) src
      (loop for bit in '(16 8 0)
            for a = (ldb (byte 8 bit) dst) for b = (ldb (byte 8 bit) src)
            for v = (ecase mode
                      (:normal b)
                      (:multiply (round (* a b) 255))
                      (:screen (- 255 (round (* (- 255 a) (- 255 b)) 255))))
            sum (ash (round (+ (* opacity v) (* (- 100 opacity) a)) 100) bit))))

(defun over-pixel (dst ink alpha mode)
  (cond ((zerop alpha) dst)
        ((null dst) (logior (ash alpha 24) ink))
        ((and (= alpha 255) (eq mode :normal)) (logior #xff000000 ink))
        (t
         (let* ((base (ash dst -24)) (behind (* base (- 255 alpha)))
                (sum (+ behind (* alpha 255))) (mix (if (eq mode :normal) ink (blend-pixel dst ink 100 mode))))
           (logior (ash (round sum 255) 24)
                   (loop for bit in '(16 8 0) for ch = (byte 8 bit)
                         for value = (+ (* (ldb ch dst) behind) (* alpha (- 255 base) (ldb ch ink)) (* alpha base (ldb ch mix)))
                         sum (ash (round value sum) bit)))))))

(defun span (x y width pixel)
  (let ((alpha (ash pixel -24)))
    (list* x y width 1 (logand #xffffff pixel) (unless (= alpha 255) (list alpha)))))

(defvar *tile-origin* 0)

(defun ink-dot (row i x y r hardness flow grain color)
  (let* ((inner (* r (/ hardness 100.0))) (distance (sqrt (+ (* x x) (* y y))))
         (fade (if (<= distance inner) 1 (max 0 (/ (- r distance) (- r inner)))))
         (texture (- 1 (* grain (/ (mod (+ (* 71 (+ i *tile-origin*)) (* 31 y) (* 13 x y)) 101) 10000))))
         (alpha (round (* fade texture flow 2.55))) (old (aref row i))
         (dst (when old (if (<= old #xffffff) (logior #xff000000 old) old))))
    (setf (aref row i)
          (if color (over-pixel dst color alpha :normal)
              (when dst
                (let ((keep (round (* (ash dst -24) (- 255 alpha)) 255)))
                  (when (plusp keep) (logior (ash keep 24) (logand old #xffffff)))))))))

(defun stroke-row (line y points tip color)
  "Intersect a stroke with one scanline. NIL cuts a hole in this layer."
  (let* ((size (if (integerp tip) tip (first tip))) (r (floor size 2))
         (spacing (if (integerp tip) 1 (max 1 (round (* size (fourth tip)) 100)))))
    (labels ((disk (x v)
               (let ((square (- (* r r) (expt (- y v) 2))))
                 (when (>= square 0)
                   (let* ((dx (isqrt square)) (left (max 0 (- x dx)))
                          (right (min (length line) (+ x dx 1))))
                     (when (< left right)
                       (if (integerp tip) (fill line color :start left :end right)
                           (loop for i from left below right do
                             (ink-dot line i (- i x) (- y v) r (second tip) (third tip) (fifth tip) color))))))))
             (segment (x y1 u y2)
               (when (<= (- (min y1 y2) r) y (+ (max y1 y2) r))
                 (let* ((dx (- u x)) (dy (- y2 y1)) (steps (max 1 (abs dx) (abs dy))))
                   (loop for i from spacing to steps by spacing do
                     (disk (+ x (round (* i dx) steps)) (+ y1 (round (* i dy) steps))))))))
      (disk (first points) (second points))
      (loop for (x v u w) on points by #'cddr while u do (segment x v u w)))))

(defun curve-mark (curve)
  (destructuring-bind (ink size x0 y0 x1 y1 x2 y2 x3 y3) curve
    (let ((steps (min 256 (max 12 (ceiling (+ (abs (- x3 x0)) (abs (- y3 y0))) 3)))))
      (list* ink size
             (loop for i from 0 to steps for u = (/ i steps) for v = (- 1 u)
                   for a = (* v v v) for b = (* 3 v v u) for c = (* 3 v u u) for d = (* u u u)
                   collect (round (+ (* a x0) (* b x1) (* c x2) (* d x3)))
                   collect (round (+ (* a y0) (* b y1) (* c y2) (* d y3))))))))

(defun mask-coverage (mask x y)
  (destructuring-bind (shape a b w h &optional rows) mask
    (let ((u (- x a)) (v (- y b)))
      (cond ((or (< u 0) (>= u w) (< v 0) (>= v h)) 0)
            ((eq shape :coverage)
             (let ((line (aref rows v)) (i (* 2 u)))
               (+ (* 16 (digit-char-p (char line i) 16)) (digit-char-p (char line (1+ i)) 16))))
            ((or (eq shape :rectangle)
                 (<= (+ (expt (/ (- (* 2 u) w -1) w) 2) (expt (/ (- (* 2 v) h -1) h) 2)) 1)) 255)
            (t 0)))))

(defun inside-mask-p (mask x y)
  "True if a rectangular, elliptical or painted mask includes this pixel."
  (plusp (mask-coverage mask x y)))

(defun patch-pixel (line i)
  "Decode the ARGB pixel at column I in a patch row. Uniform rows store one color."
  (loop for p from (if (= 8 (length line)) 0 (* i 8)) repeat 8 with color = 0
        do (setf color (+ (ash color 4) (digit-char-p (char line p) 16)))
        finally (return color)))

(defun pixel-patch (x y width height pixel)
  "A rectangular paint mark containing exact ARGB pixels, including erasures."
  (list :pixels x y width height
        (loop for j below height for line = (make-string (* 8 width))
              do (loop for i below width for value = (funcall pixel i j)
                       do (dotimes (k 8)
                            (setf (char line (+ (* i 8) k)) (digit-char (ldb (byte 4 (* 4 (- 7 k))) value) 16))))
              collect (if (loop for k from 8 below (length line)
                                always (char= (char line k) (char line (mod k 8))))
                          (subseq line 0 8) line))))

(defun patch-row (row x v mark)
  (destructuring-bind (kind left top width height lines) mark
    (declare (ignore kind))
    (let ((a (+ x left)) (j (- v top)))
      (when (< -1 j height)
        (loop with line = (nth j lines) for i from (max 0 (- a)) below (min width (- (length row) a))
              for pixel = (patch-pixel line i)
              do (setf (aref row (+ a i)) (when (> pixel #xffffff) pixel)))))))

(defun path-lines (layer)
  (let ((marks (getf layer :marks)))
    (if (getf layer :curves)
        (loop for curve in (getf layer :curves) collect (curve-mark curve))
        (remove-if (lambda (mark) (eq :pixels (first mark))) marks))))

(defun path-segments (lines)
  (loop for mark in lines append
    (loop for (x y u v) on (cddr mark) by #'cddr while u
          for length = (sqrt (float (+ (expt (- u x) 2) (expt (- v y) 2)) 1d0))
          when (plusp length) collect (list x y u v length))))

(defun path-style (layer)
  (let* ((options (getf layer :options)) (marks (path-lines layer))
         (segments (path-segments marks)) (total (reduce #'+ segments :key #'fifth :initial-value 0))
         (start (getf options :weight (or (second (first marks)) 1)))
         (width (if (numberp start) start (first start))) (finish (getf options :finish width))
         (cap (getf options :cap :round)) (join (getf options :join :round))
         (dash (getf options :dash 0)) (gap (getf options :gap 4))
         (distance 0) (out nil) (prior nil))
    (labels ((add (&rest points) (push points out))
             (radius (at) (* .5 (+ width (* (- finish width) (/ at total)))))
             (round-end (x y r) (push (list :round x y r) out))
             (join-at (x y r nx ny)
               (when prior
                 (destructuring-bind (px py ax ay) prior
                   (when (and (= px x) (= py y))
                     (if (eq join :round) (round-end x y r)
                         (let* ((s (if (minusp (- (* ax ny) (* ay nx))) 1 -1))
                                (a (+ x (* s r ax))) (b (+ y (* s r ay)))
                                (c (+ x (* s r nx))) (d (+ y (* s r ny)))
                                (den (+ 1 (* ax nx) (* ay ny))))
                           (if (and (eq join :miter) (> den .125))
                               (add x y a b (+ x (/ (* s r (+ ax nx)) den)) (+ y (/ (* s r (+ ay ny)) den)) c d)
                               (add x y a b c d)))))))))
      (loop for (row next) on segments do
        (destructuring-bind (x y u v length) row
          (let* ((dx (/ (- u x) length)) (dy (/ (- v y) length)) (nx (- dy)) (ny dx))
            (loop with a = 0 while (< a length) for at = (+ distance a)
                  for phase = (if (zerop dash) 0 (mod at (+ dash gap)))
                  for ink = (or (zerop dash) (< phase dash))
                  for b = (if (zerop dash) length
                              (min length (+ a (max .001 (- (if ink dash (+ dash gap)) phase)))))
                  do (when ink
                       (let* ((r (radius at)) (q (radius (+ distance b)))
                              (joined (and (zerop a) prior (= x (first prior)) (= y (second prior))))
                              (end (or (< b length) (null next) (/= u (first next)) (/= v (second next))
                                       (and (plusp dash) (>= (+ phase (- b a)) dash))))
                              (p (if (and (eq cap :square) (not joined)) (- a r) a))
                              (f (if (and (eq cap :square) end) (+ b q) b))
                              (sx (+ x (* dx p))) (sy (+ y (* dy p))) (ex (+ x (* dx f))) (ey (+ y (* dy f))))
                         (when joined (join-at x y r nx ny))
                         (when (and (eq cap :round) (not joined)) (round-end sx sy r))
                         (when (and (eq cap :round) end) (round-end ex ey q))
                         (add (+ sx (* nx r)) (+ sy (* ny r)) (+ ex (* nx q)) (+ ey (* ny q))
                              (- ex (* nx q)) (- ey (* ny q)) (- sx (* nx r)) (- sy (* ny r)))
                         (setf prior (unless end (list u v nx ny)))))
                     (setf a b))
            (incf distance length)))))
    out))

(defun path-cuts (points y closed cuts)
  (let ((u (if closed (first (last points 2)) (first points))) (v (if closed (car (last points)) (second points))))
    (loop for (x b) on points by #'cddr do
      (when (or (and (<= v y) (< y b)) (and (<= b y) (< y v)))
        (push (+ x (* (- u x) (/ (- y b) (- v b)))) cuts))
      (setf u x v b)))
  cuts)

(defun path-row (row left y layer)
  (let ((ink (getf layer :color)))
    (flet ((run (a b)
             (let ((start (max 0 (+ left (ceiling a)))) (end (min (length row) (+ left (ceiling b)))))
               (when (< start end) (fill row ink :start start :end end)))))
      (let ((cuts nil) (outline (getf layer :outline)))
        (dolist (shape (getf layer :forms))
          (cond (outline (setf cuts (path-cuts shape y nil cuts)))
                ((eq :round (car shape))
                 (destructuring-bind (tag a b r) shape
                   (declare (ignore tag))
                   (let ((d (- (* r r) (expt (- y b) 2))))
                     (when (plusp d) (run (- a (sqrt d)) (+ a (sqrt d)))))))
                (t (let ((xs (path-cuts shape y t nil)))
                     (when xs (run (reduce #'min xs) (reduce #'max xs)))))))
        (when outline (loop for (a b) on (sort cuts #'<) by #'cddr while b do (run a b)))))))

(defun layer-row (layer y row)
  (fill row nil)
  (let* ((box (when (eq :text (getf layer :kind)) (getf (getf layer :options) :path-box)))
         (x (getf layer :x)) (v (- y (getf layer :y)))
         (w (or (third box) (getf layer :width))) (h (getf layer :height)) (color (getf layer :color)))
    (when (<= 0 (- v (or (second box) 0)) (1- h))
      (case (getf layer :kind)
        (:text
         (let ((line (nth (- v (or (second box) 0)) (getf layer :glyphs)))
               (x (+ x (or (first box) 0))))
           (loop for i from (max 0 (- x)) below (min w (- (length row) x))
                 for alpha = (+ (* 16 (digit-char-p (char line (* 2 i)) 16)) (digit-char-p (char line (1+ (* 2 i))) 16))
                 when (plusp alpha) do (setf (aref row (+ i x)) (logior (ash alpha 24) color)))))
        ((:rectangle :ellipse)
         (let* ((inset (if (eq (getf layer :kind) :rectangle) 0
                           (round (* w .5 (- 1 (sqrt (- 1 (expt (/ (- (* 2 v) h -1) h) 2))))))))
                (a (max 0 (+ x inset))) (b (min (length row) (- (+ x w) inset))))
           (when (< a b)
             (fill row (if (getf layer :gradient)
                           (blend-pixel color (getf layer :gradient) (round (* 100 v) (max 1 (1- h))) :normal)
                           color) :start a :end b))))))
    (when (getf layer :forms) (path-row row x v layer))
    (dolist (mark (getf layer :marks))
      (if (eq (first mark) :pixels)
          (patch-row row x v mark)
          (destructuring-bind (ink size . points) mark
            (stroke-row row v (if (zerop x) points
                                  (loop for (a b) on points by #'cddr collect (+ x a) collect b))
                        size ink))))
    (let ((mask (getf layer :mask)))
      (when mask
        (dotimes (i (length row))
          (let ((pixel (aref row i)))
            (when pixel
              (let* ((coverage (mask-coverage mask (- i x) v))
                     (alpha (round (* coverage (if (<= pixel #xffffff) 255 (ash pixel -24))) 255)))
                (setf (aref row i) (and (plusp alpha) (logior (ash alpha 24) (logand #xffffff pixel))))))))))))

(defun adjust-colour (pixel opts)
  (let* ((r (ldb (byte 8 16) pixel)) (g (ldb (byte 8 8) pixel)) (b (ldb (byte 8 0) pixel))
         (gray (+ (* .2126 r) (* .7152 g) (* .0722 b)))
         (chroma (+ 1 (* .01 (getf opts :chroma 0)))) (contrast (+ 1 (* .01 (getf opts :contrast 0))))
         (light (* 2.55 (getf opts :light 0))) (effect (getf opts :effect)))
    (flet ((channel (value warmth)
             (let* ((v (+ gray (* chroma (- value gray))))
                    (v (case effect (:mono gray) (:negative (- 255 v)) (:sepia (* warmth gray))
                             (:poster (* 51 (round v 51))) (t v))))
               (min 255 (max 0 (round (+ 128 light (* contrast (- v 128)))))))))
      (logior (logand #xff000000 pixel) (ash (channel r 1.18) 16)
              (ash (channel g 1.01) 8) (channel b .78)))))

(defun ink-layer-row (layer y row)
  (layer-row layer y row)
  (let ((options (getf layer :options)))
    (when (or (getf options :effect) (getf options :light) (getf options :contrast) (getf options :chroma))
      (dotimes (i (length row))
        (when (aref row i) (setf (aref row i) (adjust-colour (aref row i) options))))))
  (when (getf layer :below)
    (let ((under (getf layer :scratch)) (op (getf (getf layer :options) :combine)))
      (unless (= (length under) (length row))
        (setf under (make-array (length row)) (getf layer :scratch) under))
      (ink-layer-row (getf layer :below) y under)
      (dotimes (i (length row))
        (let ((a (aref under i)) (b (aref row i)))
          (setf (aref row i) (ecase op
                               (:union (or b a)) (:subtract (unless b a))
                               (:intersect (and a b)) (:exclude (if a (unless b a) b)))))))))

(defun prepare-layers (design width)
  (let ((out nil))
    (dolist (source (getf design :layers) (nreverse out))
      (let* ((options (getf source :options))
             (layer (cond ((and (eq :path (getf source :kind)) (getf options :outline))
                           (list* :marks nil :forms (mapcar #'cddr (path-lines source)) :outline t source))
                          ((and (eq :path (getf source :kind))
                                (some (lambda (key) (getf options key)) '(:weight :finish :dash :cap :join)))
                           (list* :marks nil :forms (path-style source) source))
                          ((getf source :curves)
                           (list* :marks (append (getf source :marks) (mapcar #'curve-mark (getf source :curves))) source))
                          (t source))))
        (when (and out (getf source :visible) (getf (first out) :visible)
                   (member (getf source :kind) '(:ellipse :rectangle))
                   (member (getf (first out) :kind) '(:ellipse :rectangle))
                   (not (eq :normal (getf options :combine :normal))))
          (setf layer (list* :below (pop out) :scratch (make-array width) layer)))
        (push layer out)))))

(defun tile-layer (layer x)
  (if (zerop x) layer
      (list* :x (- (getf layer :x) x)
             :below (when (getf layer :below) (tile-layer (getf layer :below) x)) layer)))

(defun composite-region (layers left top width height)
  (let* ((*tile-origin* left)
         (pixels (make-array width)) (mask (make-array width)) (row (make-array width))
         (layers (if (zerop left) layers (loop for layer in layers collect (tile-layer layer left))))
         (previous (make-hash-table :test #'equal)) (result nil))
    (loop for y from top below (+ top height) do
      (fill pixels nil) (fill mask nil)
      (loop for layer in layers
            for opacity = (getf layer :opacity) do
        (if (and (getf layer :visible) (plusp opacity))
            (progn
              (ink-layer-row layer y row)
              (dotimes (x width)
                (let ((rgb (and (or (not (getf layer :clip)) (aref mask x)) (aref row x))))
                  (setf (aref mask x) rgb)
                  (when rgb
                    (let ((alpha (round (* opacity (if (> rgb #xffffff) (ash rgb -24) 255)) 100)))
                      (setf (aref pixels x) (over-pixel (aref pixels x) (logand rgb #xffffff) alpha (getf layer :blend))))))))
            (fill mask nil)))
      (let ((current (make-hash-table :test #'equal)))
        (loop with x = 0 while (< x width) do
          (let ((start x) (rgb (aref pixels x)))
            (loop while (and (< x width) (eql rgb (aref pixels x))) do (incf x))
            (when rgb
              (let* ((key (list start x rgb)) (old (gethash key previous)))
                (if old (incf (fourth old)) (push (span (+ left start) y (- x start) rgb) result))
                (setf (gethash key current) (or old (car result)))))))
        (setf previous current)))
    (nreverse result)))

(defun composite (design)
  "Flatten visible layers to UI:PICTURE rectangles. Clip to the silhouette of
the layer below. Only scanlines and the compressed result are kept in memory."
  (let ((width (getf design :width)))
    (composite-region (prepare-layers design width) 0 0 width (getf design :height))))
