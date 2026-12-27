(in-package #:lisp-graphics/ui)

(defun drawing-layer (kind name &key (id (lisp-graphics/resource:new-id)) (x 0) (y 0) (width 48) (height 32) (color #x70dcca))
  "A layer with a permanent ID, a display name and editable pixel coordinates."
  (list :id id :name name :kind kind :x x :y y :width width :height height :color color
        :visible t :locked nil :opacity 100 :blend :normal :marks nil :clip nil :mask nil :gradient nil :curves nil
        :text nil :face "Sans Bold" :size 32 :glyphs nil :options nil))

(defun text-face (layer)
  (let ((face (getf layer :face)) (opts (getf layer :options)))
    (if opts (cons face opts) face)))

(defun baseline-rows (rows width curves)
  (let ((path (loop for segment in curves append (cddr (curve-mark (list* 0 1 segment))))))
    (let* ((ys (coerce (loop for (x y) on path by #'cddr collect y) 'vector))
           (low (reduce #'min ys)) (height (+ (length rows) (- (reduce #'max ys) low))))
      (when (or (> height 4096) (> (* width height) 4194304)) (error "Use a shorter baseline."))
      (let ((out (make-array height)))
        (dotimes (j height) (setf (aref out j) (make-string (* 2 width) :initial-element #\0)))
        (dotimes (i width)
          (let ((offset (- (aref ys (round (* i (1- (length ys))) (max 1 (1- width)))) low)))
            (loop for line in rows for j from offset do
              (replace (aref out j) line :start1 (* i 2) :end1 (+ 2 (* i 2)) :start2 (* i 2)))))
        (coerce out 'list)))))

(defun typeset-layer (layer)
  "Refresh the portable glyph coverage of an editable text layer using the installed fonts."
  (let ((surface (p:make 1 1)))
    (unwind-protect
         (let* ((width (getf layer :width)) (baseline (getf (getf layer :options) :baseline))
                (rows (p:text-mask surface (getf layer :text) (text-face layer) (getf layer :size) width))
                (placed (if baseline (baseline-rows rows width baseline) rows)))
           (setf (getf layer :glyphs) placed (getf layer :height) (length placed)))
      (p:dispose surface)))
  layer)

(defun check-tip (tip)
  (if (consp tip)
      (destructuring-bind (size hardness flow spacing grain) tip
        (check-type size (integer 1 128)) (check-type hardness (integer 0 100))
        (check-type flow (integer 1 100)) (check-type spacing (integer 1 300)) (check-type grain (integer 0 100)))
      (check-type tip (integer 1 128)))
  tip)

(defun read-brush (file)
  (destructuring-bind (tip smoothing) (lisp-graphics/resource:read-data file)
    (check-type tip cons) (check-type smoothing (integer 0 95))
    (list (check-tip tip) smoothing)))

(lisp-graphics/resource:register-kind :brush :types '("brush") :read 'read-brush)

(defun check-layer-options (options)
  (loop for (key value) on options by #'cddr do
    (ecase key
      (:group (check-type value (or null string)))
      ((:light :contrast :chroma) (check-type value (integer -100 100)))
      (:effect (check-type value (member :none :negative :mono :sepia :poster)))
      (:combine (check-type value (member :normal :union :subtract :intersect :exclude)))
      (:cap (check-type value (member :round :butt :square)))
      (:join (check-type value (member :round :bevel :miter)))
      ((:weight :dash :gap :finish) (check-type value (integer 0 128)))
      (:outline (check-type value boolean))
      (:font-weight (check-type value (integer 0 1000)))
      (:tracking (check-type value (integer -32 128)))
      (:leading (check-type value (integer 0 256)))
      (:align (check-type value (member :left :center :right :justify)))
      (:baseline
       (unless (and (listp value) (<= (length value) 256)
                    (loop for row in value always
                      (and (= 8 (length row)) (every (lambda (n) (typep n '(integer -16384 16384))) row))))
         (error "Invalid text baseline."))))))

(defun check-drawing (data)
  (destructuring-bind (&key width height layers page) data
    (destructuring-bind (&key guides palette boards) page
      (unless (and (<= (length palette) 32) (every (lambda (c) (typep c '(unsigned-byte 24))) palette))
        (error "Use up to 32 palette colours."))
      (dolist (guide guides)
        (destructuring-bind (axis coordinate) guide
          (check-type axis (member :x :y)) (check-type coordinate (integer 0 4096))))
      (dolist (board boards)
        (destructuring-bind (name x y w h) board
          (check-type name string)
          (dolist (at (list x y)) (check-type at (integer 0 4096)))
          (dolist (extent (list w h)) (check-type extent (integer 1 4096))))))
    (check-type width (integer 1 4096))
    (check-type height (integer 1 4096))
    (when (> (length layers) 128) (error "At most 128 layers per drawing."))
    (let ((seen nil))
      (dolist (layer layers)
        (destructuring-bind (&key id name kind x y width height color visible locked opacity blend marks clip
                                  gradient mask curves text face size glyphs options) layer
          (check-layer-options options)
          (unless (and (stringp id) (plusp (length id)) (not (member id seen :test #'equal)))
            (error "Missing or duplicate layer ID ~S" id))
          (push id seen)
          (check-type name string)
          (check-type kind (member :brush :path :ellipse :rectangle :text))
          (when (eq kind :text)
            (check-type text string) (check-type face string) (check-type size (integer 1 512))
            (unless (and (= (length glyphs) height)
                         (every (lambda (row) (and (stringp row) (= (length row) (* width 2))
                                                  (every (lambda (c) (digit-char-p c 16)) row))) glyphs))
              (error "Invalid text layer coverage.")))
          (check-type color (unsigned-byte 24))
          (check-type blend (member :normal :screen :multiply))
          (check-type opacity (integer 0 100))
          (dolist (flag (list clip visible locked)) (check-type flag boolean))
          (dolist (offset (list x y)) (check-type offset (integer -8192 8192)))
          (dolist (size (list width height)) (check-type size (integer 1 8192)))
          (when gradient (check-type gradient (unsigned-byte 24)))
          (when mask
            (destructuring-bind (shape a b w h &optional rows) mask
              (check-type shape (member :rectangle :ellipse :coverage))
              (when (eq shape :coverage)
                (unless (and (typep w '(integer 1 4096)) (typep h '(integer 1 4096))
                             (vectorp rows) (= (length rows) h)
                             (every (lambda (row) (and (stringp row) (= (length row) (* 2 w))
                                                      (every (lambda (c) (digit-char-p c 16)) row))) rows))
                  (error "Invalid selection mask.")))
              (dolist (i (list a b w h)) (check-type i (integer -16384 16384)))
              (unless (and (plusp w) (plusp h)) (error "Empty layer mask."))))
          (dolist (mark (remove-if-not (lambda (m) (eq :pixels (car m))) marks))
            (destructuring-bind (tag left top w h rows) mark
              (declare (ignore tag))
              (dolist (v (list left top)) (check-type v (integer -16384 16384)))
              (dolist (v (list w h)) (check-type v (integer 1 4096)))
              (unless (and (= (length rows) h)
                           (every (lambda (line) (and (stringp line) (or (= (length line) 8) (= (length line) (* 8 w)))
                                                      (every (lambda (c) (digit-char-p c 16)) line))) rows))
                (error "Invalid pixel patch."))))
          (dolist (mark (append (remove-if (lambda (m) (eq :pixels (car m))) marks) curves))
            (destructuring-bind (ink size &rest points) mark
              (check-type ink (or null (unsigned-byte 24)))
              (check-tip size)
              (unless (and points (evenp (length points))) (error "A stroke needs coordinate pairs."))
              (dolist (v points) (check-type v (integer -16384 16384)))))
          (unless (every (lambda (curve) (= 10 (length curve))) curves)
            (error "A cubic curve requires two endpoints and two handles."))))))
  data)

(defun drawing-form (drawing)
  "The editable file form of DRAWING, with a layer's name separate from its ID."
  (check-drawing drawing)
  (append (when (getf drawing :page) (list :page (getf drawing :page)))
          (list :width (getf drawing :width) :height (getf drawing :height)
        :layers (loop for item in (getf drawing :layers) for layer = (copy-list item)
                      do (remf layer :name) (remf layer :id)
                         (unless (getf layer :options) (remf layer :options))
                      collect (list* (getf item :name) :id (getf item :id) layer)))))

(defun read-drawing (file)
  "Read a linked drawing from a file or stream without evaluating any forms."
  (destructuring-bind (&key width height layers page) (lisp-graphics/resource:read-data file)
    (check-drawing (list :width width :height height :page page
                         :layers (loop for (name . layer) in layers
                                       do (dolist (key '(:mask :gradient :curves :options))
                                            (unless (member key layer) (setf layer (list* key nil layer))))
                                       collect (list* :name name layer))))))

(defun paint-pixels (data layer)
  "Return an ARGB array for a paint layer before its mask and opacity."
  (let* ((w (getf data :width)) (h (getf data :height)) (row (make-array w))
         (pixels (make-array (list h w) :element-type '(unsigned-byte 32))))
    (dotimes (y h pixels)
      (layer-row (list* :mask nil layer) y row)
      (dotimes (x w)
        (let ((p (aref row x)))
          (setf (aref pixels y x) (cond ((not p) 0) ((<= p #xffffff) (logior p #xff000000)) (t p))))))))

(defun paint-area (pixels x y color allowed)
  "Replace the connected runs of one color, returning their bounding box."
  (let* ((old (aref pixels y x)) (pending (list (cons x y)))
         (left x) (right x) (top y) (bottom y))
    (when (= old color) (return-from paint-area nil))
    (labels ((inside (u v)
               (and (array-in-bounds-p pixels v u) (= old (aref pixels v u)) (funcall allowed u v))))
      (loop while pending do
        (destructuring-bind (u . v) (pop pending)
          (when (inside u v)
            (loop while (inside (1- u) v) do (decf u))
            (setf left (min left u) top (min top v) bottom (max bottom v))
            (loop with above with below while (inside u v) do
              (setf (aref pixels v u) color right (max right u))
              (let ((a (inside u (1- v))) (b (inside u (1+ v))))
                (when (and a (not above)) (push (cons u (1- v)) pending))
                (when (and b (not below)) (push (cons u (1+ v)) pending))
                (setf above a below b))
              (incf u))))))
    (list left top right bottom)))

(defun blur-at (pixels x y)
  "Average a pixel and its neighbors in premultiplied color, returning straight ARGB."
  (let ((a 0) (r 0) (g 0) (b 0) (n 0))
    (loop for j from (1- y) to (1+ y) do
      (loop for i from (1- x) to (1+ x) when (array-in-bounds-p pixels j i) do
        (let* ((p (aref pixels j i)) (alpha (ash p -24)))
          (incf n) (incf a alpha) (incf r (* alpha (ldb (byte 8 16) p)))
          (incf g (* alpha (ldb (byte 8 8) p))) (incf b (* alpha (ldb (byte 8 0) p))))))
    (if (zerop a) 0 (logior (ash (round a n) 24) (ash (round r a) 16) (ash (round g a) 8) (round b a)))))

(defun drawing-png (data path &key (scale 1))
  "Render a drawing to a transparent PNG file at integer SCALE."
  (check-type scale (integer 1 16))
  (let* ((width (getf data :width)) (height (getf data :height))
         (pixels (make-array (list height width) :element-type '(unsigned-byte 32) :initial-element 0)))
    (when (> (* scale scale width height) 16777216) (error "Export exceeds 16 megapixels. Choose a smaller scale."))
    (loop for (x y w h color alpha) in (composite data) do
      (loop for j from y below (+ y h) do
        (loop for i from x below (+ x w) do (setf (aref pixels j i) (logior (ash (or alpha 255) 24) color)))))
    (lisp-graphics/sprite:write-png
     path (* scale width) (* scale height)
     (lambda (x y)
       (let ((rgba (aref pixels (floor y scale) (floor x scale))))
         (values (ldb (byte 8 16) rgba) (ldb (byte 8 8) rgba) (ldb (byte 8 0) rgba) (ldb (byte 8 24) rgba)))))))

(defun write-drawing (from to) (drawing-png (read-drawing from) to))

(lisp-graphics/resource:register-kind :drawing :types '("drawing") :read 'read-drawing :makes '((:image write-drawing "png")))
