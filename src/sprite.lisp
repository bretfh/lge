(defpackage #:lisp-graphics/sprite
  (:use #:cl)
  (:local-nicknames (#:resource #:lisp-graphics/resource))
  (:documentation "Pixel artwork in layers and frames, and maps made of it. Both are Lisp data in a file.
A row is a string with one letter a pixel: 0 to 9 and A to Z name a color of the palette and a dot is empty.")
  (:export #:starter-map #:tile-at #:tile-image #:blocked-p #:map-path #:map-collision-p #:map-solids #:map-objects #:objects-at #:map-camera #:layer-parallax
           #:frame-attribute #:frame-duration #:source-frame #:frame-point #:frame-hit-p
           #:sprite #:layer #:make-sprite #:read-sprite #:sprite-form #:sprite-width #:sprite-height #:sprite-fps #:sprite-palette #:sprite-count
           #:sprite-layers #:sprite-clips #:sprite-frame-ids #:layer-name #:layer-visible #:layer-frames #:flat-frame #:frame-at #:write-sheet #:write-gif
           #:tile-map #:make-tile-map #:read-map #:map-form #:map-size #:map-brushes #:map-layers #:map-columns #:map-rows #:brush-sprite #:write-png #:blank #:+keys+))
(in-package #:lisp-graphics/sprite)

(defparameter +keys+ "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ"
  "Characters that index the sprite palette in order. A dot marks a transparent pixel.")

(defclass layer (resource:item)
  ((name :initarg :name :initform "Layer" :accessor layer-name)
   (parallax :initarg :parallax :initform 1 :accessor layer-parallax)
   (visible :initarg :visible :initform t :accessor layer-visible)
   (frames :initarg :frames :accessor layer-frames))
  (:documentation "A named layer of sprite frames or a single grid of map tiles."))
(setf (documentation 'layer-name 'function) "Display name of the layer."
      (documentation 'layer-parallax 'function) "Multiplier for map scrolling. Zero keeps the layer still and one follows the map."
      (documentation 'layer-visible 'function) "Whether the layer participates in drawing and tile collision."
      (documentation 'layer-frames 'function) "List of frames, each a vector of row strings. A map layer has one frame.")
(defmethod resource:duplicate ((layer layer))
  (make-instance 'layer :name (layer-name layer) :parallax (layer-parallax layer) :visible (layer-visible layer) :frames (mapcar (lambda (rows) (map 'vector #'copy-seq rows)) (layer-frames layer))))
(defclass sprite ()
  ((width :initarg :width :accessor sprite-width) (height :initarg :height :accessor sprite-height)
   (fps :initarg :fps :initform 8 :accessor sprite-fps)
   (palette :initarg :palette :initform '(#x81deca #xfeae70 #xfff4ce #xc38aed #x2e354f) :accessor sprite-palette)
   (frame-data :initarg :frame-data :initform nil :accessor frame-data)
   (clips :initarg :clips :initform nil :accessor sprite-clips)
   (layers :initarg :layers :accessor sprite-layers) (frame-ids :initarg :frame-ids :initform nil :accessor sprite-frame-ids))
  (:documentation "Frames of pixels in layers, the lowest first. A clip is a name with its first and last frame."))
(setf (documentation 'sprite-width 'function) "Width of each sprite frame in pixels."
      (documentation 'sprite-height 'function) "Height of each sprite frame in pixels."
      (documentation 'sprite-fps 'function) "Default playback rate in frames per second. A frame can override its duration with :TICKS."
      (documentation 'sprite-palette 'function) "List of RGB integers indexed by the characters in +KEYS+."
      (documentation 'sprite-clips 'function) "List of (NAME FIRST LAST) animation ranges with inclusive, zero-based frame indices."
      (documentation 'sprite-layers 'function) "Sprite layers in drawing order, bottom first.")
(defclass tile-map ()
  ((size :initarg :size :initform 16 :accessor map-size)
   (solids :initarg :solids :initform nil :accessor map-solids)
   (objects :initarg :objects :initform nil :accessor map-objects)
   (camera :initarg :camera :initform nil :accessor map-camera)
   (brushes :initarg :brushes :initform nil :accessor map-brushes)
   (layers :initarg :layers :accessor map-layers))
  (:documentation "Rows of letters, each drawn as the sprite its brush names, SIZE units apart."))
(setf (documentation 'map-size 'function) "Side length of a square tile in pixels."
      (documentation 'map-solids 'function) "List of brush characters that block movement on visible layers."
      (documentation 'map-objects 'function) "List of object, area and path property lists. Use OBJECTS-AT to query a cell."
      (documentation 'map-camera 'function) "Camera bounds as (COLUMN ROW WIDTH HEIGHT) in cells, or NIL if unset."
      (documentation 'map-brushes 'function) "Brush entries with a character, sprite name or RGB integer and optional :EDGES and :VARIANTS."
      (documentation 'map-layers 'function) "Map layers in drawing order, bottom first.")

(defun blank (width height)
  "Make an empty frame of HEIGHT row strings, each WIDTH dots wide."
  (coerce (loop repeat height collect (make-string width :initial-element #\.)) 'vector))
(defun make-sprite (&key (width 16) (height 16))
  "An empty sprite with one layer and one frame."
  (make-instance 'sprite :width width :height height :layers (list (make-instance 'layer :name "Ink" :frames (list (blank width height))))))
(defun make-tile-map (&key (columns 20) (rows 12) (size 16) brushes)
  "An empty map. BRUSHES are lists of a letter and a sprite's name."
  (make-instance 'tile-map :size size :brushes brushes :layers (list (make-instance 'layer :name "Ground" :frames (list (blank columns rows))))))
(defun sprite-count (sprite) "How many frames SPRITE has." (length (layer-frames (first (sprite-layers sprite)))))
(setf (documentation 'sprite-frame-ids 'function) "The IDs of its frames, in order.")
(defmethod sprite-frame-ids :around ((sprite sprite))
  (let ((ids (call-next-method)) (count (sprite-count sprite)))
    (if (= count (length ids)) ids
        (setf (sprite-frame-ids sprite) (loop for i below count collect (or (nth i ids) (resource:new-id)))))))
(defun map-rows (map)
  "Height of MAP in cells."
  (length (first (layer-frames (first (map-layers map))))))
(defun map-columns (map)
  "Width of MAP in cells."
  (length (aref (first (layer-frames (first (map-layers map)))) 0)))
(defun brush-sprite (map key) "The name of the sprite KEY paints, or NIL." (second (assoc key (map-brushes map) :test #'char=)))

(defun check-rows (rows width height test)
  (unless (and (= height (length rows)) (every (lambda (row) (and (stringp row) (= width (length row)) (every (lambda (key) (or (char= key #\.) (funcall test key))) row))) rows))
    (error "A frame is not ~D by ~D letters its colors or brushes name" width height))
  (coerce rows 'vector))
(defun read-color (color)
  (if (integerp color) color
      (progn (unless (and (stringp color) (= 7 (length color)) (char= #\# (char color 0))) (error "~S is not a color" color)) (parse-integer color :start 1 :radix 16))))
(defun read-layers (layers width height test)
  (or (loop with taken = (make-hash-table :test 'equal) for (name . plist) in layers for i from 1
            collect (make-instance 'layer :id (resource:known-id (getf plist :id) (format nil "layer-~D" i) taken) :name name :parallax (getf plist :parallax 1) :visible (getf plist :visible t)
                                          :frames (mapcar (lambda (rows) (check-rows rows width height test)) (getf plist :frames))))
      (error "There is no layer")))
(defun read-sprite (file)
  "The sprite in FILE."
  (destructuring-bind (&key width height (fps 8) palette clips frame-ids frame-data layers) (resource:read-data file)
    (unless (and (typep width '(integer 1 1024)) (typep height '(integer 1 1024)) (typep fps '(rational 1 60)) (<= 1 (length palette) 36)) (error "~A is not a sprite" file))
    (let ((layers (read-layers layers width height (lambda (key) (let ((index (position key +keys+))) (and index (< index (length palette))))))))
      (unless (and (layer-frames (first layers)) (apply #'= (mapcar (lambda (layer) (length (layer-frames layer))) layers))) (error "The layers of ~A have different frames" file))
      (unless (loop for (name from to) in clips always (and (stringp name) (integerp from) (integerp to)
                                                            (<= 0 from to (1- (length (layer-frames (first layers)))))))
        (error "Invalid animation range"))
      (make-instance 'sprite :frame-data frame-data :width width :height height :fps fps :palette (mapcar #'read-color palette) :clips clips :layers layers
                             :frame-ids (loop with taken = (make-hash-table :test 'equal) for i from 1 to (length (layer-frames (first layers)))
                                              collect (resource:known-id (nth (1- i) frame-ids) (format nil "frame-~D" i) taken))))))
(defun read-map (file)
  "The tile map in FILE."
  (destructuring-bind (&key (size 16) columns rows brushes layers solids objects camera) (resource:read-data file)
    (unless (and (typep size '(integer 1 512)) (typep columns '(integer 1 1024)) (typep rows '(integer 1 1024)))
      (error "Invalid map size"))
    (let ((brushes (loop for (key image . options) in brushes
                         do (unless (and (= (length key) 1) (not (equal key "."))
                                         (loop for (weight) in (getf options :variants) always (typep weight '(integer 1))))
                              (error "Invalid brush ~A" key))
                         collect (list* (char key 0) image options))))
      (make-instance 'tile-map :size size :brushes brushes :solids (map 'list #'identity solids) :objects objects :camera camera
                               :layers (read-layers (loop for (name . plist) in layers collect (list name :id (getf plist :id) :visible (getf plist :visible t) :parallax (getf plist :parallax 1) :frames (list (getf plist :rows))))
                                                    columns rows (lambda (key) (assoc key brushes)))))))

(defun starter-map (&key (columns 20) (rows 12) brushes)
  "A small walkable level with a stone border, using project brushes when supplied."
  (let* ((inks (or brushes '((#\g #x397c66) (#\w #x3368a3) (#\s #x8c807a))))
         (map (make-tile-map :columns columns :rows rows :brushes inks))
         (cells (first (layer-frames (first (map-layers map)))))
         (wall (caar (last inks))) (floor (if (rest inks) (caar inks) #\.)))
    (setf (map-solids map) (list wall))
    (dotimes (y rows map)
      (dotimes (x columns)
        (setf (char (aref cells y) x)
              (cond ((and (> (min rows columns) 2) (or (= x 0) (= y 0) (= x (1- columns)) (= y (1- rows)))) wall)
                    ((and (> (length inks) 2) (< 1 x (floor columns 3)) (< 1 y (floor rows 2))) (caadr inks))
                    (t floor)))))))

(defun tile-at (map x y &optional (layer 0))
  "Brush key at X,Y on a layer, or NIL off the map."
  (when (and (<= 0 x) (< x (map-columns map)) (<= 0 y) (< y (map-rows map)))
    (char (aref (first (layer-frames (nth layer (map-layers map)))) y) x)))

(defun blocked-p (map x y)
  "A cell is blocked beyond the map or on a solid brush on any visible layer."
  (or (not (and (<= 0 x) (< x (map-columns map)) (<= 0 y) (< y (map-rows map))))
      (loop for layer in (map-layers map)
            thereis (and (layer-visible layer)
                         (find (char (aref (first (layer-frames layer)) y) x) (map-solids map))))))

(defun map-collision-p (map x y width height)
  "Does this half-open rectangle in pixels overlap a solid cell or the map boundary?"
  (let ((size (map-size map)))
    (and (plusp width) (plusp height)
         (loop for j from (floor y size) below (ceiling (+ y height) size)
               thereis (loop for i from (floor x size) below (ceiling (+ x width) size)
                             thereis (blocked-p map i j))))))

(defun map-path (map x y goal-x goal-y)
  "A shortest four-way path of (COLUMN ROW) pairs including both endpoints, or NIL."
  (unless (or (blocked-p map x y) (blocked-p map goal-x goal-y))
    (let* ((w (map-columns map)) (n (* w (map-rows map)))
           (prev (make-array n :element-type '(signed-byte 32) :initial-element -1))
           (queue (make-array n :element-type '(unsigned-byte 32) :fill-pointer 0))
           (start (+ x (* y w))) (goal (+ goal-x (* goal-y w))))
      (setf (aref prev start) start) (vector-push start queue)
      (loop for at from 0 while (< at (length queue)) for cell = (aref queue at) do
        (when (= cell goal)
          (return (loop with path for i = goal then (aref prev i)
                        do (push (list (mod i w) (floor i w)) path)
                        when (= i start) return path)))
        (multiple-value-bind (v u) (floor cell w)
          (flet ((visit (i j)
                   (let ((k (+ i (* j w))))
                     (when (and (not (blocked-p map i j)) (minusp (aref prev k)))
                       (setf (aref prev k) cell) (vector-push k queue)))))
            (visit (1+ u) v) (visit u (1+ v)) (visit (1- u) v) (visit u (1- v))))))))

(defun objects-at (map x y &optional type)
  "Typed objects or areas containing cell X,Y. Paths contain their marked cells."
  (loop for item in (map-objects map)
        for (u v w h) = (getf item :bounds)
        when (and (or (not type) (equal type (getf item :type)))
                  (if (getf item :path) (member (list x y) (getf item :path) :test #'equal)
                      (and (<= u x) (< x (+ u w)) (<= v y) (< y (+ v h))))) collect item))

(defun tile-image (map x y &optional (layer 0))
  "The brush image or RGB value, including its neighbor and weighted variants."
  (let* ((key (tile-at map x y layer)) (brush (assoc key (map-brushes map)))
         (options (cddr brush)) (variants (getf options :variants)) (edges (getf options :edges)))
    (or (when edges
          (let ((mask (loop for (dx dy bit) in '((0 -1 1) (1 0 2) (0 1 4) (-1 0 8))
                            when (eql key (tile-at map (+ x dx) (+ y dy) layer)) sum bit)))
            (second (assoc mask edges))))
        (when variants
          (loop with pick = (mod (logxor (* x 73856093) (* y 19349663)) (loop for (weight) in variants sum weight))
                for (weight image) in variants when (minusp (decf pick weight)) return image))
        (second brush))))

(defun brush-resources (map)
  (remove-duplicates
   (loop for (key image &rest options) in (map-brushes map)
         append (remove-if-not #'keywordp (cons image (mapcar #'second (append (getf options :variants) (getf options :edges))))))))

(defun color-text (color) (format nil "#~(~6,'0X~)" color))
(defgeneric sprite-form (sprite)
  (:documentation "The data a file holds for a sprite or a map.")
  (:method ((sprite sprite))
    (list :width (sprite-width sprite) :height (sprite-height sprite) :fps (sprite-fps sprite) :palette (mapcar #'color-text (sprite-palette sprite)) :clips (sprite-clips sprite) :frame-data (frame-data sprite) :frame-ids (sprite-frame-ids sprite)
          :layers (loop for layer in (sprite-layers sprite) collect (list (layer-name layer) :id (resource:item-id layer) :visible (layer-visible layer) :frames (mapcar (lambda (rows) (coerce rows 'list)) (layer-frames layer))))))
  (:method ((map tile-map))
    (list :size (map-size map) :columns (map-columns map) :rows (map-rows map)
          :brushes (loop for (key . data) in (map-brushes map) collect (cons (string key) data))
          :solids (coerce (map-solids map) 'string) :objects (map-objects map) :camera (map-camera map)
          :layers (loop for layer in (map-layers map) collect (list (layer-name layer) :id (resource:item-id layer) :visible (layer-visible layer) :parallax (layer-parallax layer) :rows (coerce (first (layer-frames layer)) 'list))))))
(defun map-form (map)
  "The Lisp data for MAP, for saving or editing."
  (sprite-form map))
(defun frame-attribute (sprite index property)
  "Read a frame's :TICKS, :TAG, :LINK, :PIVOT, :POINTS or :HITS, by zero-based index."
  (getf (rest (assoc (nth index (sprite-frame-ids sprite)) (frame-data sprite) :test #'equal)) property))
(defun (setf frame-attribute) (value sprite index property)
  (let* ((id (or (nth index (sprite-frame-ids sprite)) (error "No frame ~D" index)))
         (data (or (assoc id (frame-data sprite) :test #'equal)
                   (first (push (list id) (frame-data sprite))))))
    (when (and (eq property :ticks) value (not (typep value '(rational (0))))) (error "Frame time must be positive"))
    (if value (setf (getf (rest data) property) value) (remf (rest data) property))
    value))
(defun frame-duration (sprite index)
  "Duration in sixtieths of a second, falling back to the sprite's frame rate."
  (or (frame-attribute sprite index :ticks) (/ 60 (sprite-fps sprite))))
(defun source-frame (sprite index)
  "Follow links to the frame that owns the pixels."
  (loop with ids = (sprite-frame-ids sprite)
        repeat (length ids) for link = (frame-attribute sprite index :link)
        unless link return index
        do (setf index (or (position link ids :test #'equal) (error "Missing linked frame ~A" link)))
        finally (error "Frame links form a cycle")))
(defun frame-point (sprite index name)
  "Read the coordinates of a named point or the :PIVOT, or NIL."
  (if (eq name :pivot) (frame-attribute sprite index :pivot)
      (rest (assoc name (frame-attribute sprite index :points) :test #'equal))))
(defun frame-hit-p (sprite index x y)
  "Does pixel X,Y lie in a hit rectangle of this frame?"
  (loop for (left top width height) in (frame-attribute sprite index :hits)
        thereis (and (<= left x) (< x (+ left width)) (<= top y) (< y (+ top height)))))
(defun frame-at (sprite tick &optional clip)
  "The zero-based frame TICK sixtieths of a second into the looping CLIP or whole sprite."
  (destructuring-bind (&optional (from 0) (to (1- (sprite-count sprite))))
      (when clip (or (rest (assoc clip (sprite-clips sprite) :test #'equal)) (error "The sprite has no clip ~S" clip)))
    (if (null (frame-data sprite))
        (+ from (mod (floor (* tick (sprite-fps sprite)) 60) (1+ (- to from))))
        (loop with phase = (mod tick (loop for i from from to to sum (frame-duration sprite i)))
              for i from from to to when (minusp (decf phase (frame-duration sprite i))) return i
              finally (return to)))))
(defun flat-frame (sprite frame &optional (layers (remove-if-not #'layer-visible (sprite-layers sprite))))
  "FRAME with every visible layer in one."
  (let ((frame (source-frame sprite frame)) (out (blank (sprite-width sprite) (sprite-height sprite))))
    (dolist (layer layers out)
      (loop for row across (nth frame (layer-frames layer)) for into across out
            do (loop for key across row for i from 0 unless (char= key #\.) do (setf (char into i) key))))))

(defun write-word (n out) (loop for shift in '(24 16 8 0) do (write-byte (ldb (byte 8 shift) n) out)))
(let ((table (make-array 256 :element-type '(unsigned-byte 32))))
  (dotimes (n 256) (let ((c n)) (dotimes (k 8) (setf c (if (logbitp 0 c) (logxor #xedb88320 (ash c -1)) (ash c -1)))) (setf (aref table n) c)))
  (defun crc (octets) (let ((c #xffffffff)) (loop for octet across octets do (setf c (logxor (aref table (logand 255 (logxor c octet))) (ash c -8)))) (logxor c #xffffffff))))
(defun stored (data)
  (let ((out (make-array (+ 16 (length data)) :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)) (a 1) (b 0))
    (flet ((put (&rest octets) (dolist (octet octets) (vector-push-extend octet out))))
      (put #x78 #x01)
      (loop for start from 0 by 65535 for end = (min (length data) (+ start 65535)) for size = (- end start)
            do (put (if (= end (length data)) 1 0) (logand size 255) (ash size -8) (logxor 255 (logand size 255)) (logxor 255 (ash size -8)))
               (loop for i from start below end do (vector-push-extend (aref data i) out))
            until (= end (length data)))
      (loop for octet across data do (setf a (mod (+ a octet) 65521) b (mod (+ a b) 65521)))
      (put (ash b -8) (logand b 255) (ash a -8) (logand a 255)))
    out))
(defun write-png (file width height pixel)
  "Write a PNG. PIXEL is called with a column and a row and returns red, green, blue and alpha, each from 0 to 255."
  (let ((data (make-array (* height (1+ (* 4 width))) :element-type '(unsigned-byte 8) :initial-element 0)) (at 0))
    (dotimes (y height)
      (incf at)
      (dotimes (x width) (dolist (octet (multiple-value-list (funcall pixel x y))) (setf (aref data at) octet) (incf at))))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (flet ((chunk (name data)
               (let ((all (concatenate '(vector (unsigned-byte 8)) (map 'vector #'char-code name) data)))
                 (write-word (length data) out) (write-sequence all out) (write-word (crc all) out)))
             (word (n) (loop for shift in '(24 16 8 0) collect (ldb (byte 8 shift) n))))
        (write-sequence #(137 80 78 71 13 10 26 10) out)
        (chunk "IHDR" (append (word width) (word height) '(8 6 0 0 0))) (chunk "IDAT" (stored data)) (chunk "IEND" #())))
    file))
(defun write-sheet (from to)
  "Write a sprite or sprite file as a PNG with its frames side by side."
  (let* ((sprite (if (typep from 'sprite) from (read-sprite from))) (width (sprite-width sprite)) (palette (coerce (sprite-palette sprite) 'vector))
         (frames (coerce (loop for i below (sprite-count sprite) collect (flat-frame sprite i)) 'vector)))
    (write-png to (* width (length frames)) (sprite-height sprite)
               (lambda (x y)
                 (multiple-value-bind (frame column) (floor x width)
                   (let ((index (position (char (aref (aref frames frame) y) column) +keys+)))
                     (if index (let ((color (aref palette index))) (values (ldb (byte 8 16) color) (ldb (byte 8 8) color) (ldb (byte 8 0) color) 255)) (values 0 0 0 0))))))))

(resource:register-kind :sprite :types '("sprite") :read 'read-sprite :makes '((:image write-sheet "png"))
                                :frames (lambda (sprite) (values (sprite-count sprite) (sprite-fps sprite))))
(resource:register-kind :map :types '("map") :read 'read-map :needs #'brush-resources)

(defun write-gif (sprite path)
  "Export all frames to a looping transparent GIF. Timing is rounded to centiseconds."
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :error)
    (labels ((emit (&rest bytes) (dolist (b bytes) (write-byte b out)))
             (word (n) (emit (ldb (byte 8 0) n) (ldb (byte 8 8) n)))
             (text (s) (map nil (lambda (c) (emit (char-code c))) s))
             (dimensions () (word (sprite-width sprite)) (word (sprite-height sprite)))
             (raster (rows)
               (emit 6)
               (let ((block (make-array 255 :element-type '(unsigned-byte 8) :fill-pointer 0))
                     (bits 0) (held 0) (run 0))
                 (labels ((flush () (emit (length block)) (write-sequence block out) (setf (fill-pointer block) 0))
                          (octet (n) (vector-push n block) (when (= (length block) 255) (flush)))
                          (code (n)
                            (setf held (logior held (ash n bits))) (incf bits 7)
                            (when (>= bits 8) (octet (logand held 255)) (decf bits 8) (setf held (ash held -8)))))
                   (loop for row across rows do
                     (loop for key across row for index = (position key +keys+) do
                       (when (zerop run) (code 64))
                       (code (if index (1+ index) 0))
                       (setf run (mod (1+ run) 60))))
                   (code 65) (when (plusp bits) (octet held))
                   (when (plusp (length block)) (flush)) (emit 0)))))
      (text "GIF89a") (dimensions) (emit #xf5 0 0)
      (dotimes (i 64)
        (let ((rgb (or (and (plusp i) (nth (1- i) (sprite-palette sprite))) 0)))
          (emit (ldb (byte 8 16) rgb) (ldb (byte 8 8) rgb) (ldb (byte 8 0) rgb))))
      (emit #x21 #xff 11) (text "NETSCAPE2.0") (emit 3 1 0 0 0)
      (loop with end = 0 with previous = 0 for i below (sprite-count sprite)
            for delay = (max 1 (- (round (incf end (* 5/3 (frame-duration sprite i)))) previous)) do
              (incf previous delay)
              (emit #x21 #xf9 4 9) (word (min 65535 delay)) (emit 0 0)
              (emit #x2c) (word 0) (word 0) (dimensions) (emit 0) (raster (flat-frame sprite i)))
      (emit #x3b)))
  path)
