(defpackage #:lisp-graphics/canvas
  (:use #:cl)
  (:local-nicknames (#:p #:lisp-graphics/paint) (#:resource #:lisp-graphics/resource))
  (:documentation "Drawing calls for a UI:SURFACE or any other painter. They draw on the surface being painted, in its own units.
A color is #xRRGGBB and an alpha is from 0 to 255.")
  (:export #:box #:line #:text #:sprite #:stage #:stage-rows #:cell #:setting #:music #:tone #:effect #:held #:pressed
           #:path #:image #:scene #:with-clip #:with-transform #:with-part #:part-at #:find-sprite
           #:*sheet* #:*stages* #:*settings* #:*effects* #:*tick* #:*buttons* #:*pressed* #:*mx* #:*my* #:*music* #:*notes*))
(in-package #:lisp-graphics/canvas)

(defvar *sheet* #() "The sprites that can be drawn by name, each (NAME COUNT FPS FRAMES PALETTE).")
(defvar *stages* #() "The tile maps, each (NAME SIZE BRUSHES LAYERS).")
(defvar *settings* nil "Lists of a setting's name and value.")
(defvar *effects* nil "Lists of an effect's name, voice, pitch and gain.")
(defvar *tick* 0 "Updates since the game began.")
(defvar *buttons* 0)
(defvar *pressed* 0)
(defvar *mx* 0)
(defvar *my* 0)
(defvar *music* -1)
(defvar *notes* nil)
(defvar *part* nil)

(defun surface () (or p:*surface* (error "Draw inside UI:SURFACE")))
(defun fade (alpha) (/ alpha 255))

(defun box (x y w h rgb &optional (alpha 255))
  "Fill a rectangle."
  (p:rect (surface) x y w h rgb 0 nil (fade alpha)))
(defun line (x y to-x to-y rgb &optional (alpha 255) (weight 1))
  "Draw a line WEIGHT wide."
  (p:line (surface) x y to-x to-y rgb weight (fade alpha)))
(defun text (string x y rgb &optional (scale 1) (alpha 255))
  "Write STRING with its top left at X and Y, eight units high for each SCALE."
  (p:text (surface) string x y rgb :alpha (fade alpha) :size (max 1 (* 8 scale)) :face "Monospace"))
(defun path (steps &key fill stroke (weight 1) (alpha 255))
  "Fill and stroke a shape made of (:MOVE X Y), (:LINE X Y), (:CURVE X1 Y1 X2 Y2 X Y) and (:CLOSE)."
  (p:path (surface) steps :fill fill :stroke stroke :weight weight :alpha (fade alpha)))
(defun image (source x y &key width height region nearest (alpha 255))
  "Draw a resource or a PNG file. REGION is X Y WIDTH HEIGHT in its own pixels."
  (multiple-value-bind (w h) (if region (values (third region) (fourth region)) (p:picture-size source))
    (p:picture (surface) source x y (or width (if height (* w (/ height h)) w)) (or height (if width (* h (/ width w)) h))
               :region region :nearest nearest :alpha (fade alpha))))
(defun scene (component x y width height)
  "Show what COMPONENT draws, a running world or a view, in a rectangle."
  (p:scene (surface) component x y width height))

(defmacro with-clip ((x y width height) &body body)
  "Draw and pick only inside a rectangle."
  `(p:with-clip ((surface) ,x ,y ,width ,height) ,@body))
(defun transform-matrix (x y turn scale)
  (destructuring-bind (across &optional (down across)) (if (listp scale) scale (list scale))
    (let* ((angle (* turn pi 1/180)) (c (cos angle)) (s (sin angle)))
      (list (* c across) (* s across) (- (* s down)) (* c down) x y))))
(defmacro with-transform ((&key (x 0) (y 0) (turn 0) (scale 1) (alpha 255)) &body body)
  "Draw and pick in units moved to X and Y, turned by TURN degrees and scaled by a number or a list of two."
  `(p:with-group ((surface) :matrix (transform-matrix ,x ,y ,turn ,scale) :alpha (fade ,alpha)) ,@body))
(defmacro with-part ((key) &body body)
  "Name what BODY draws KEY, for PART-AT to answer."
  `(let ((*part* ,key)) ,@body))

(defgeneric find-sprite (name)
  (:documentation "The sheet's entry for a sprite's name or number.")
  (:method ((name integer)) (aref *sheet* name))
  (:method (name) (or (find name *sheet* :test #'equal :key #'first) (error "Unknown sprite ~S" name))))
(defgeneric sprite (name x y &optional frame scale flip)
  (:documentation "Draw a sprite from the sheet, or a resource. FLIP is 1 for left to right, 2 for top to bottom and 3 for both.")
  (:method (name x y &optional frame (scale 1) (flip 0))
    (destructuring-bind (name count fps frames palette) (find-sprite name)
      (declare (ignore name))
      (loop with rows = (aref frames (mod (or frame (floor (* *tick* fps) 30)) count)) with high = (length rows)
            for row across rows for j from 0
            do (paint-row row palette x (+ y (* scale (if (logbitp 1 flip) (- high j 1) j))) scale (logbitp 0 flip)))))
  (:method ((name symbol) x y &optional frame (scale 1) (flip 0))
    (let ((notes (resource:notes (resource:named name))))
      (multiple-value-bind (w h) (p:picture-size name)
        (let* ((count (getf notes :frames 1)) (wide (/ w count)) (frame (mod (or frame (floor (* *tick* (getf notes :fps 12)) 30)) count)))
          (with-transform (:x (if (logbitp 0 flip) (+ x (* scale wide)) x) :y (if (logbitp 1 flip) (+ y (* scale h)) y)
                           :scale (list (if (logbitp 0 flip) (- scale) scale) (if (logbitp 1 flip) (- scale) scale)))
            (image name 0 0 :region (list (* frame wide) 0 wide h) :nearest t)))))))
(defun paint-row (row palette x y scale flipped)
  (loop with wide = (length row) with start = 0 while (< start wide)
        do (let* ((char (char row start)) (end (or (position char row :start start :test-not #'char=) wide)) (index (digit-char-p char 36)))
             (when index (box (+ x (* scale (if flipped (- wide end) start))) y (* scale (- end start)) scale (nth index palette)))
             (setf start end))))

(defun stage-rows (stage &optional (layer 0)) (aref (fourth (aref *stages* stage)) layer))
(defun cell (stage column row &optional (layer 0))
  "The brush key at COLUMN and ROW of a tile map."
  (char (aref (stage-rows stage layer) row) column))
(defun stage (index &optional (x 0) (y 0) (layer nil))
  "Draw a tile map, or one LAYER of it."
  (destructuring-bind (name size brushes layers) (aref *stages* index)
    (declare (ignore name))
    (loop for rows across layers for i from 0
          when (or (null layer) (= i layer))
            do (loop for row across rows for r from 0
                     do (loop for key across row for c from 0 for brush = (assoc key brushes)
                              when brush do (sprite (second brush) (+ x (* size c)) (+ y (* size r))))))))

(defun setting (name &optional fallback)
  "The value of a setting, or FALLBACK."
  (let ((row (assoc name *settings* :test #'equal))) (if row (second row) fallback)))
(defun held (mask) "True while a button in MASK is down." (logtest *buttons* mask))
(defun pressed (mask) "True in the update a button in MASK went down." (logtest *pressed* mask))
(defun music (index) "Play a track, or -1 for silence." (setf *music* index))
(defun tone (voice midi &optional (gain 80))
  "Play one note. An update can start 64."
  (when (< (length *notes*) 64) (push (list voice midi gain) *notes*)))
(defun effect (name)
  "Play a named effect."
  (let ((entry (assoc name *effects* :test #'equal))) (when entry (apply #'tone (cdr entry)))))

(defclass probe (p:surface)
  ((x :initarg :x :accessor probe-x) (y :initarg :y :accessor probe-y) (found :initform nil :accessor probe-found))
  (:documentation "Draws nothing and remembers the last part drawn over a point."))
(defun part-at (draw x y)
  "The key of the part that the function DRAW leaves on top at X and Y."
  (let ((p:*surface* (make-instance 'probe :x x :y y))) (funcall draw) (probe-found p:*surface*)))

(defun over-p (probe x y w h) (and (<= x (probe-x probe)) (< (probe-x probe) (+ x w)) (<= y (probe-y probe)) (< (probe-y probe) (+ y h))))
(defun touch (probe over) (when (and over *part*) (setf (probe-found probe) *part*)))
(defun near-line-p (probe x y x2 y2 reach)
  (let* ((dx (- x2 x)) (dy (- y2 y)) (long (+ (* dx dx) (* dy dy))) (px (- (probe-x probe) x)) (py (- (probe-y probe) y))
         (at (if (zerop long) 0 (max 0 (min 1 (/ (+ (* px dx) (* py dy)) long))))) (u (- px (* at dx))) (v (- py (* at dy))))
    (<= (+ (* u u) (* v v)) (* reach reach))))
(defun path-lines (steps)
  (let ((lines nil) (x 0) (y 0) (from-x 0) (from-y 0))
    (flet ((to (u v) (push (list x y u v) lines) (setf x u y v)))
      (loop for (name . points) in steps
            do (ecase name
                 (:move (unless (and (= x from-x) (= y from-y)) (push (list x y from-x from-y :gap) lines)) (setf (values x y) (values-list points) from-x x from-y y))
                 (:line (apply #'to points))
                 (:curve (destructuring-bind (a b c d e f) points
                           (loop with x0 = x with y0 = y for i from 1 to 12 for v = (/ i 12) for u = (- 1 v)
                                 do (flet ((bend (p0 p1 p2 p3) (+ (* u u u p0) (* 3 u u v p1) (* 3 u v v p2) (* v v v p3))))
                                      (to (bend x0 a c e) (bend y0 b d f))))))
                 (:close (to from-x from-y))))
      (unless (and (= x from-x) (= y from-y)) (push (list x y from-x from-y :gap) lines)))
    lines))
(defun inside-p (probe lines)
  (let ((winding 0) (px (probe-x probe)) (py (probe-y probe)))
    (loop for (x y x2 y2) in lines
          do (unless (eq (<= y py) (<= y2 py))
               (when (< px (+ x (* (- py y) (/ (- x2 x) (- y2 y))))) (incf winding (if (< y y2) 1 -1)))))
    (/= 0 winding)))

(defmethod p:clear ((s probe)) nil)
(defmethod p:rect ((s probe) x y w h color &optional radius outline alpha)
  (declare (ignore color radius alpha))
  (touch s (and (over-p s x y w h) (or (null outline) (not (over-p s (+ x outline) (+ y outline) (- w (* 2 outline)) (- h (* 2 outline))))))))
(defmethod p:line ((s probe) x y x2 y2 color &optional (weight 1) alpha)
  (declare (ignore color alpha)) (touch s (near-line-p s x y x2 y2 (max 2 (/ weight 2)))))
(defmethod p:circle ((s probe) x y radius color) (declare (ignore color)) (touch s (near-line-p s x y x y radius)))
(defmethod p:path ((s probe) steps &key fill stroke (weight 1) alpha)
  (declare (ignore alpha))
  (let ((lines (path-lines steps)))
    (touch s (or (and fill (inside-p s lines))
                 (and stroke (loop for (x y x2 y2 gap) in lines thereis (and (not gap) (near-line-p s x y x2 y2 (max 2 (/ weight 2))))))))))
(defmethod p:extent ((s probe) text &optional (size 14) face width)
  (declare (ignore face)) (let ((wide (* 6/10 size (length text)))) (if width (values (min wide width) (* 5/4 size (max 1 (ceiling wide width)))) (values wide (* 5/4 size)))))
(defmethod p:text ((s probe) text x y color &key (size 14) face width alpha)
  (declare (ignore color alpha)) (multiple-value-bind (w h) (p:extent s text size face width) (touch s (over-p s x y w h))))
(defmethod p:picture ((s probe) source x y w h &key region nearest alpha) (declare (ignore source region nearest alpha)) (touch s (over-p s x y w h)))
(defmethod p:image ((s probe) pixels x y width height scale) (declare (ignore pixels)) (touch s (over-p s x y (* scale width) (* scale height))))
(defmethod p:scene ((s probe) component x y w h) (declare (ignore component)) (touch s (over-p s x y w h)))
(defmethod p:drop-shadow ((s probe) x y w h radius color &key dx dy blur spread inset) (declare (ignore x y w h radius color dx dy blur spread inset)) nil)
(defmethod p:gradient ((s probe) x y w h angle stops &optional radius) (declare (ignore angle stops radius)) (touch s (over-p s x y w h)))
(defmethod p:call-with-clip ((s probe) x y w h function) (when (over-p s x y w h) (funcall function)))
(defun call-moved (probe x y function)
  (let ((old-x (probe-x probe)) (old-y (probe-y probe)))
    (setf (probe-x probe) x (probe-y probe) y)
    (unwind-protect (funcall function) (setf (probe-x probe) old-x (probe-y probe) old-y))))
(defmethod p:call-with-group ((s probe) matrix alpha function)
  (declare (ignore alpha))
  (destructuring-bind (a b c d e f) (or matrix '(1 0 0 1 0 0))
    (let ((area (- (* a d) (* b c))) (x (- (probe-x s) e)) (y (- (probe-y s) f)))
      (unless (zerop area) (call-moved s (/ (- (* d x) (* c y)) area) (/ (- (* a y) (* b x)) area) function)))))
(defmethod p:call-with-stage ((s probe) x y w h columns rows nearest function)
  (declare (ignore nearest))
  (let ((scale (min (/ w columns) (/ h rows))))
    (call-moved s (/ (- (probe-x s) x (/ (- w (* columns scale)) 2)) scale) (/ (- (probe-y s) y (/ (- h (* rows scale)) 2)) scale)
                (lambda () (p:with-clip (s 0 0 columns rows) (funcall function))))))
