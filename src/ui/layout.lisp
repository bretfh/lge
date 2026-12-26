(defpackage #:lisp-graphics/ui/layout
  (:use #:cl)
  (:local-nicknames (#:font #:lisp-graphics/ui/metrics) (#:s #:lisp-graphics/ui/property)
                    (#:wid #:lisp-graphics/ui/widget))
  (:documentation "Place a tree of widgets and find what is under a point.

MEASURE-CONTENT answers how large a widget's inside wants to be. ARRANGE-CONTENT
places children inside it and specializes on the DISPLAY value, so a new kind of
layout is one method. Both read the widget's style: the box model, flex and grid
work as they do in CSS, with every size including its border and padding, and
children clipped unless OVERFLOW says otherwise.

ARRANGE answers whole logical pixels. WALK-VISIBLE gives painting and input the
same rectangles in the same order.")
  (:export #:placed #:placedp #:placed-node #:placed-values #:placed-x #:placed-y #:placed-w
           #:placed-h #:placed-children #:placed-lines #:placed-extent #:placed-scroll #:content-box
           #:arrange #:hit #:walk #:insidep #:measure-content #:arrange-children #:arrange-content #:takes-input-p
           #:place-child #:walk-visible #:rectangle #:intersection-of #:contains-point-p
           #:paint #:deliver #:typeface #:text-width #:*font* #:*clip*
           #:grouped #:groupedp #:*matrix* #:map-point #:invert #:map-rectangle
           #:+directions+ #:+aligns+ #:+justifies+ #:+pointers+))
(in-package #:lisp-graphics/ui/layout)

(defparameter +directions+ '(:row :column :row-reverse :column-reverse))
(defparameter +aligns+ '(:start :center :end :stretch))
(defparameter +justifies+ '(:start :center :end :space-between :space-around :space-evenly))
(defparameter +pointers+ '(:none :take))

(defvar *font* nil)
(defvar *scroll* nil)
(defvar *placed* nil)

(defstruct (placed (:constructor %placed (node values children)))
  node values (x 0) (y 0) (w 0) (h 0) children lines sizes (extent 0) (scroll 0))
(defun placedp (x) (placed-p x))

(defun one-of (value choices node what)
  (unless (or (null value) (member value choices))
    (error "widget ~a is ~s and ~a is one of ~{~s~^ ~}"
           (or (wid:widget-id node) (wid:node-tag node)) value what choices))
  value)
(defun takes-input-p (node)
  (not (eq :none (one-of (wid:widget-pointer node) +pointers+ node "a pointer state"))))

(defun build (node)
  (let ((values (wid:node-values node)))
    (unless (wid:node-appearance node)
      (one-of (wid:widget-dir node) +directions+ node "a direction")
      (one-of (wid:widget-align node) +aligns+ node "an alignment")
      (one-of (wid:widget-justify node) +justifies+ node "a justification"))
    (%placed node values
             (loop for child in (wid:node-children node)
                   for placed = (build child)
                   unless (eq :none (s:value (placed-values placed) :display)) collect placed))))

;;; Boxes

(defmacro with-edges ((values whole) &body body)
  `(let* ((edge-left (+ (s:used-or (s:value ,values :padding-left) ,whole 0) (s:used-or (s:value ,values :border-left-width) ,whole 0)))
          (edge-right (+ (s:used-or (s:value ,values :padding-right) ,whole 0) (s:used-or (s:value ,values :border-right-width) ,whole 0)))
          (edge-top (+ (s:used-or (s:value ,values :padding-top) ,whole 0) (s:used-or (s:value ,values :border-top-width) ,whole 0)))
          (edge-bottom (+ (s:used-or (s:value ,values :padding-bottom) ,whole 0) (s:used-or (s:value ,values :border-bottom-width) ,whole 0))))
     (declare (ignorable edge-left edge-right edge-top edge-bottom))
     ,@body))

(defun margin (p side whole) (s:used-or (s:value (placed-values p) side) whole 0))
(defun margins (p rowp whole)
  (if rowp (+ (margin p :margin-left whole) (margin p :margin-right whole))
      (+ (margin p :margin-top whole) (margin p :margin-bottom whole))))
(defun absolutep (p) (eq :absolute (s:value (placed-values p) :position)))
(defun flowing (p) (remove-if #'absolutep (placed-children p)))
(defun limited (size values low high whole)
  (max 0 (s:used-or (s:value values low) whole 0) (min size (s:used-or (s:value values high) whole size))))

(defun typeface (values)
  (format nil "~A~:[~; Bold~]~:[~; Italic~]" (s:value values :font-family) (>= (s:value values :font-weight) 600)
          (eq :italic (s:value values :font-style))))
(defun text-width (font text values)
  (+ (font:measure font text :size (s:value values :font-size) :face (typeface values))
     (* (length text) (s:value values :letter-spacing))))
(defun line-size (font values)
  (let ((height (s:value values :line-height)))
    (or (s:used height (s:value values :font-size))
        (font:line-height font :size (s:value values :font-size) :face (typeface values)))))

(defgeneric measure-content (node font width children)
  (:documentation "Return the natural content width, height and optional text lines."))
(defgeneric measure-children (display p width))
(defmethod measure-content ((node wid:node) font width children)
  (declare (ignore children))
  (let ((text (wid:node-text node)) (values (wid:node-values node)))
    (if (and text (null (wid:node-children node)))
        (let ((lines (if (eq :nowrap (s:value values :white-space))
                         (uiop:split-string text :separator '(#\Newline))
                         (font:wrap font text width :size (s:value values :font-size) :face (typeface values)))))
          (values (loop for line in lines maximize (ceiling (text-width font line values)))
                  (ceiling (* (length lines) (line-size font values))) lines))
        (measure-children (s:value values :display) *placed* width))))
(defmethod measure-content :before ((node wid:label) font width children)
  (declare (ignore width children))
  (unless font
    (error "the label ~a has to be measured and ARRANGE was given no font" (or (wid:widget-id node) "with no id"))))

(defun measure (p width &key across down (height nil))
  "The border box P wants in WIDTH by HEIGHT. ACROSS and DOWN are sizes already decided for it."
  (let ((key (list width height across down)))
    (destructuring-bind (w h lines)
        (or (cdr (assoc key (placed-sizes p) :test #'equal))
            (let ((sizes (measure-box p width height across down)))
              (push (cons key sizes) (placed-sizes p))
              sizes))
      (setf (placed-w p) w (placed-h p) h (placed-lines p) lines)
      (values w h))))

(defun measure-box (p width height across down)
  (let ((v (placed-values p)))
    (with-edges (v width)
      (let* ((outside (eq :content-box (s:value v :box-sizing)))
             (sides (+ edge-left edge-right)) (ends (+ edge-top edge-bottom)) (ratio (s:value v :aspect-ratio))
             (w (or across (let ((given (s:used (s:value v :width) width))) (when given (limited (+ given (if outside sides 0)) v :min-width :max-width width)))))
             (h (or down (let ((given (s:used (s:value v :height) height))) (when given (limited (+ given (if outside ends 0)) v :min-height :max-height height)))))
             (w (or w (and ratio h (* h ratio)))) (h (or h (and ratio w (/ w ratio))))
             (room (limited (or w width) v :min-width :max-width width)))
        (multiple-value-bind (wide high lines)
            (let ((*placed* p)) (measure-content (placed-node p) *font* (max 0 (- (or w room) sides)) (placed-children p)))
          (list (or w (limited (+ wide sides) v :min-width :max-width width))
                (or h (limited (+ high ends) v :min-height :max-height height))
                lines))))))

;;; Flex

(defstruct item placed (main 0) (cross 0) (grow 0) (shrink 0) (outer 0) (low 0) high)

(defun growing (p rowp) (eq :grow (s:value (placed-values p) (if rowp :width :height))))
(defun alignment (p values)
  (let ((own (s:value (placed-values p) :align-self))) (if (eq own :auto) (s:value values :align-items) own)))
(defun fills-p (p values rowp)
  "Does P take the whole size across the direction?"
  (let ((size (s:value (placed-values p) (if rowp :height :width))))
    (or (eq size :grow) (and (eq size :auto) (eq :stretch (alignment p values))))))

(defun measure-item (p values rowp width height)
  (let* ((v (placed-values p)) (room (if rowp width height))
         (basis (s:used (s:value v :flex-basis) room)))
    (if rowp (measure p width :height height)
        (measure p width :height height :across (when (fills-p p values nil) (max 0 (- width (margins p t width))))))
    (make-item :placed p :main (or basis (if rowp (placed-w p) (placed-h p))) :cross (if rowp (placed-h p) (placed-w p))
               :grow (max (s:value v :flex-grow) (if (growing p rowp) 1 0)) :shrink (max (s:value v :flex-shrink) (if (growing p rowp) 1 0))
               :outer (margins p rowp width)
               :low (s:used-or (s:value v (if rowp :min-width :min-height)) room 0)
               :high (s:used (s:value v (if rowp :max-width :max-height)) room))))

(defun flex-lines (items room gap wrap)
  (if (not (and wrap room)) (list items)
      (loop with lines = nil with line = nil with spent = 0
            for item in items for size = (+ (item-main item) (item-outer item))
            do (when (and line (> (+ spent gap size) room)) (push (nreverse line) lines) (setf line nil spent 0))
               (incf spent (+ size (if line gap 0))) (push item line)
            finally (return (nreverse (if line (cons (nreverse line) lines) lines))))))

(defun line-main (line gap) (+ (* gap (max 0 (1- (length line)))) (loop for item in line sum (+ (item-main item) (item-outer item)))))

(defun flex-line (line room gap)
  (loop with free-items = line
        for free = (- room (line-main line gap))
        for weigh = (if (plusp free) #'item-grow (lambda (item) (* (item-shrink item) (item-main item))))
        for total = (loop for item in free-items sum (funcall weigh item))
        until (or (zerop free) (zerop total))
        do (let ((held nil) (free (if (plusp free) (if (< total 1) (* free total) free) free)))
             (dolist (item free-items)
               (let* ((wanted (+ (item-main item) (floor (* free (funcall weigh item)) total)))
                      (size (max 0 (item-low item) (min wanted (or (item-high item) wanted)))))
                 (unless (= size wanted) (push item held))
                 (setf (item-main item) size)))
             (if held (setf free-items (set-difference free-items held)) (return)))))

(defun measure-across (item values rowp width height)
  (when rowp
    (measure (item-placed item) width :across (item-main item) :height height)
    (setf (item-cross item) (placed-h (item-placed item))))
  (+ (item-cross item) (margins (item-placed item) (not rowp) width)))

(defun flex-parts (p width height)
  "The lines of a flex container and the size of each across its direction."
  (let* ((values (placed-values p)) (direction (s:value values :flex-direction))
         (rowp (member direction '(:row :row-reverse))) (room (if rowp width height))
         (gap (s:used-or (s:value values (if rowp :column-gap :row-gap)) room 0))
         (kids (flowing p))
         (items (mapcar (lambda (kid) (measure-item kid values rowp width height))
                        (if (member direction '(:row-reverse :column-reverse)) (reverse kids) kids)))
         (lines (if items (flex-lines items room gap (eq :wrap (s:value values :flex-wrap))))))
    (when room (dolist (line lines) (flex-line line room gap)))
    (values lines (loop for line in lines collect (loop for item in line maximize (measure-across item values rowp width height)))
            rowp gap (s:used-or (s:value values (if rowp :row-gap :column-gap)) width 0))))

(defun definite-width-p (p) (or (realp (s:value (placed-values p) :width)) (eq :grow (s:value (placed-values p) :width))))

(defmethod measure-children ((display (eql :flex)) p width)
  (multiple-value-bind (lines across rowp gap between) (flex-parts p width nil)
    (let ((wide (loop for line in lines maximize (line-natural line gap rowp width)))
          (high (+ (reduce #'+ across) (* between (max 0 (1- (length across)))))))
      (if rowp (values (or wide 0) high)
          (values (if (rest lines) high
                      (or (loop for kid in (flowing p) maximize (+ (measure kid width) (margins kid t width))) 0))
                  (or wide 0))))))
(defun line-natural (line gap rowp width)
  "How long LINE is before anything in it grew."
  (if rowp
      (+ (* gap (1- (length line)))
         (loop for item in line for p = (item-placed item)
               sum (+ (item-outer item)
                      (if (plusp (item-grow item))
                          (or (s:used (s:value (placed-values p) :flex-basis) width) (measure p width))
                          (item-main item)))))
      (line-main line gap)))

(defun spread (mode free count)
  "Where a line starts and what is added between its items."
  (let ((free (max 0 free)))
    (ecase mode
      (:start (values 0 0)) (:center (values (floor free 2) 0)) (:end (values free 0))
      (:space-between (values 0 (if (> count 1) (/ free (1- count)) 0)))
      (:space-around (values (/ free count 2) (/ free count)))
      (:space-evenly (values (/ free (1+ count)) (/ free (1+ count)))))))

(defgeneric arrange-content (display p x y width height)
  (:documentation "Place the children of P in its content box. Specialize DISPLAY to add a kind of layout."))
(defgeneric arrange-children (node placed x y width height))

(defun automatic-p (p side) (eq :auto (s:value (placed-values p) side)))
(defun place-across (p rowp mode start size room)
  (let* ((before (if rowp :margin-top :margin-left)) (after (if rowp :margin-bottom :margin-right))
         (free (max 0 (- room size (margins p (not rowp) room)))))
    (+ start (margin p before room)
       (cond ((and (automatic-p p before) (automatic-p p after)) (floor free 2)) ((automatic-p p before) free) ((automatic-p p after) 0)
             (t (case mode (:center (floor free 2)) (:end free) (t 0)))))))

(defmethod arrange-content ((display (eql :flex)) p x y width height)
  (multiple-value-bind (lines across rowp gap between) (flex-parts p width height)
    (let* ((values (placed-values p)) (main (if rowp width height)) (at-across (if rowp y x)))
      (unless (eq :wrap (s:value values :flex-wrap)) (setf across (list (if rowp height width))))
      (loop for line in lines for depth in across do
        (let* ((free (- main (line-main line gap)))
               (autos (loop for item in line for kid = (item-placed item)
                            sum (count-if (lambda (side) (automatic-p kid side)) (if rowp '(:margin-left :margin-right) '(:margin-top :margin-bottom)))))
               (share (if (and (plusp autos) (plusp free)) (/ free autos) 0)))
          (multiple-value-bind (start extra) (if (plusp autos) (values 0 0) (spread (s:value values :justify-content) free (length line)))
            (let ((at (+ (if rowp x y) start)))
              (dolist (item line)
                (let* ((kid (item-placed item)) (size (item-main item))
                       (cross (if (fills-p kid values rowp)
                                  (limited (max 0 (- depth (margins kid (not rowp) width))) (placed-values kid)
                                           (if rowp :min-height :min-width) (if rowp :max-height :max-width) depth)
                                  (item-cross item)))
                       (off (place-across kid rowp (alignment kid values) at-across cross depth))
                       (before (if rowp :margin-left :margin-top)) (after (if rowp :margin-right :margin-bottom)))
                  (incf at (+ (margin kid before width) (if (automatic-p kid before) share 0)))
                  (if rowp (place-child kid at off size cross) (place-child kid off at cross size))
                  (incf at (+ size gap extra (margin kid after width) (if (automatic-p kid after) share 0)))))))
          (incf at-across (+ depth between)))))))

;;; Grid

(defun grid-cells (kids columns)
  "Give each child a column, a row and spans, filling rows in order."
  (let ((taken (make-hash-table :test 'equal)) (row 0) (column 0))
    (flet ((free-p (c r wide high)
             (loop for i below wide always (loop for j below high never (gethash (list (+ c i) (+ r j)) taken)))))
      (loop for kid in kids for v = (placed-values kid)
            collect
            (destructuring-bind ((c wide) (r high)) (list (s:value v :grid-column) (s:value v :grid-row))
              (let* ((wide (min wide columns)) (c (when c (min (1- (if (minusp c) (+ columns 2 c) c)) (- columns wide)))) (r (when r (1- r))))
                (unless (and c r)
                  (let ((x (or c (if r 0 column))) (y (or r row)))
                    (loop until (and (<= (+ x wide) columns) (free-p x y wide high))
                          do (cond (c (incf y)) ((<= (+ x wide 1) columns) (incf x)) (r (error "Row ~D of the grid is full" (1+ r))) (t (setf x 0) (incf y))))
                    (unless (or c r) (setf row y column (+ x wide)))
                    (setf c x r y)))
                (dotimes (i wide) (dotimes (j high) (setf (gethash (list (+ c i) (+ r j)) taken) t)))
                (list kid c r wide high)))))))

(defun track-sizes (tracks natural room gap)
  "Sizes for TRACKS in ROOM. NATURAL answers what the content of track N wants."
  (labels ((low (track n) (cond ((eq track :auto) (funcall natural n))
                                ((and (consp track) (eq :minmax (first track))) (low (second track) n))
                                ((fr track) 0)
                                (t (s:used-or track room (funcall natural n)))))
           (fr (track) (cond ((atom track) nil) ((eq :fr (first track)) (second track)) ((eq :minmax (first track)) (fr (third track)))))
           (high (track) (when (and (consp track) (eq :minmax (first track)) (not (fr track)))
                           (if (eq :auto (third track)) nil (s:used (third track) room)))))
    (let* ((sizes (loop for track in tracks for n from 0 collect (if (and (fr track) (null room)) (funcall natural n) (low track n))))
           (spent (* gap (max 0 (1- (length tracks))))))
      (when room
        (loop for track in tracks for cell on sizes for limit = (high track)
              for free = (- room spent (reduce #'+ sizes))
              when (and limit (plusp free) (< (car cell) limit)) do (incf (car cell) (min free (- limit (car cell)))))
        (let ((flexible (loop for track in tracks for n from 0 when (fr track) collect n)) (autos (count :auto tracks)) (left (- room spent (reduce #'+ sizes))))
          (when (and (null flexible) (plusp autos) (plusp left))
            (loop for track in tracks for cell on sizes when (eq :auto track) do (incf (car cell) (/ left autos))))
          (loop while flexible
                do (let* ((free (- room spent (loop for size in sizes for n from 0 unless (member n flexible) sum size)))
                          (total (loop for n in flexible sum (fr (nth n tracks))))
                          (small (loop for n in flexible when (> (nth n sizes) (floor (* (max 0 free) (fr (nth n tracks))) (max 1 total))) collect n)))
                     (if small (setf flexible (set-difference flexible small))
                         (progn (dolist (n flexible) (setf (nth n sizes) (floor (* (max 0 free) (fr (nth n tracks))) (max 1 total)))) (return)))))))
      sizes)))

(defun track-span (sizes from count gap) (+ (* gap (1- count)) (loop for n from from below (+ from count) sum (or (nth n sizes) 0))))
(defun track-start (sizes n gap) (+ (* gap n) (loop for size in sizes repeat n sum size)))

(defun grid-parts (p width height definite)
  (let* ((v (placed-values p)) (columns (or (s:value v :grid-template-columns) '((:fr 1))))
         (across (s:used-or (s:value v :column-gap) width 0)) (down (s:used-or (s:value v :row-gap) height 0))
         (cells (grid-cells (flowing p) (length columns)))
         (given (s:value v :grid-template-rows))
         (rows (loop for n below (max (length given) (loop for (nil nil r nil high) in cells maximize (+ r high) into last finally (return (or last 0))))
                     collect (or (nth n given) :auto)))
         (widths (track-sizes columns (lambda (n) (loop for (kid c nil wide) in cells when (and (= c n) (= wide 1))
                                                        maximize (+ (measure kid width) (margins kid t width)) into most finally (return (or most 0))))
                              (when definite width) across)))
    (flet ((cell-height (cell)
             (destructuring-bind (kid c r wide high) cell
               (declare (ignore r high))
               (let ((room (max 0 (- (track-span widths c wide across) (margins kid t width)))))
                 (measure kid room :height height :across (unless (realp (s:value (placed-values kid) :width)) room))
                 (+ (placed-h kid) (margins kid nil width))))))
      (let ((heights (track-sizes rows (lambda (n) (loop for cell in cells when (and (= n (third cell)) (= 1 (fifth cell))) maximize (cell-height cell) into most finally (return (or most 0))))
                                  height down)))
        (dolist (cell cells)
          (when (> (fifth cell) 1)
            (let ((short (- (cell-height cell) (track-span heights (third cell) (fifth cell) down))) (last (+ (third cell) (fifth cell) -1)))
              (when (and (plusp short) (eq :auto (nth last rows))) (incf (nth last heights) short)))))
        (values cells widths heights across down)))))

(defmethod measure-children ((display (eql :grid)) p width)
  (multiple-value-bind (cells widths heights across down) (grid-parts p width nil (definite-width-p p))
    (declare (ignore cells))
    (values (track-span widths 0 (length widths) across) (track-span heights 0 (length heights) down))))
(defmethod arrange-content ((display (eql :grid)) p x y width height)
  (multiple-value-bind (cells widths heights across down) (grid-parts p width height t)
    (loop for (kid c r wide high) in cells do
      (let* ((v (placed-values kid)) (room (track-span widths c wide across)) (tall (track-span heights r high down))
             (fills (fills-p kid (placed-values p) t))
             (w (if (realp (s:value v :width)) (s:value v :width) (max 0 (- room (margins kid t width))))))
        (measure kid w :across w :height tall)
        (let ((h (if fills (max 0 (- tall (margins kid nil width))) (placed-h kid))))
          (place-child kid (place-across kid nil :start (+ x (track-start widths c across)) w room)
                       (place-across kid t (alignment kid (placed-values p)) (+ y (track-start heights r down)) h tall) w h))))))
(defmethod measure-children ((display (eql :none)) p width) (declare (ignore p width)) (values 0 0))
(defmethod arrange-content ((display (eql :none)) p x y width height) (declare (ignore p x y width height)))

;;; Placement

(defun whole (n) (floor (+ n 1/2)))
(defun content-box (p &optional (x (placed-x p)) (y (placed-y p)) (w (placed-w p)) (h (placed-h p)))
  (with-edges ((placed-values p) w)
    (values (+ x edge-left) (+ y edge-top) (max 0 (- w edge-left edge-right)) (max 0 (- h edge-top edge-bottom)))))

(defun place-child (p x y w h)
  (let* ((v (placed-values p)) (moved (not (absolutep p)))
         (x (if moved (+ x (offset v :left :right w)) x)) (y (if moved (+ y (offset v :top :bottom h)) y)))
    (setf (placed-x p) (whole x) (placed-y p) (whole y)
          (placed-w p) (- (whole (+ x w)) (whole x)) (placed-h p) (- (whole (+ y h)) (whole y)))
    (when (and (placed-lines p) (not (eq :nowrap (s:value v :white-space)))) (measure p w :across w :down h)
      (setf (placed-w p) (- (whole (+ x w)) (whole x)) (placed-h p) (- (whole (+ y h)) (whole y))))
    (arrange-children (placed-node p) p (placed-x p) (placed-y p) (placed-w p) (placed-h p))
    p))
(defun offset (values before after whole)
  (let ((first (s:used (s:value values before) whole)) (last (s:used (s:value values after) whole))) (or first (if last (- last) 0))))

(defun place-absolute (p kid)
  (let* ((v (placed-values kid)) (values (placed-values p))
         (left (+ (placed-x p) (s:used-or (s:value values :border-left-width) nil 0))) (top (+ (placed-y p) (s:used-or (s:value values :border-top-width) nil 0)))
         (wide (- (placed-w p) (- left (placed-x p)) (s:used-or (s:value values :border-right-width) nil 0)))
         (tall (- (placed-h p) (- top (placed-y p)) (s:used-or (s:value values :border-bottom-width) nil 0))))
    (flet ((side (name whole) (s:used (s:value v name) whole))
           (filling (size a b whole edges)
             (cond ((eq size :grow) (max 0 (- whole edges (or a 0) (or b 0)))) ((and a b (eq size :auto)) (max 0 (- whole a b edges))))))
      (let ((a (side :left wide)) (b (side :right wide)) (c (side :top tall)) (d (side :bottom tall)))
        (measure kid wide :height tall :across (filling (s:value v :width) a b wide (margins kid t wide))
                          :down (filling (s:value v :height) c d tall (margins kid nil wide)))
        (let ((w (placed-w kid)) (h (placed-h kid)))
          (place-child kid (+ left (margin kid :margin-left wide) (cond (a) (b (- wide b w (margins kid t wide))) (t 0)))
                       (+ top (margin kid :margin-top wide) (cond (c) (d (- tall d h (margins kid nil wide))) (t 0))) w h))))))

(defmethod arrange-children ((node wid:node) p x y w h)
  (when (placed-children p)
    (multiple-value-bind (left top wide tall) (content-box p x y w h)
      (when (flowing p) (arrange-content (s:value (placed-values p) :display) p left top wide tall))
      (dolist (kid (placed-children p)) (when (absolutep kid) (place-absolute p kid)))
      (when (eq :scroll (s:value (placed-values p) :overflow)) (scroll-children p))))
  p)

(defun scroll-children (p)
  (let* ((v (placed-values p))
         (end (loop for kid in (placed-children p) maximize (+ (placed-y kid) (placed-h kid) (margin kid :margin-bottom nil)))))
    (setf (placed-extent p) (+ (- end (placed-y p)) (s:used-or (s:value v :padding-bottom) nil 0) (s:used-or (s:value v :border-bottom-width) nil 0))
          (placed-scroll p) (if *scroll* (funcall *scroll* p) 0))
    (unless (zerop (placed-scroll p))
      (dolist (kid (placed-children p)) (walk kid (lambda (each) (decf (placed-y each) (placed-scroll p))))))))

(defun arrange (node &key font (x 0) (y 0) (width 0) (height 0) scroll)
  "Place NODE and everything in it from X Y in WIDTH by HEIGHT logical pixels.
FONT measures text. SCROLL answers how far a scrolling widget has moved."
  (let ((*font* font) (*scroll* scroll) (p (build node)))
    (measure p width :height height
                     :across (when (eq :grow (s:value (placed-values p) :width)) width)
                     :down (when (eq :grow (s:value (placed-values p) :height)) height))
    (place-child p x y (placed-w p) (placed-h p))))

;;; Rectangles

(defun insidep (p x y)
  (and (<= (placed-x p) x) (< x (+ (placed-x p) (placed-w p)))
       (<= (placed-y p) y) (< y (+ (placed-y p) (placed-h p)))))
(defun rectangle (p) (list (placed-x p) (placed-y p) (placed-w p) (placed-h p)))
(defun intersection-of (a b)
  (destructuring-bind (x y w h) a
    (destructuring-bind (u v i j) b
      (let ((l (max x u)) (top (max y v)) (r (min (+ x w) (+ u i))) (bot (min (+ y h) (+ v j))))
        (when (and (< l r) (< top bot)) (list l top (- r l) (- bot top)))))))
(defun contains-point-p (rect x y)
  (destructuring-bind (a b w h) rect (and (<= a x) (< x (+ a w)) (<= b y) (< y (+ b h)))))

;;; Transforms. A matrix is the six numbers A B C D E F of CSS.

(defvar *matrix* nil)
(defvar *clip* nil)
(defun multiply (m n)
  (destructuring-bind (a b c d e f) m
    (destructuring-bind (g h i j k l) n
      (list (+ (* a g) (* c h)) (+ (* b g) (* d h)) (+ (* a i) (* c j)) (+ (* b i) (* d j)) (+ (* a k) (* c l) e) (+ (* b k) (* d l) f)))))
(defun map-point (matrix x y)
  (if matrix (destructuring-bind (a b c d e f) matrix (values (+ (* a x) (* c y) e) (+ (* b x) (* d y) f))) (values x y)))
(defun invert (matrix)
  (destructuring-bind (a b c d e f) matrix
    (let ((size (- (* a d) (* b c))))
      (unless (zerop size)
        (list (/ d size) (/ (- b) size) (/ (- c) size) (/ a size) (/ (- (* c f) (* d e)) size) (/ (- (* b e) (* a f)) size))))))
(defun map-rectangle (matrix rect)
  (if (null matrix) rect
      (destructuring-bind (x y w h) rect
        (loop for (u v) in `((,x ,y) (,(+ x w) ,y) (,x ,(+ y h)) (,(+ x w) ,(+ y h)))
              for (a b) = (multiple-value-list (map-point matrix u v))
              minimize a into left maximize a into right minimize b into top maximize b into bottom
              finally (return (list left top (- right left) (- bottom top)))))))
(defun matrix-of (p)
  (let* ((steps (s:value (placed-values p) :transform)) (w (placed-w p)) (h (placed-h p))
         (cx (+ (placed-x p) (/ w 2))) (cy (+ (placed-y p) (/ h 2))) (matrix (list 1 0 0 1 cx cy)))
    (loop for (name a b) in steps do
      (setf matrix (multiply matrix (ecase name
                                      (:translate (list 1 0 0 1 (s:used-or a w 0) (s:used-or b h 0)))
                                      (:scale (list a 0 0 b 0 0))
                                      (:rotate (let ((angle (* a pi 1/180))) (list (cos angle) (sin angle) (- (sin angle)) (cos angle) 0 0)))))))
    (multiply matrix (list 1 0 0 1 (- cx) (- cy)))))

(defun groupedp (p)
  (let ((v (placed-values p))) (or (s:value v :transform) (< (s:value v :opacity) 1))))
(defgeneric grouped (backend placed matrix function)
  (:documentation "Paint what FUNCTION paints as one picture, moved by MATRIX and faded by the opacity of PLACED.")
  (:method (backend placed matrix function) (declare (ignore backend placed matrix)) (funcall function)))

(defun in-order (children)
  (if (loop for kid in children always (zerop (s:value (placed-values kid) :z-index))) children
      (stable-sort (copy-list children) #'< :key (lambda (kid) (s:value (placed-values kid) :z-index)))))

(defun inner-clip (p clip)
  (let ((v (placed-values p)))
    (if (eq :visible (s:value v :overflow)) clip
        (let ((left (s:used-or (s:value v :border-left-width) nil 0)) (top (s:used-or (s:value v :border-top-width) nil 0)))
          (intersection-of clip (list (+ (placed-x p) left) (+ (placed-y p) top)
                                      (- (placed-w p) left (s:used-or (s:value v :border-right-width) nil 0))
                                      (- (placed-h p) top (s:used-or (s:value v :border-bottom-width) nil 0))))))))

(defun walk-visible (placed visit &optional (clip (rectangle placed)) parent backend after)
  "Visit in paint order. VISIT receives placement, clipped bounds and parent,
and returns the parent value to pass to children. AFTER is called when they are done."
  (flet ((walk (clip)
           (let* ((visible (intersection-of (rectangle placed) clip)) (*clip* clip)
                  (next (if visible (funcall visit placed visible parent) parent)) (inside (inner-clip placed clip)))
             (when inside
               (dolist (child (in-order (placed-children placed)))
                 (walk-visible child visit inside next backend after)))
             (when (and visible after) (funcall after placed visible)))))
    (if (groupedp placed)
        (let* ((own (when (s:value (placed-values placed) :transform) (matrix-of placed)))
               (back (when own (invert own)))
               (*matrix* (if own (if *matrix* (multiply *matrix* own) own) *matrix*)))
          (when (or back (null own))
            (grouped backend placed own (lambda () (walk (map-rectangle back clip))))))
        (walk clip))))

(defgeneric paint (node backend placed bounds)
  (:documentation "Emit a widget into BACKEND. BOUNDS is the visible part of PLACED."))
(defgeneric deliver (node scene placed event)
  (:documentation "Return true when the widget consumes a normalized input event.")
  (:method ((node wid:node) scene placed event)
    (declare (ignore scene placed event)) nil))

(defun hit (p x y)
  "The front widget under X Y that names a message, or NIL."
  (let ((found nil))
    (walk-visible p (lambda (placed bounds parent)
                      (declare (ignore parent))
                      (let ((node (placed-node placed)))
                        (when (and (wid:widget-on node) (takes-input-p node)
                                   (multiple-value-bind (x y) (if *matrix* (map-point (invert *matrix*) x y) (values x y))
                                     (contains-point-p bounds x y)))
                          (setf found placed)))))
    found))

(defun walk (p function)
  "Call FUNCTION on P and everything under it, parents before children."
  (funcall function p)
  (dolist (k (placed-children p)) (walk k function))
  p)
