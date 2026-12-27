(in-package #:lisp-graphics/studio/native)

(defun art-tab (editor key label)
  (ui:button label :id (title "art-tab-~(~A~)" key) :value key :on-activate :art-tab
             :style (if (eq key (art-inspector editor)) :selected :button) :width :grow))

(defmethod ui:handle-action ((editor drawing-editor) (verb (eql :art-tab)) event)
  (setf (art-inspector editor) (ui:event-value event))
  (ui:scroll-to editor "drawing-settings" 0))

(defun art-group (editor layer)
  (let ((name (art-setting layer :group)))
    (if name (loop for l in (getf (contents editor) :layers) when (equal name (art-setting l :group)) collect l)
        (list layer))))

(defun art-layer-bounds (editor layer)
  (let ((data (contents editor)))
    (destructuring-bind (left top w h) (mapcar (lambda (key) (getf layer key)) '(:x :y :width :height))
      (if (member (getf layer :kind) '(:rectangle :ellipse :text))
          (let ((box (getf (getf layer :options) :path-box)))
            (if box (list (+ left (first box)) (+ top (second box)) (third box) h) (list left top w h)))
          (let ((spans (ui:composite (list* :layers (list (list* :visible t :clip nil :opacity 100 layer)) data))))
            (if (null spans) (list left top w h)
                (let ((x (reduce #'min spans :key #'first)) (y (reduce #'min spans :key #'second)))
                  (list x y (- (loop for (a b c) in spans maximize (+ a c)) x)
                        (- (loop for (a b c d) in spans maximize (+ b d)) y)))))))))

(defun align-art (editor layers axis fraction)
  (let* ((index (if (eq axis :x) 0 1))
         (bounds (mapcar (lambda (layer) (art-layer-bounds editor layer)) layers))
         (size (getf (contents editor) (if (eq axis :x) :width :height))))
    (flet ((start (b) (nth index b)) (span (b) (nth (+ index 2) b)))
      (let ((a (if (rest bounds) (reduce #'min bounds :key #'start) 0))
            (b (if (rest bounds) (loop for box in bounds maximize (+ (start box) (span box))) size)))
        (cond (fraction
               (loop for layer in layers for box in bounds do
                 (incf (getf layer axis) (- (round (+ a (* fraction (- b a (span box))))) (start box)))))
              (t
               (unless (>= (length layers) 3) (error "Group at least three layers to distribute."))
               (let ((gap (/ (- b a (reduce #'+ bounds :key #'span)) (1- (length bounds)))) (at a))
                 (loop for (layer . box) in (stable-sort (mapcar #'cons layers bounds) #'< :key (lambda (p) (start (cdr p))))
                       do (incf (getf layer axis) (- (round at) (start box))) (incf at (+ gap (span box)))))))))))

(defmethod ui:handle-action ((editor drawing-editor) (verb (eql :art-group)) event)
  (let* ((layer (editable-layer editor)) (layers (getf (contents editor) :layers))
         (members (art-group editor layer)) (value (ui:event-value event)))
    (dolist (l members) (editable-layer editor (getf l :id)))
    (cond ((consp value) (apply #'align-art editor members value))
          ((stringp value)
           (unless (plusp (length value)) (error "Name this group."))
           (dolist (l members) (setf (getf (getf l :options) :group) value)))
          (t
           (ecase value
             (:pair
              (let* ((index (position layer layers)) (other (nth (if (zerop index) 1 (1- index)) layers)))
                (unless other (error "Add another layer first."))
                (editable-layer editor (getf other :id))
                (let ((group (or (art-setting other :group) (title "Group ~D" (1+ index)))))
                  (setf (getf (getf layer :options) :group) group (getf (getf other :options) :group) group))))
             (:ungroup (dolist (l members) (remf (getf l :options) :group)))
             (:leave (remf (getf layer :options) :group))
             (:toggle (let ((visible (not (getf layer :visible)))) (dolist (l members) (setf (getf l :visible) visible))))
             (:adjust
              (dolist (l members)
                (dolist (key '(:light :contrast :chroma :effect))
                  (setf (getf (getf l :options) key) (art-setting layer key (if (eq key :effect) :none 0)))))))))
    (keep-contents editor)))

(defun art-arrange-controls (editor layer)
  (unless layer (return-from art-arrange-controls (studio-copy "Add a layer to arrange it.")))
  (let* ((group (art-setting layer :group)) (layers (getf (contents editor) :layers))
         (groups (remove-duplicates (loop for l in layers for name = (art-setting l :group) when name collect name) :test #'equal)))
    (flet ((button (label key value)
             (ui:button label :id (title "art-~A" key) :on-activate :art-group :value value :width :grow)))
      (studio-scroll "art-layout"
        (list (studio-section "Group" (when group (title "~D layers" (length (art-group editor layer)))))
              (when group (ui:text-field group :id "art-group-name" :on-commit :art-group :width :grow))
              (if group (db-row (button "Leave" "leave" :leave) (button "Ungroup" "ungroup" :ungroup)
                                (button (if (getf layer :visible) "Hide" "Show") "visible" :toggle))
                  (db-row (button "Group pair" "pair" :pair)
                          (when groups (ui:choice (loop for g in groups collect (list g g)) "Join group"
                                                  :id "art-join" :on-change :art-setting :subject :group :width :grow))))
              (studio-section "Align" (if group "Within group" "To page"))
              (db-row (button "Left" "left" '(:x 0)) (button "Center" "center" '(:x 1/2)) (button "Right" "right" '(:x 1)))
              (db-row (button "Top" "top" '(:y 0)) (button "Middle" "middle" '(:y 1/2)) (button "Bottom" "bottom" '(:y 1)))
              (when (and group (> (length (art-group editor layer)) 2)) (db-row (button "Space across" "space-x" '(:x nil)) (button "Space down" "space-y" '(:y nil))))
              (when (member (getf layer :kind) '(:rectangle :ellipse))
                (art-option layer :combine '((:normal "Separate shapes") (:union "Union with shape below")
                                             (:subtract "Cut from shape below") (:intersect "Intersect with shape below")
                                             (:exclude "Exclude overlap")) :normal))
              (studio-section "Adjustments")
              (art-slider layer :light "Light" 0 -100 100 "%")
              (art-slider layer :contrast "Contrast" 0 -100 100 "%")
              (art-slider layer :chroma "Saturation" 0 -100 100 "%")
              (art-option layer :effect '((:none "No effect") (:negative "Negative") (:mono "Monochrome")
                                          (:sepia "Sepia") (:poster "Posterize")) :none)
              (when group (button "Apply adjustments to group" "adjust" :adjust)))))))

(defun guide-snap (data axis value snap scale)
  (if (= 1 snap) (round value)
      (let ((best (* snap (round value snap))) (distance (/ 7 scale)))
        (loop for (direction at) in (getf (getf data :page) :guides)
              when (and (eq direction axis) (<= (abs (- value at)) distance))
                do (setf best at distance (abs (- value at))))
        best)))

(defun draw-art-guides (data scale)
  (let ((page (getf data :page)) (ink (ui:ink :accent)))
    (loop for (axis n) in (getf page :guides) do
      (if (eq axis :x)
          (canvas:line n 0 n (getf data :height) ink 210 (/ scale))
          (canvas:line 0 n (getf data :width) n ink 210 (/ scale))))
    (loop for (name x y w h) in (getf page :boards) do
      (canvas:path (list (list :move x y) (list :line (+ x w) y) (list :line (+ x w) (+ y h))
                         (list :line x (+ y h)) '(:close)) :stroke ink :weight (/ scale))
      (canvas:text name x (- y (/ 18 scale)) ink (/ 1.5 scale)))))

(defun pin-reference (editor file)
  (unless (assoc file (drawing-images editor) :test #'equal) (error "Choose a project image."))
  (multiple-value-bind (rgba w h) (drawing-image-bytes file)
    (unless (<= (* w h) 16777216) (error "Choose a reference up to 16 megapixels."))
    (let ((pixels (make-array (length rgba) :element-type '(unsigned-byte 8))) (colors (make-hash-table)))
      (loop for i from 0 below (length rgba) by 4 for a = (aref rgba (+ i 3)) do
        (dotimes (k 3) (setf (aref pixels (+ i k)) (round (* a (aref rgba (+ i (- 2 k)))) 255)))
        (setf (aref pixels (+ i 3)) a)
        (when (> a 128)
          (let ((color (loop for k below 3 sum (ash (logand #xf0 (aref rgba (+ i k))) (* 8 (- 2 k))))))
            (incf (gethash color colors 0)))))
      (let ((keys (sort (loop for k being the hash-keys of colors collect k) #'> :key (lambda (k) (gethash k colors)))))
        (setf (art-reference editor) (list pixels w h file (subseq keys 0 (min 8 (length keys)))))))))

(defun draw-art-reference (editor data left top scale stage)
  (let ((mode (art-reference-mode editor)))
    (when (and (art-reference editor) (eq stage (if (eq mode :under) :under :over)))
      (destructuring-bind (pixels w h file palette) (art-reference editor)
        (declare (ignore file palette))
        (let* ((page-w (* scale (getf data :width))) (page-h (* scale (getf data :height)))
               (factor (* (/ (art-reference-zoom editor) 100) (min (/ page-w w) (/ page-h h))))
               (x (+ left (/ (- page-w (* factor w)) 2) (if (eq mode :beside) (+ 12 page-w) 0)))
               (y (+ top (/ (- page-h (* factor h)) 2))))
          (canvas:with-transform (:alpha (round (* 255 (art-reference-opacity editor)) 100))
            (cffi:with-pointer-to-vector-data (ptr pixels) (p:image p:*surface* ptr x y w h factor))))))))

(defun wheel-rgb (x y value)
  (let* ((angle (mod (* 3 (/ (atan (float y 1d0) (float (if (and (zerop x) (zerop y)) 1 x) 1d0)) pi)) 6))
         (s (min 1 (sqrt (+ (* x x) (* y y))))) (high (* 2.55d0 value)) (low (* high (- 1 s)))
         (middle (+ low (* (- high low) (- 1 (abs (- (mod angle 2) 1)))))))
    (multiple-value-bind (r g b)
        (case (floor angle)
          (0 (values high middle low)) (1 (values middle high low)) (2 (values low high middle))
          (3 (values low middle high)) (4 (values middle low high)) (t (values high low middle)))
      (logior (ash (round r) 16) (ash (round g) 8) (round b)))))

(defun draw-art-wheel (editor)
  (multiple-value-bind (w h) (ui:drawing-size)
    (let ((r (* .48 (min w h))))
      (loop for j from (- (floor r)) to (floor r) by 3 do
        (loop for i from (- (floor r)) to (floor r) by 3 when (<= (+ (* i i) (* j j)) (* r r)) do
          (canvas:box (+ (/ w 2) i) (+ (/ h 2) j) 3 3 (wheel-rgb (/ i r) (/ j r) (art-wheel-value editor))))))))

(defmethod ui:handle-action ((editor drawing-editor) (verb (eql :art-wheel)) event)
  (destructuring-bind (phase x y &rest args) (ui:event-value event)
    (declare (ignore phase args))
    (destructuring-bind (a b w h) (ui:bounds editor "art-hue")
      (declare (ignore a b))
      (let ((r (* .48 (min w h))))
        (setf (drawing-ink editor) (wheel-rgb (/ (- x (/ w 2)) r) (/ (- y (/ h 2)) r) (art-wheel-value editor)))))))

(defmethod ui:handle-action ((editor drawing-editor) (verb (eql :art-page)) event)
  (let ((data (contents editor)) (v (ui:event-value event)) (key (ui:event-subject event)))
    (case key
      (:reference (pin-reference editor v))
      (:mode (setf (art-reference-mode editor) v))
      (:dim (setf (art-reference-opacity editor) (drawing-input event 0 100)))
      (:zoom (setf (art-reference-zoom editor) (drawing-input event 10 400)))
      (:wheel (setf (art-wheel-value editor) (drawing-input event 0 100)))
      (:board (setf (drawing-selection editor) (cons :rectangle (rest v))))
      (t
       (case v
         (:unpin (setf (art-reference editor) nil) (return-from ui:handle-action))
         (:take (setf (getf (getf data :page) :palette) (fifth (art-reference editor))))
         (:save
          (when (>= (length (getf (getf data :page) :palette)) 32) (error "The palette holds 32 colours."))
          (pushnew (drawing-ink editor) (getf (getf data :page) :palette)))
         (:remove (setf (getf (getf data :page) :palette) (remove (drawing-ink editor) (getf (getf data :page) :palette))))
         ((:x :y)
          (let ((max (getf data (if (eq v :x) :width :height))))
            (push (list v (floor max 2)) (getf (getf data :page) :guides))))
         (:new
          (let* ((mask (or (drawing-selection editor) (error "Select an artboard region first.")))
                 (boards (getf (getf data :page) :boards))
                 (name (loop for n from 1 for label = (title "Board ~D" n)
                             unless (assoc label boards :test #'equal) return label)))
            (push (list name
                        (second mask) (third mask) (fourth mask) (fifth mask)) (getf (getf data :page) :boards))))
         (t (ecase key
              (:delete-guide (setf (getf (getf data :page) :guides) (remove v (getf (getf data :page) :guides) :count 1 :test #'equal)))
              (:delete-board (setf (getf (getf data :page) :boards) (remove v (getf (getf data :page) :boards) :test #'equal))))))
       (keep-contents editor)))))

(defmethod ui:handle-action ((editor drawing-editor) (verb (eql :art-position)) event)
  (let* ((data (contents editor)) (page (getf data :page))
         (guide (nth (ui:event-subject event) (getf page :guides))))
    (setf (second guide) (drawing-input event 0 (getf data (if (eq :x (first guide)) :width :height))))
    (keep-contents editor)))

(defun art-page-controls (editor data)
  (let ((page (getf data :page)) (images (drawing-images editor)) (ref (art-reference editor)))
    (flet ((button (label key)
             (ui:button label :id (title "art-~(~A~)" key) :on-activate :art-page :value key :width :grow :height 32))
           (field (name key current low high unit)
             (db-row (studio-text name "subtle body" 98)
                     (ui:number-field current :id (title "art-~(~A~)" key) :on-change :art-page
                                      :subject key :low low :high high :step 1 :unit unit :width :grow))))
      (studio-scroll "art-page"
        (append
          (list (studio-section "Guides" "Snap with Grid")
                (db-row (button "+ Vertical" :x) (button "+ Horizontal" :y)
                        (drawing-option-button :snap "Snap" (drawing-snap editor))))
          (loop for guide in (getf page :guides) for i from 0 for vertical = (eq :x (first guide)) collect
            (db-row (studio-text (if vertical "Vertical" "Horizontal") "subtle body" 90)
                    (ui:number-field (second guide) :id (title "guide-~D" i) :on-change :art-position :subject i
                                     :low 0 :high (getf data (if vertical :width :height)) :step 1 :unit "px" :width :grow)
                    (ui:button "Remove" :id (title "guide-remove-~D" i) :on-activate :art-page :subject :delete-guide :value guide :width 86)))
          (list (studio-section "Artboards")
                (button "Add selection as artboard" :new))
          (loop for board in (getf page :boards) for i from 1 collect
            (db-row (ui:button (first board) :id (title "board-~D" i) :on-activate :art-page :subject :board :value board :width :grow)
                    (ui:button "Remove" :id (title "board-remove-~D" i) :on-activate :art-page :subject :delete-board :value board :width 86)))
          (when images
            (list (studio-section "Reference")
                  (ui:choice images (if ref (fourth ref) "Pin an image") :id "art-reference" :on-change :art-page :subject :reference :width :grow)))
          (when ref
            (list (ui:choice '((:beside "Beside page") (:under "Under page") (:compare "Compare on top")) (art-reference-mode editor)
                             :id "art-mode" :on-change :art-page :subject :mode :width :grow)
                  (field "Opacity" :dim (art-reference-opacity editor) 0 100 "%")
                  (field "Zoom" :zoom (art-reference-zoom editor) 10 400 "%")
                  (db-row (button "Take palette" :take) (button "Unpin" :unpin))))
          (list (studio-section "Palette")
                (db-row (studio-chip (drawing-ink editor) 28) (button "Save color" :save) (button "Remove" :remove)))
          (loop for inks on (getf page :palette) by (lambda (list) (nthcdr 8 list)) collect
            (apply #'db-row (loop for ink in inks repeat 8
              collect (ui:button (studio-chip ink 24) :id (title "palette-~X" ink) :on-activate :drawing-color
                                 :value ink :style :quiet :width :grow :accessible-name (title "Use #~6,'0X" ink)))))
          (list (ui:surface (lambda () (draw-art-wheel editor)) :id "art-hue" :height 150 :width :grow
                            :on-pointer :art-wheel :accessible-name "Hue and saturation")
                (field "Brightness" :wheel (art-wheel-value editor) 0 100 "%")))))))
