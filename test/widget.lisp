(require :asdf)
(asdf:load-system :stage)

(defpackage #:lisp-graphics/test/widget
  (:use #:cl)
  (:local-nicknames (#:frame #:lisp-graphics/wire/frame)
                    (#:font #:lisp-graphics/gl/font)
                    (#:gl-layout #:lisp-graphics/gl/layout)
                    (#:geometry #:lisp-graphics/gl/mesh)
                    (#:pass #:lisp-graphics/gl/pass)
                    (#:glyph #:lisp-graphics/gl/text)
                    (#:wid #:lisp-graphics/ui/widget)
                    (#:place #:lisp-graphics/ui/layout)
                    (#:draw #:lisp-graphics/ui/draw)
                    (#:ui #:lisp-graphics/ui/screen)))
(in-package #:lisp-graphics/test/widget)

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

(defvar *font* (progn (font:built-in) (font:named font:+built-in+))
  "The engine's own alphabet: an advance of six, a line of ten. Every number
below was worked out by hand against those two.")

(defun rect (p)
  (list (place:placed-x p) (place:placed-y p)
        (place:placed-w p) (place:placed-h p)))

(defun kid (p n) (nth n (place:placed-children p)))

(defun found (p x y)
  (let ((hit (place:hit p x y)))
    (and hit (wid:widget-arg (place:placed-node hit)))))

(defun names (symbols) (mapcar #'symbol-name symbols))

(check "a widget knows its own props and the shared ones"
       (and (equal (names wid:+props+) (names (subseq (wid:props-of "box") 0
                                                      (length wid:+props+))))
            (equal '("TEXT" "SIZE" "WRAP") (names (wid:own-props-of "label")))
            (equal '("PASS" "REGION") (names (wid:own-props-of "image")))
            (null (wid:own-props-of "box"))
            (subsetp '("box" "control" "image" "label" "region") (wid:widgets) :test #'equal)))


(check "an undeclared prop does not compile"
       (let* ((quiet (make-broadcast-stream))
              (*error-output* quiet)
              (*standard-output* quiet))
         (multiple-value-bind (fn warned failed)
             (compile nil '(lambda () (lisp-graphics/ui/widget:box :nope 1)))
           (declare (ignore fn failed))
           (and warned
                (handler-case (progn (apply #'wid:box '(:nope 1)) nil)
                  (error () t))
                (multiple-value-bind (fn warned)
                    (compile nil '(lambda () (lisp-graphics/ui/widget:box :gap 1)))
                  (declare (ignore fn))
                  (null warned))))))

(check "a widget may not redeclare a prop every widget already carries"
       (handler-case (progn (macroexpand-1 '(wid:defwidget bad gap)) nil)
         (error () t)))

(check "every prop the declaration knows has a reader"
       (every (lambda (tag)
                (every (lambda (prop)
                         (or (fboundp (wid:reader-of tag prop))
                             (fail "widget ~a declares ~a and nothing reads it"
                                   tag prop)))
                       (wid:props-of tag)))
              (wid:widgets)))

(defparameter +consumers+
  '("src/ui/widget.lisp" "src/ui/style.lisp" "src/ui/layout.lisp" "src/ui/draw.lisp" "src/ui/screen.lisp"
    "src/ui.lisp" "src/ui/components.lisp" "src/ui/tables.lisp" "src/ui/runtime.lisp" "src/ui/input.lisp" "src/ui/presentation.lisp"
    "native/application/application.lisp")
  "The files that lay a tree out, draw it and hit-test it: everything a prop can
be consumed by.")

(defun code-of (path)
  "PATH with the contents of every string literal blanked out.

The blanking is the whole point of the check below. Without it a prop nothing
reads is answered by the docstring that promised it would be, which is exactly
the reassurance that is worth nothing."
  (with-open-file (in (merge-pathnames path (root)))
    (let ((out (make-string-output-stream))
          (in-string nil))
      (loop :for line := (read-line in nil nil)
            :while line
            :do (loop :with i := 0
                      :while (< i (length line))
                      :for c := (char line i)
                      :do (cond ((and in-string (char= c #\\)) (incf i))
                                ((char= c #\") (setf in-string (not in-string))
                                               (write-char #\Space out))
                                (t (write-char (if in-string #\Space c) out)))
                          (incf i))
                (write-char #\Newline out))
      (get-output-stream-string out))))

(check "every prop the declaration knows is read by the side that draws"
       (let ((text (format nil "~{~a~}" (mapcar #'code-of +consumers+)))
             (missed '()))
         (dolist (tag (wid:widgets))
           (dolist (prop (wid:props-of tag))
             (let ((reader (string-downcase (symbol-name (wid:reader-of tag prop)))))
               (unless (search reader text :test #'char-equal)
                 (pushnew (list tag prop reader) missed :test #'equal)))))
         (when missed
           (fail "declared and never read by ~{~a~^, ~}: ~s" +consumers+ missed))
         (null missed)))

(check "the check can still see a prop nothing reads"
       (let ((text (format nil "~{~a~}" (mapcar #'code-of +consumers+))))
         (not (search "widget-nonesuch" text :test #'char-equal))))

(defvar *nested*
  (place:arrange
   (wid:box :id "root" :dir :column :pad 4 :gap 2 :w 100 :h 40
            :children
            (list (wid:box :id "top" :h 10 :w :grow)
                  (wid:box :id "row" :dir :row :h :grow :w :grow :gap 6 :pad 3
                           :children (list (wid:box :id "l" :w 20 :h :grow)
                                           (wid:box :id "r" :w :grow :h :grow)))))
   :font *font* :width 320 :height 180)
  "Worked out by hand before it was run.

The root is 100 by 40 with a padding of 4, so its content box is 92 by 32 at
4,4, and its two children are stacked down it with a gap of 2. TOP is 10 tall
and grows across, so it is 92 by 10 at 4,4. ROW takes what is left of the main
axis -- 32 less 10 less the gap of 2 is 20 -- and starts at 4 + 10 + 2 = 16, so
it is 92 by 20 at 4,16.

ROW pads by 3, so its own content box is 86 by 14 at 7,19, and its children run
across it with a gap of 6. L is 20 wide and grows down, so it is 20 by 14 at
7,19. R takes what is left across -- 86 less 20 less the gap of 6 is 60 -- and
starts at 7 + 20 + 6 = 33, so it is 60 by 14 at 33,19. Its right edge is 93,
which is 7 + 86, so the row is exactly filled.")

(check "a fixed root is the size it said it was"
       (equal '(0 0 100 40) (rect *nested*)))

(check "a child grows into what the fixed ones left, along the direction"
       (and (equal '(4 4 92 10) (rect (kid *nested* 0)))
            (equal '(4 16 92 20) (rect (kid *nested* 1)))))

(check "nested boxes offset by their parent's origin and padding"
       (and (equal '(7 19 20 14) (rect (kid (kid *nested* 1) 0)))
            (equal '(33 19 60 14) (rect (kid (kid *nested* 1) 1)))))

(check "a row's children fill it exactly"
       (let ((r (kid (kid *nested* 1) 1))
             (row (kid *nested* 1)))
         (= (+ (place:placed-x r) (place:placed-w r))
            (+ (place:placed-x row) (place:placed-w row) -3))))

(defvar *centred*
  (place:arrange
   (wid:box :id "outer" :w 100 :h 50 :dir :column :align :center :justify :center
            :children (list (wid:box :id "mid" :w 40 :h 10)))
   :font *font* :width 320 :height 180)
  "By hand: 100 by 50 with no padding, one child 40 by 10. Down the column there
are 40 pixels left over and :CENTER halves them, so y is 20. Across it there are
60 left over and :CENTER halves them, so x is 30.")

(check "align and justify centre a child in the room left over"
       (equal '(30 20 40 10) (rect (kid *centred* 0))))

(check "end puts a child against the far side of both axes"
       (let ((p (place:arrange
                 (wid:box :w 100 :h 50 :dir :column :align :end :justify :end
                          :children (list (wid:box :w 40 :h 10)))
                 :font *font* :width 320 :height 180)))
         (equal '(60 40 40 10) (rect (kid p 0)))))

(check "stretch makes a child as wide as the box across the direction"
       (let ((column (place:arrange
                      (wid:box :w 100 :h 50 :pad 5 :dir :column :align :stretch
                               :children (list (wid:box :h 10)))
                      :font *font* :width 320 :height 180))
             (row (place:arrange
                   (wid:box :w 100 :h 50 :pad 5 :dir :row :align :stretch
                            :children (list (wid:box :w 10)))
                   :font *font* :width 320 :height 180)))
         (and (equal '(5 5 90 10) (rect (kid column 0)))
              (equal '(5 5 10 40) (rect (kid row 0))))))

(defvar *wrapped*
  (place:arrange
   (wid:box :id "panel" :w 80 :pad 4 :dir :column
            :children (list (wid:label :id "cap" :text "AB CD EF GH IJ" :wrap t)))
   :font *font* :width 320 :height 180)
  "By hand, at an advance of six and a line of ten: the panel is 80 wide and
pads by 4, so the label is offered 72. Every word here is two glyphs, which is
12, and a space is 6. AB is 12; AB CD is 30; AB CD EF is 48; AB CD EF GH is 66;
adding IJ would be 84, which is over 72, so the break goes there. Two lines, the
widest of them 11 glyphs, which is 66 wide and 20 tall. The panel has no height
of its own, so it is 20 + 8 = 28 tall, and the label sits at 4,4.")

(check "text in a box wraps to the box"
       (equal '("AB CD EF GH" "IJ") (place:placed-lines (kid *wrapped* 0))))

(check "a wrapped label measures to the lines the engine chose"
       (and (equal '(4 4 66 20) (rect (kid *wrapped* 0)))
            (equal '(0 0 80 28) (rect *wrapped*))))

(check "a label that is not asked to wrap keeps its own breaks and no others"
       (let ((p (place:arrange (wid:label :text "AB CD EF GH IJ") :font *font*
                               :width 20 :height 20)))
         (and (equal '("AB CD EF GH IJ") (place:placed-lines p))
              (equal '(0 0 84 10) (rect p)))))

(check "a label with no font is an error that names the label"
       (handler-case (progn (place:arrange (wid:label :id "cap" :text "x")
                                           :width 100 :height 100)
                            nil)
         (error (e) (search "cap" (princ-to-string e)))))

(defvar *menu*
  (place:arrange
   (wid:box :id "menu" :w 100 :h 30 :pad 5 :dir :row :gap 5
            :children (list (wid:box :id "one" :on "press" :arg "one" :w 30 :h 20)
                            (wid:box :id "two" :on "press" :arg "two" :w 30 :h 20)
                            (wid:box :id "inert" :w 20 :h 20)))
   :font *font* :width 320 :height 180)
  "By hand: content box 90 by 20 at 5,5, three children across it with gaps of
5. ONE is 30 wide at x=5, TWO is 30 wide at x=5+30+5=40, INERT is 20 wide at
x=40+30+5=75, and 75+20 is 95, which is 5+90.")

(check "the buttons land where they were worked out to"
       (and (equal '(5 5 30 20) (rect (kid *menu* 0)))
            (equal '(40 5 30 20) (rect (kid *menu* 1)))
            (equal '(75 5 20 20) (rect (kid *menu* 2)))))

(check "a click inside a button's rect finds it"
       (and (equal "one" (found *menu* 10 10))
            (equal "two" (found *menu* 45 10))
            (equal "one" (found *menu* 5 5))
            (equal "one" (found *menu* 34 24))))

(check "a click a pixel outside a button's rect does not find it"
       (and (null (found *menu* 35 10))
            (null (found *menu* 4 10))
            (null (found *menu* 5 4))
            (null (found *menu* 10 25))))

(check "a widget with no on is never found by a hit test"
       (and (null (found *menu* 80 10))
            (null (found *menu* 50 25))
            (null (place:hit *menu* 80 10))))

(check "a widget that declines the pointer is not found and its children still are"
       (let ((p (place:arrange
                 (wid:box :id "layer" :w 100 :h 100 :pointer :none
                          :on "dismiss" :arg "layer" :pad 10
                          :children (list (wid:box :id "in" :w 20 :h 20
                                                   :on "press" :arg "in")))
                 :font *font* :width 320 :height 180)))
         (and (null (found p 5 5))
              (equal "in" (found p 15 15)))))

(check "the same layer takes the pointer when it does not decline it"
       (let ((p (place:arrange
                 (wid:box :id "layer" :w 100 :h 100 :on "dismiss" :arg "layer"
                          :pad 10
                          :children (list (wid:box :id "in" :w 20 :h 20
                                                   :on "press" :arg "in")))
                 :font *font* :width 320 :height 180)))
         (and (equal "layer" (found p 5 5))
              (equal "in" (found p 15 15)))))

(check "a press on an inert caption finds the button under it"
       (let ((p (place:arrange
                 (wid:box :id "button" :on "press" :arg "go" :pad 2
                          :children (list (wid:label :text "GO")))
                 :font *font* :width 320 :height 180)))
         (equal "go" (found p 5 5))))

(check "the draw side names a layout, a mesh and a rows layout that are declared"
       (progn (draw:declare-ui)
              (and (gl-layout:named draw:+panel-layout+)
                   (gl-layout:named draw:+rows-layout+)
                   (geometry:named draw:+quad-mesh+)
                   (= 36 (gl-layout:stride (gl-layout:named draw:+rows-layout+)))
                   (= 20 (gl-layout:stride
                          (gl-layout:named draw:+panel-layout+))))))

(check "a box with a background is one panel row and a label is one row a glyph"
       (let ((b (draw:batch)))
         (draw:pack b
                    (place:arrange
                     (wid:box :id "p" :bg '(0.0 0.0 0.0 1.0) :pad 2
                              :children (list (wid:label :text "HI THERE")))
                     :font *font* :width 100 :height 100)
                    *font*)
         (let ((panel (find "ui-panel" (draw:batch-entries b)
                            :key #'draw:entry-pass :test #'string=))
               (text (find "ui-text" (draw:batch-entries b)
                           :key #'draw:entry-pass :test #'string=)))
           (and panel text
                (= 1 (draw:entry-count panel))
                (= 7 (draw:entry-count text))))))

(defclass counter-scene (lisp-graphics/ui/runtime:ui-scene) ())
(defmethod lisp-graphics/ui/runtime:view ((scene counter-scene) host)
  (lisp-graphics/ui/runtime:button "increment" "Add" :add :w :grow))
(defmethod lisp-graphics/ui/runtime:action ((scene counter-scene) host verb arg)
  (assert (eq verb :add))
  (incf (lisp-graphics/ui/runtime:app-value host)))
(check "one scene responds identically on the headless and atlas hosts"
       (let ((scene (make-instance 'counter-scene))
             (out (draw:make-atlas-backend :font *font*)))
         (flet ((exercise (backend)
                  (let ((host (lisp-graphics/ui/runtime:make-app :scene scene :backend backend :value 0)))
                    (lisp-graphics/core:mount scene host)
                    (unwind-protect
                         (progn
                           (lisp-graphics/core:drive scene)
                           (lisp-graphics/core:drive scene :events '((:down 5 5) (:up 5 5)))
                           (assert (= 1 (lisp-graphics/ui/runtime:app-value host)))
                           (lisp-graphics/ui/runtime:snapshot host))
                      (lisp-graphics/core:unmount scene)))))
           (and (equal (exercise (make-instance 'lisp-graphics/core:headless)) (exercise out))
                (= 2 (length (draw:frames-of (draw:atlas-backend-batch out))))))))

(check "shared controls preserve independent scroll state for each viewer"
       (let ((screen-name "virtual-list"))
         (ui:screen screen-name :font *font* :width 120 :height 64
                    :tree (lisp-graphics/ui/runtime:virtual-list
                           "items" 100 20
                           (lambda (index)
                             (lisp-graphics/ui/runtime:button (format nil "row-~D" index) "HI" :choose
                                             :arg index :w :grow :h 20))
                           :w :grow))
         (unwind-protect
              (let* ((screen (ui:named screen-name))
                     (alice (ui:input screen '(:wheel 10 10 -1) "alice"))
                     (bob (ui:input screen '(:move 10 10) "bob")))
                (and (plusp (getf (first alice) :scroll))
                     (zerop (getf (first bob) :scroll))
                     (eq (ui:pressed 5 5 "alice") :choose)
                     (equal (nth-value 2 (ui:pressed 5 5 "bob")) "row-0")
                     (not (equal (nth-value 2 (ui:pressed 5 5 "alice")) "row-0"))))
           (ui:forget-owner "alice") (ui:forget-owner "bob") (ui:forget screen-name))))

(check "a declared screen answers a draw list a pass at a time"
       (progn
         (ui:screen "probe-menu"
                    :tree (wid:box :id "p" :bg '(0.0 0.0 0.0 1.0) :pad 2
                                   :children (list (wid:label :text "HI")))
                    :font *font* :width 320 :height 180)
         (let ((frames (ui:frames)))
           (and (= 2 (length frames))
                (every (lambda (f) (string= "draws" (frame:frame-type f))) frames)))))

(check "a screen that is forgotten takes its rows off the browser"
       (progn
         (ui:forget "probe-menu")
         (let ((frames (ui:frames)))
           (and (= 2 (length frames))
                (every (lambda (f) (zerop (frame:read-of "draws" "instances" f)))
                       frames)
                (null (ui:frames))))))

(check "pressed answers the message, the argument and the id"
       (progn
         (ui:screen "probe-press"
                    :tree (wid:box :id "menu" :w 100 :h 30 :pad 5 :dir :row :gap 5
                                   :children
                                   (list (wid:box :id "one" :on "press" :arg "a"
                                                  :w 30 :h 20)
                                         (wid:box :id "two" :on "press" :arg "b"
                                                  :w 30 :h 20)))
                    :font *font* :width 320 :height 180)
         (multiple-value-bind (on arg which) (ui:pressed 45 10)
           (prog1 (and (equal "press" on) (equal "b" arg) (equal "two" which)
                       (null (ui:pressed 200 100)))
             (ui:forget "probe-press")
             (ui:frames)))))

(defun middle-of (laid id)
  "The middle of the widget called ID, in the pixels it was laid out in."
  (let ((found nil))
    (place:walk laid (lambda (p)
                       (when (equal id (wid:widget-id (place:placed-node p)))
                         (setf found p))))
    (unless found (error "nothing in this tree is called ~a" id))
    (list (+ (place:placed-x found) (floor (place:placed-w found) 2))
          (+ (place:placed-y found) (floor (place:placed-h found) 2)))))

(check "the game's own menu lays out inside its target and its buttons are found"
       (let ((menu (place:arrange (stage:menu-tree) :font *font*
                                  :width 320 :height 180)))
         (and (equal '(0 0 320 180) (rect menu))
              (destructuring-bind (x y) (middle-of menu "orbit")
                (equal "orbit" (found menu x y)))
              (null (place:hit menu 300 20))
              (destructuring-bind (x y) (middle-of menu "note")
                (null (place:hit menu x y))))))

(check "the game converts a canvas press into its target's pixels"
       (progn
         (stage:declare-menu)
         (destructuring-bind (x y) (middle-of (ui:placed-of (ui:named "menu"))
                                              "orbit")
           (multiple-value-bind (on arg)
               (stage:pressed-at (* x (/ 1280 320)) (* y (/ 720 180)))
             (prog1 (and (equal "menu" on) (equal "orbit" arg)
                         (null (nth-value 0 (stage:pressed-at 1200 100))))
               (ui:forget "menu")
               (ui:frames))))))

(check "the grab frame is declared in both directions"
       (and (frame:frame-declared-p "grab")
            (eq t (frame:read-of "grab" "lock" (lisp-graphics/wire/view:grab :lock t)))
            (null (frame:read-of "grab" "lock" (lisp-graphics/wire/view:grab :lock nil)))))

(check "a game's own widget lands in the game's own package"
       (let ((tag "probe-gauge"))
         (eval '(lisp-graphics/ui/widget:defwidget probe-gauge value))
         (and (wid:declaredp tag)
              (equal '("VALUE") (names (wid:own-props-of tag)))
              (fboundp (wid:reader-of tag (first (wid:own-props-of tag))))
              (eq (find-package '#:lisp-graphics/test/widget)
                  (symbol-package (wid:reader-of tag
                                                 (first (wid:own-props-of tag)))))
              (eq (find-package '#:lisp-graphics/ui/widget)
                  (symbol-package (wid:reader-of tag (first wid:+props+)))))))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
