(defpackage #:lisp-graphics/gl/text
  (:use #:cl)
  (:local-nicknames (#:blob #:lisp-graphics/wire/blob)
                    (#:layout #:lisp-graphics/gl/layout)
                    (#:geometry #:lisp-graphics/gl/mesh)
                    (#:font #:lisp-graphics/gl/font))
  (:documentation "A string as instance rows, and the quad they are drawn
against.

A TEXT PASS NEEDS NO NEW WIRE FRAME AND NO CLIENT CHANGE, and that is the whole
shape of this file. A DRAWS frame already names a pass, a mesh, an instance
count, a layout and a blob of rows; a glyph is a quad with a rectangle of atlas
on it; so text is a unit quad drawn once per glyph against rows this file packs.
Everything below is a game writing bytes against a declared layout, which is
what examples/stage already does by hand for its cubes.

ONE GLYPH IS ONE ROW AND A SPACE IS NO ROW AT ALL. A glyph with no ink has a
rectangle of no size, so the pen moves and nothing is drawn: a line of forty
characters with seven spaces in it is thirty three quads. It matters more than
it looks, because the alternative is a transparent quad per space, blended,
sorted and discarded, in the pass that runs last and covers the screen.

TEXT SPACE HAS Y GROWING DOWNWARD AND ONE CONVENTION SERVES BOTH KINDS OF PASS.
A row carries a rectangle in text space and a rectangle of atlas, and nothing
about where that text space IS: a screen-space shader divides by the resolution
and a world-space shader multiplies by a right vector and a down vector, and the
same rows feed either. That is why this file does not decide between them --
a pass already decides what it draws into and what it multiplies by, and a
second answer here would be one that could disagree with it.

THE ATLAS RECTANGLE IS WHOLE TEXELS DIVIDED ONCE, BY LISP-GRAPHICS/GL/FONT AND NOT HERE.
Nothing in this file computes a UV. horror-lge computed one at the call site
from a fraction while the sheet was laid out with FLOOR, and three digits over a
door came out as five thin scratches; a packer that recomputed the rectangle it
was handed would be the same bug in a new place.")
  (:export #:+quad-layout+ #:+rows-layout+ #:+quad-mesh+
           #:declare-text #:text-rows #:stride))
(in-package #:lisp-graphics/gl/text)

(defparameter +quad-layout+ "text-quad")
(defparameter +rows-layout+ "text-rows")
(defparameter +quad-mesh+ "text-quad")

(defparameter +corners+
  '((0.0 0.0) (1.0 0.0) (1.0 1.0) (0.0 1.0))
  "The unit quad, top left first, going round. Top left FIRST because text space
grows downward: corner y of zero is the top of the glyph and the top of its
rectangle in the atlas, so one MIX in a shader turns a corner into a texture
coordinate and no shader has to flip anything.")

(defparameter +winding+ '(0 1 2 0 2 3))

(defun declare-text (&key (quad +quad-mesh+) (vertex +quad-layout+)
                       (rows +rows-layout+))
  "Declare the two layouts and the one mesh every text pass shares.

ONE QUAD FOR EVERY STRING IN THE GAME. The vertex buffer is four corners and
never changes; what a string is lives entirely in its instance rows, which is
what makes a caption a re-send of a few hundred bytes rather than of geometry.

Idempotent, and safe to call from a game's SETUP beside its own declarations.
Redeclaring a layout replaces it, and the mesh is written under the layout it
names, so the order here is the order the client needs them in."
  (layout:layout vertex '(corner 2 :f32))
  (layout:layout rows
                 '(rect 4 :f32)
                 '(uv 4 :f32)
                 '(tint 4 :u8 :normalise t))
  (let ((verts (make-array 0 :element-type '(unsigned-byte 8)
                             :adjustable t :fill-pointer 0))
        (indices (make-array 6 :element-type '(unsigned-byte 32)
                               :initial-contents +winding+)))
    (dolist (corner +corners+)
      (blob:f32-into verts (first corner))
      (blob:f32-into verts (second corner)))
    (geometry:mesh quad
                   :layout vertex
                   :verts (coerce verts '(simple-array (unsigned-byte 8) (*)))
                   :indices indices
                   :bounds (list 0.0 0.0 0.0 1.0 1.0 0.0)))
  quad)

(defun stride (&optional (rows +rows-layout+))
  "How many octets one glyph's row is, derived from the declared layout and
written down nowhere. horror-lge's stride of fourteen was written down in three
places with a test whose only job was catching them drift apart."
  (let ((l (or (layout:named rows)
               (error "layout ~a is not declared; DECLARE-TEXT declares it and ~
                       has to run before a string can be packed"
                      rows))))
    (layout:stride l)))

(defun %tint (out colour)
  (dotimes (i 4)
    (vector-push-extend (min 255 (max 0 (round (* 255 (elt colour i))))) out)))

(defun %row (out g x y w h colour clip)
  (let ((u (font:glyph-u0 g)) (v (font:glyph-v0 g))
        (s (font:glyph-u1 g)) (t1 (font:glyph-v1 g)))
    (when clip
      (destructuring-bind (l top width height) clip
        (let ((a (max l x)) (b (max top y))
              (r (min (+ l width) (+ x w))) (bottom (min (+ top height) (+ y h))))
          (unless (and (< a r) (< b bottom)) (return-from %row nil))
          (psetf u (+ u (* (- s u) (/ (- a x) w)))
                 v (+ v (* (- t1 v) (/ (- b y) h)))
                 s (+ u (* (- s u) (/ (- r x) w)))
                 t1 (+ v (* (- t1 v) (/ (- bottom y) h)))
                 x a y b w (- r a) h (- bottom b)))))
    (blob:f32-into out x)
    (blob:f32-into out y)
    (blob:f32-into out w)
    (blob:f32-into out h)
    (blob:f32-into out u)
    (blob:f32-into out v)
    (blob:f32-into out s)
    (blob:f32-into out t1)
    (%tint out colour)
    t))

(defun text-rows (f string &key (at '(0 0)) size (colour '(1.0 1.0 1.0 1.0))
                             (rows +rows-layout+) clip)
  "STRING in the font F as packed instance rows: the octets, how many rows they
are, and the layout they were packed under.

The three answers are exactly what a DRAWS frame wants and they come back
together so that a caller cannot pair a blob with the wrong count or the wrong
layout:

  (multiple-value-bind (data count which) (text:text-rows f \"HELLO\")
    (view:draws :pass \"hud\" :mesh text:+quad-mesh+
                :instances count :layout which :data data))

AT is where the top left of the first line goes, SIZE is what one line is to be
in the caller's units -- NIL for one unit to the texel -- and COLOUR is four
numbers from zero to one, which travel per row so that two colours of text are
still one draw.

A NEWLINE MOVES THE PEN AND PACKS NOTHING, and so does any glyph with no ink, so
the count answered is the length of the string less its spaces and its breaks.
Counting the string instead would draw a blank quad per space in the pass that
covers the screen, blended and discarded, every frame."
  (let* ((line (font:line-height f))
         (scale (if size (/ (float size 1.0) (float line 1.0)) 1.0))
         (left (float (first at) 1.0))
         (pen (float (first at) 1.0))
         (top (float (second at) 1.0))
         (out (make-array 0 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0))
         (count 0))
    (loop :for ch :across string
          :do (if (char= ch #\Newline)
                  (setf pen left top (+ top (* scale line)))
                  (let ((g (font:glyph-of f (char-code ch))))
                    (when (and (plusp (font:glyph-width g))
                               (plusp (font:glyph-height g)))
                      (when (%row out g
                                  (+ pen (* scale (font:glyph-bearing-x g)))
                                  (+ top (* scale (font:glyph-bearing-y g)))
                                  (* scale (font:glyph-width g))
                                  (* scale (font:glyph-height g))
                                  colour clip)
                        (incf count)))
                    (incf pen (* scale (font:glyph-advance g))))))
    (values (coerce out '(simple-array (unsigned-byte 8) (*)))
            count
            rows)))
