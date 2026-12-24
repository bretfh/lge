(defpackage #:lisp-graphics/gl/font
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:glyphs #:lisp-graphics/gl/glyphs)
                    (#:mip #:lisp-graphics/gl/mip)
                    (#:picture #:lisp-graphics/gl/texture)
                    (#:registry #:lisp-graphics/gl/registry))
  (:documentation "An alphabet: one atlas and the metrics that cut it up.

A FONT HOLDS NO PIXELS. What it holds is a declared texture's NAME and, per
glyph, a rectangle in that texture, an advance and a bearing. The pixels are a
texture like any other and travel as one, which is why nothing here is on the
wire and why no client changes to draw a letter: a string becomes instance rows
against a declared layout, and the engine already carries those.

THE RECTANGLE IS DERIVED FROM WHOLE TEXELS AND A CALLER MAY NOT COMPUTE ONE.
Every glyph is declared by its integer bounds in the sheet and this file divides
by the atlas size once. horror-lge computed the same rectangle at the call site
from a split fraction and a fifth and a half while the sheet was laid out with
FLOOR; the two disagreed by a texel or two, every quad sampled across a cell
boundary, and three digits over a door came out as five thin scratches. One
place owns the layout and both sides ask it.

MEASURE AND WRAP ARE THE POINT OF HAVING METRICS AT ALL. ~/git/cl/lge picks its
widths by eye -- :w (px 20) -- because a server cannot measure DOM text and has
to guess. This engine is not guessing: the advances are here, so the width of a
string is a sum and a line break is a decision the image can make before it
sends anything.

EVERY FONT IS CHECKED AT DECLARATION AND ONE THAT FAILS DOES NOT REGISTER. The
checks are the ways a font is quietly wrong rather than loudly: a glyph whose
rectangle leaves the atlas samples the clamped edge and draws a smear of
whatever is nearest, a duplicate code silently wins or loses, and a fallback
that is not a declared glyph turns a missing character into an error at the
draw. A font that names a texture nobody declared is refused outright, because
the metrics would then be worked out against a sheet that does not exist.

A MISSING CHARACTER FALLS BACK AND NEVER SIGNALS. Text arrives from players,
from files and from format strings, and a font is not the place where a
program stops. What is drawn is a box, which is legible as an absence.")
  (:export #:font #:deffont #:fonts #:named #:forget
           #:name #:texture-name #:atlas-width #:atlas-height #:line-height
           #:glyphs #:fallback #:glyph-of #:codes
           #:glyph #:glyph-code #:glyph-x #:glyph-y
           #:glyph-width #:glyph-height #:glyph-advance
           #:glyph-bearing-x #:glyph-bearing-y
           #:glyph-u0 #:glyph-v0 #:glyph-u1 #:glyph-v1
           #:measure #:wrap #:built-in #:sheet
           #:+built-in+ #:+built-in-texture+ #:+atlas-width+ #:+atlas-height+))
(in-package #:lisp-graphics/gl/font)

(defvar *fonts* (d:table))

(defstruct (glyph (:constructor %glyph (code x y width height advance
                                        bearing-x bearing-y
                                        u0 v0 u1 v1)))
  "One character's rectangle in the atlas and what it costs to draw.

X Y WIDTH HEIGHT are whole texels and U0 V0 U1 V1 are those four numbers over
the atlas size, computed here and nowhere else. WIDTH and HEIGHT of zero is a
glyph with no ink -- a space -- which advances the pen and packs no row.

BEARING-Y IS MEASURED DOWN FROM THE TOP OF THE LINE BOX AND NOT UP FROM A
BASELINE. A baseline is the right convention for a typesetter and the wrong one
here: this engine puts text on a screen whose y grows downward and on a quad
whose local y does too, so a bearing that grew upward would change sign between
the two and one of them would be upside down with nothing anywhere saying so."
  (code 0 :type fixnum)
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (advance 0 :type fixnum)
  (bearing-x 0 :type fixnum)
  (bearing-y 0 :type fixnum)
  (u0 0.0 :type single-float)
  (v0 0.0 :type single-float)
  (u1 0.0 :type single-float)
  (v1 0.0 :type single-float))

(defclass font ()
  ((name :initarg :name :reader name)
   (texture-name :initarg :texture-name :reader texture-name)
   (atlas-width :initarg :atlas-width :reader atlas-width)
   (atlas-height :initarg :atlas-height :reader atlas-height)
   (line-height :initarg :line-height :reader line-height)
   (glyphs :initarg :glyphs :reader glyphs)
   (table :initarg :table :reader table)
   (fallback :initarg :fallback :reader fallback))
  (:documentation "One alphabet. GLYPHS is every glyph in code order and TABLE
is the same glyphs by code, because a draw looks one up per character and a
declaration reads them all once."))

(defmethod print-object ((f font) stream)
  (print-unreadable-object (f stream :type t)
    (format stream "~a ~d glyph~:p over ~a, ~d high"
            (name f) (length (glyphs f)) (texture-name f) (line-height f))))

(defun named (name) (d:at (d:all *fonts*) name))

(defun fonts () (sort (d:vals (d:all *fonts*)) #'string< :key #'name))

(defun forget (name)
  "Drop the font called NAME, and say so. The atlas is a texture and outlives
this: dropping a font is dropping the metrics, and a game that wants the sheet
gone forgets that too."
  (d:drop! *fonts* name)
  (registry:changed :font name))

(defun %atlas (name which)
  "The declared texture called WHICH, and its size, or an error naming both."
  (let ((tx (picture:named which)))
    (unless tx
      (error "font ~a is cut out of texture ~s, which is not declared. Its ~
              metrics would be whole texels of a sheet that does not exist, ~
              and the pass drawing it would bind nothing"
             name which))
    (unless (eq :2d (picture:kind tx))
      (error "font ~a is cut out of texture ~s, which is a ~a. A glyph is a ~
              rectangle in one image; an array texture would want a layer ~
              index per glyph and nothing here carries one"
             name which (picture:kind-gl (picture:kind tx))))
    (values (picture:width tx) (picture:height tx))))

(defun %spec (name spec width height)
  "One glyph out of a declaration, with its texel rectangle turned into UVs."
  (unless (and (listp spec) (= 8 (length spec)) (every #'integerp spec))
    (error "a glyph of font ~a is ~s; a glyph is eight whole numbers, code x y ~
            width height advance bearing-x bearing-y"
           name spec))
  (destructuring-bind (code x y w h advance bx by) spec
    (unless (and (>= w 0) (>= h 0) (>= advance 0))
      (error "glyph ~d of font ~a is ~dx~d advancing ~d; none of the three is ~
              a negative number"
             code name w h advance))
    (unless (and (<= 0 x) (<= 0 y) (<= (+ x w) width) (<= (+ y h) height))
      (error "glyph ~d of font ~a is ~dx~d at ~d,~d and the atlas is ~dx~d. A ~
              rectangle that leaves the sheet samples the clamped edge, so ~
              the character draws as a smear of whatever is nearest it"
             code name w h x y width height))
    (%glyph code x y w h advance bx by
            (/ (float x 1.0) width) (/ (float y 1.0) height)
            (/ (float (+ x w) 1.0) width) (/ (float (+ y h) 1.0) height))))

(defun %table (name specs width height fallback)
  "Every glyph by code, checked for duplicates and for the fallback."
  (unless (and specs (listp specs))
    (error "font ~a declares ~s as its glyphs; that is a list of glyph ~
            declarations and there is no font with none"
           name specs))
  (let ((table (make-hash-table)))
    (dolist (spec specs)
      (let ((g (%spec name spec width height)))
        (when (gethash (glyph-code g) table)
          (error "font ~a declares code ~d twice. One of the two rectangles ~
                  would win and nothing anywhere would say which"
                 name (glyph-code g)))
        (setf (gethash (glyph-code g) table) g)))
    (unless (gethash fallback table)
      (error "font ~a falls back to code ~s, which it does not declare. The ~
              fallback is what a character outside the alphabet draws as, so ~
              it is the one glyph that may not be missing"
             name fallback))
    table))

(defun font (name &key texture glyphs line-height (fallback 0)
                    &allow-other-keys)
  "Declare NAME as an alphabet cut out of the declared texture TEXTURE.

GLYPHS is a list of eight whole numbers each -- code x y width height advance
bearing-x bearing-y -- in texels of that sheet. LINE-HEIGHT is what one line
costs, and FALLBACK is the code drawn for a character the alphabet has not got.

Answers the name, as every registering function here does. Redeclaring replaces,
which is what a font being edited at a REPL wants. The notification follows the
KEEP!, so a font that fails a check notifies nothing and what anyone holds is
the last version that was whole."
  (unless (and (integerp line-height) (plusp line-height))
    (error "font ~a has a line height of ~s; that is a whole number above zero"
           name line-height))
  (multiple-value-bind (width height) (%atlas name texture)
    (let ((table (%table name glyphs width height fallback)))
      (d:keep! *fonts* name
               (make-instance 'font
                              :name name :texture-name texture
                              :atlas-width width :atlas-height height
                              :line-height line-height
                              :glyphs (sort (loop :for g :being :the :hash-values
                                                    :of table
                                                  :collect g)
                                            #'< :key #'glyph-code)
                              :table table
                              :fallback (gethash fallback table)))))
  (registry:changed :font name)
  name)

(defmacro deffont (name &body options)
  `(font ,name ,@options))

(defun glyph-of (f code)
  "The glyph for CODE, or the fallback. Never an error: text arrives from
players and from format strings, and a font is not where a program stops."
  (or (gethash code (table f)) (fallback f)))

(defun codes (f)
  (mapcar #'glyph-code (glyphs f)))

(defun %scale (f size)
  (if size
      (/ (float size 1.0) (float (line-height f) 1.0))
      1.0))

(defun measure (f string &key size)
  "How wide and how tall STRING is in the font F, at SIZE to a line.

The width is the sum of the advances of the widest line, INCLUDING the paper
after its last glyph, because that is where the pen ends up and a caret sits
there. The height is a whole number of lines, so an empty string is one line
tall and not nothing: a field with no text in it still has a height.

SIZE is what one line is to be, in whatever units the caller is working in, and
NIL means the font's own -- one unit to the texel. Everything scales together,
so a font measured at 20 and drawn at 20 agrees with itself."
  (let ((scale (%scale f size))
        (widest 0)
        (run 0)
        (lines 1))
    (loop :for ch :across string
          :do (if (char= ch #\Newline)
                  (setf widest (max widest run) run 0 lines (1+ lines))
                  (incf run (glyph-advance (glyph-of f (char-code ch))))))
    (values (* scale (max widest run))
            (* scale lines (line-height f)))))

(defun %split (string ch)
  (let ((out '()) (start 0))
    (dotimes (i (length string) (nreverse (cons (subseq string start) out)))
      (when (char= ch (char string i))
        (push (subseq string start i) out)
        (setf start (1+ i))))))

(defun %run (f string scale)
  (let ((run 0))
    (loop :for ch :across string
          :do (incf run (glyph-advance (glyph-of f (char-code ch)))))
    (* scale run)))

(defun %pieces (f word width scale)
  "WORD in as many whole glyphs as fit in WIDTH at a time.

BROKEN BETWEEN GLYPHS AND NEVER WITHIN ONE, and never into nothing: a single
glyph wider than the whole column goes on a line of its own and overhangs,
because the alternative is a loop that emits empty lines forever. This is the
case a word longer than the column reaches, which is the case a greedy fill on
spaces alone leaves running off the edge."
  (let ((out '()) (start 0) (at 0) (run 0.0))
    (loop :while (< at (length word))
          :do (let ((w (* scale (glyph-advance
                                 (glyph-of f (char-code (char word at)))))))
                (cond ((and (> at start) (> (+ run w) width))
                       (push (subseq word start at) out)
                       (setf start at run 0.0))
                      (t (incf run w)
                         (incf at)))))
    (nreverse (cons (subseq word start) out))))

(defun wrap (f string width &key size)
  "STRING broken into lines, none wider than WIDTH, at SIZE to a line.

Greedy on spaces, which is what a reader expects and what costs one pass. A run
of spaces collapses to one because a break there is where the space went; a
newline already in the string is a break that is kept, and an empty line stays
empty rather than being swallowed, so a paragraph gap survives the wrap."
  (let ((scale (%scale f size))
        (space (* (%scale f size)
                  (glyph-advance (glyph-of f (char-code #\Space)))))
        (out '()))
    (dolist (para (%split string #\Newline) (nreverse out))
      (let ((line nil) (run 0.0))
        (dolist (word (remove "" (%split para #\Space) :test #'string=))
          (dolist (piece (%pieces f word width scale))
            (let ((w (%run f piece scale)))
              (cond ((null line) (setf line piece run w))
                    ((<= (+ run space w) width)
                     (setf line (concatenate 'string line " " piece)
                           run (+ run space w)))
                    (t (push line out)
                       (setf line piece run w))))))
        (push (or line "") out)))))

(defparameter +built-in+ "lisp-graphics-mono")
(defparameter +built-in-texture+ "lisp-graphics-mono-atlas")

(defparameter +across+ 16)
(defparameter +cell-across+ 8
  "How wide one cell of the sheet is: the five texel glyph and three of paper.
The gutter is what keeps a glyph out of its neighbour once the sheet is
minified, which an atlas laid out edge to edge cannot do -- level one of the
chain averages the last column of one letter into the first of the next, and
what comes back at distance is a row of smudges with serifs it never had.")
(defparameter +cell-down+ 10)

(defparameter +atlas-width+ (* +across+ +cell-across+))
(defparameter +atlas-height+ 64
  "Sixty of the sheet is six rows of cells and the last four are blank.

A POWER OF TWO IN BOTH DIRECTIONS SO THE CHAIN UPLOADS. An R8 level's rows are
read under GL's default unpack alignment of four, so a level whose width is not
a multiple of four and whose height is more than one row is read with a gap
after every row -- which is not an error anywhere, it is a level of diagonal
mush. Padding to 64 costs 512 octets and takes the question away.")

(defun %cell (i)
  (values (+ (* +cell-across+ (mod i +across+)) 1)
          (+ (* +cell-down+ (floor i +across+)) 1)))

(defun sheet ()
  "The built-in alphabet rasterised into one R8 sheet, top row first.

ONE OCTET A TEXEL AND THE OCTET IS THE COVERAGE. A glyph is a shape and not a
colour: what colour it is drawn in belongs to the instance row, so three lines
of text in three colours are one texture and one draw. RGBA8 would be four
times the bytes to say the same thing three times over."
  (let ((out (make-array (* +atlas-width+ +atlas-height+)
                         :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop :for code :in (glyphs:codes)
          :for i :from 0
          :do (multiple-value-bind (x y) (%cell i)
                (loop :for row :in (glyphs:rows-of code)
                      :for r :from 0
                      :do (dotimes (c glyphs:+cell-width+)
                            (when (char= glyphs:+ink+ (char row c))
                              (setf (aref out (+ (* (+ y r) +atlas-width+)
                                                 (+ x c)))
                                    255))))))
    out))

(defun %inked (code)
  (some (lambda (row) (find glyphs:+ink+ row)) (glyphs:rows-of code)))

(defun %specs ()
  (loop :for code :in (glyphs:codes)
        :for i :from 0
        :collect (multiple-value-bind (x y) (%cell i)
                   (if (%inked code)
                       (list code x y glyphs:+cell-width+ glyphs:+cell-height+
                             glyphs:+advance+ glyphs:+bearing-x+
                             glyphs:+bearing-y+)
                       (list code x y 0 0 glyphs:+advance+
                             glyphs:+bearing-x+ glyphs:+bearing-y+)))))

(defun built-in (&key (name +built-in+) (texture +built-in-texture+))
  "Declare the alphabet this engine ships with, and the sheet it is cut from.

GENERATED AND NOT LOADED, like every other asset here. There is no TTF, no
rasteriser and no file beside this one: the glyphs are a table of texels and
the sheet is built from them at declaration, so a font is available to a game
that has nothing on disk at all. PICTURE:PNG-OCTETS is the other path, for a
sheet somebody drew, and it lands in the same DEFFONT.

NEAREST MAGNIFICATION AND A CHAIN UNDER IT. Point-sampled up, a glyph is the
texels it was drawn as and a caption at four times size is four times the
pixels rather than four times the blur -- horror-lge's note about a 64 pixel
tile carrying four letters is about exactly this, and it cost it an EXIT sign.
Blending between LEVELS is kept, because text in the world is minified and a
single level crawls; the chain holds its coverage, so the strokes stay ink
rather than fading to paper at distance."
  (picture:texture texture
                   :kind :2d :width +atlas-width+ :height +atlas-height+
                   :texel :r8
                   :levels (mip:mips (sheet) +atlas-width+ +atlas-height+
                                     :texel :r8)
                   :min-filter :nearest-mipmap-linear :mag-filter :nearest
                   :wrap-s :clamp-to-edge :wrap-t :clamp-to-edge)
  (font name :texture texture :glyphs (%specs)
             :line-height glyphs:+line-height+ :fallback glyphs:+tofu+))
