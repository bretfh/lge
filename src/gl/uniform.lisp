(defpackage #:lisp-graphics/gl/uniform
  (:use #:cl)
  (:local-nicknames (#:program #:lisp-graphics/gl/program)
                    (#:wire #:lisp-graphics/wire/uniforms))
  (:documentation "One uniform, declared once and spent twice.

A GAME CANNOT HAND A SHADER A VALUE UNLESS BOTH ENDS AGREE ABOUT THE NAME, and
the way that agreement is normally kept is by typing the name twice: once in the
GLSL and once in whatever writes it. Trial's shader entities do exactly half of
this and say so -- its :UNIFORM slot option generates the setter and not the
declaration -- so its own examples write every uniform name in the class and
again in the shader text, and drift between them is a value that silently goes
nowhere. Here the declaration and the channel come off ONE slot option, so there
is no second place to keep in step.

WHAT THIS FILE HOLDS IS THE DECLARATION AND NOT THE CLASS. Everything below is a
pure function of a slot name, a type and a count: the GLSL line, the name the
client caches a location under, the element names an array resolves to, and the
frame a set of values packs into. lisp-graphics/gl/shader owns the metaclass and the
caching; this owns what a uniform IS. Split that way because the metaclass half
needs this at class-definition time and this needs nothing back, so the
dependency is one directional and the file order says so.

AN ARRAY BECOMES ITS ELEMENTS AND NEVER STAYS AN ARRAY. getUniformLocation takes
u_thing[0] and never u_thing, so a program declaring the array name alone
resolves to nothing and every write to it is dropped without a word. That is
what PROGRAM:ARRAY-UNIFORMS was written for and this is what calls it.")
  (:export #:uniform #:uniform-slot #:uniform-name #:uniform-type
           #:uniform-count #:uniform-rate #:validate #:derived-name
           #:line-of #:block-of #:element-names #:names #:values-frame #:pack-values #:packed-frames))
(in-package #:lisp-graphics/gl/uniform)

(defstruct (uniform (:constructor %make (slot name type count rate)))
  "One declared uniform: which slot holds it, what the client caches it under,
its type keyword and how many elements of that type it is.

RATE is a second slot of the same shape, or NIL: how far the value moves per
second. A uniform with one is sent with its speed and the page keeps it moving
on its own clock until the next frame -- see VALUES-FRAME."
  (slot nil)
  (name "" :type string)
  (type :float)
  (count 1 :type fixnum)
  (rate nil))

(defmethod print-object ((u uniform) stream)
  (print-unreadable-object (u stream :type t)
    (format stream "~a ~a~@[[~d]~]" (uniform-name u)
            (wire:row-glsl (wire:type-row (uniform-type u)))
            (and (> (uniform-count u) 1) (uniform-count u)))))

(defun validate (type count &optional rate)
  "Refuse a type outside the table or a count that is not a whole number of
elements, at the point the slot is declared rather than at the first draw. A
rate on anything but floats is refused there too: an integer does not move
continuously, and a matrix's elements are not a straight line through it."
  (let ((row (wire:type-row type)))
    (unless (and (integerp count) (plusp count))
      (error "a uniform of ~s asks for ~s elements; that is a whole number above ~
              zero, and one for anything that is not an array"
             type count))
    (when (and rate (or (wire:row-integer-p row) (wire:row-matrix-p row)))
      (error "a uniform of ~s cannot carry a rate; only a float or a vector of ~
              them moves continuously"
             type)))
  count)

(defun derived-name (slot)
  "The uniform SLOT declares, when the author named no other: FOG-COLOUR becomes
u_fog_colour.

Downcased with the hyphens turned into underscores, because a hyphen is not a
GLSL identifier character, and prefixed with u_ because every uniform this
engine writes already is and a shader reads better when they all look alike."
  (concatenate 'string "u_"
               (substitute #\_ #\- (string-downcase (string slot)))))

(defun uniform (slot type &key name (count 1) rate)
  "Declare that SLOT carries a uniform of TYPE, under NAME or the name derived
from SLOT, as COUNT elements, moving at what the slot RATE holds per second."
  (validate type count rate)
  (%make slot (or name (derived-name slot)) type count rate))

(defun line-of (u)
  "The GLSL line that declares U. The half Trial leaves to the author."
  (format nil "uniform ~a ~a~@[[~d]~];"
          (wire:row-glsl (wire:type-row (uniform-type u)))
          (uniform-name u)
          (and (> (uniform-count u) 1) (uniform-count u))))

(defun block-of (uniforms)
  "Every declaration in UNIFORMS as one piece of GLSL, or NIL if there are none.

NIL and not an empty string, so a stage with no uniforms and no fragments of its
own still answers nothing at all rather than answering a blank line that would
make EFFECTIVE-SOURCE look like it had something to say."
  (when uniforms
    (format nil "~{~a~^~%~}" (mapcar #'line-of uniforms))))

(defun element-names (u)
  "Every name the client must cache a location under for U: the name itself,
and for an array u_thing[0] and its siblings as well.

THE BARE NAME IS FIRST AND AN ARRAY HAD NOT GOT ONE, WHICH IS WHY NO ARRAY
UNIFORM HAS EVER REACHED A SHADER. The row %ROW builds carries the uniform's own
name -- u_glow_at -- because that is what it is called; the client reads that
name, looks it up in the locations it cached, and every one of them was an
ELEMENT name, u_glow_at[0]. LISP-GRAPHICS/CLIENT/GL:%WHERE answers NIL for a name it has
no location under and %WRITE drops the call without a word, so the whole array
was declared, packed, shipped and thrown away in silence.

examples/arcade has had three point lights since it was written and not one of
them has ever lit.

getUniformLocation TAKES THE ARRAY'S OWN NAME. It is the element locations that
are the special case: ES 3.0 says name and name[0] resolve alike, and a
uniform3fv at that location writes as many elements as the array it is handed
holds -- which is exactly what SET-MANY does with the whole run of floats. The
element names stay because they cost nothing and because %MISSING can then name
the element that is absent rather than the array."
  (if (> (uniform-count u) 1)
      (cons (uniform-name u)
            (program:array-uniforms (uniform-name u) (uniform-count u)))
      (list (uniform-name u))))

(defun names (uniforms)
  (loop :for u :in uniforms :append (element-names u)))

(defun %numbers (value out)
  "VALUE flattened onto OUT, reversed. A number is one number; a vector or a
list is its elements, however deep, so a mat4 written as sixteen numbers and an
array of four v3s written as four three-element vectors both arrive as a flat
run of the numbers a uniform call wants."
  (cond ((null value) out)
        ((realp value) (cons value out))
        ((stringp value)
         (error "a uniform slot holds ~s; a uniform holds numbers" value))
        ((or (consp value) (vectorp value))
         (let ((acc out))
           (map nil (lambda (x) (setf acc (%numbers x acc))) value)
           acc))
        (t (error "a uniform slot holds ~s, which is not a number and not a ~
                   sequence of them"
                  value))))

(defun %row (u glsl offset &optional rate)
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "name" table) (uniform-name u)
          (gethash "type" table) glsl
          (gethash "count" table) (uniform-count u)
          (gethash "offset" table) offset)
    (when rate (setf (gethash "rate" table) rate))
    table))

(defvar *row-frames* (make-hash-table :test 'eq :weakness :key))

(defun %rows-frame (passes uniforms rates)
  "Immutable layout metadata. Class finalization supplies a new uniform list
after a declaration changes; rate presence remains part of the cache key.
Keep the cache bounded when pass names are unique to retired avatars."
  (let* ((cache (or (gethash uniforms *row-frames*)
                    (setf (gethash uniforms *row-frames*) (make-hash-table :test 'equal))))
         (key (cons rates passes)))
    (or (gethash key cache)
        (let ((nf 0) (ni 0) (rows nil))
          (when (>= (hash-table-count cache) 64) (clrhash cache))
          (loop for u in uniforms for i from 0 do
            (let* ((type (wire:type-row (uniform-type u)))
                   (n (* (uniform-count u) (wire:row-components type)))
                   (intp (wire:row-integer-p type)) (rate (logbitp i rates)))
              (push (%row u (wire:row-glsl type) (if intp ni nf) (and rate (+ nf n))) rows)
              (if intp (incf ni n) (incf nf (* n (if rate 2 1))))))
          (setf (gethash (copy-tree key) cache)
                (wire:rows :passes (coerce passes 'vector) :names (coerce (nreverse rows) 'vector)))))))

(defun values-frame (passes uniforms object)
  "The frame carrying what OBJECT currently holds for every one of UNIFORMS, for
the passes named in PASSES.

Each value is checked against the element count its type and its count demand,
here, where the slot can be named. A vec3 given two numbers is otherwise a card
reading the third out of whatever follows it, which is a colour that is nearly
right and nothing anywhere saying so.

OFFSET IS AN ELEMENT INDEX AND NOT A BYTE OFFSET, because what the client has is
a typed array and what it does with it is SUBARRAY.

A UNIFORM WITH A RATE GOES OUT TWICE OVER: its value, and right behind it how
far that value moves per second, one number per element, with the row saying
where. The page writes value plus rate times the seconds since the frame
arrived, on its own clock, so a value that moves at a known speed is sent once
and keeps moving until the game sends it again. That is what lets a game turn
the sky without the whole block going out every tick for the one angle in it
that changed; the game anchors the value whenever the block goes out anyway,
and the page carries it between."
  (multiple-value-call #'packed-frames passes uniforms (pack-values uniforms object)))

(defun pack-values (uniforms object)
  "Snapshot and validate the float and integer streams of a shader instance."
  (let ((floats '()) (ints '()) (rates 0))
    (loop for u in uniforms for index from 0 do
      (let* ((row (wire:type-row (uniform-type u)))
             (want (* (uniform-count u) (wire:row-components row)))
             (got (nreverse (%numbers (slot-value object (uniform-slot u)) '())))
             (intp (wire:row-integer-p row))
             (rate (and (uniform-rate u)
                        (nreverse (%numbers (slot-value object (uniform-rate u)) '())))))
        (unless (= want (length got))
          (error "uniform ~a is ~a and holds ~d number~:p; it wants ~d"
                 (uniform-name u) (wire:row-glsl row) (length got) want))
        (when (and rate (/= want (length rate)))
          (error "uniform ~a's rate, in slot ~a, holds ~d number~:p; it wants ~d, ~
                  one per element"
                 (uniform-name u) (uniform-rate u) (length rate) want))
        (when rate (setf rates (logior rates (ash 1 index))))
        (cond (intp (dolist (x got) (push (round x) ints)))
              (t (dolist (x got) (push (float x 1.0) floats))
                 (when rate
                   (dolist (x rate) (push (float x 1.0) floats)))))))
    (values (coerce (nreverse floats) '(simple-array single-float (*)))
            (coerce (nreverse ints) 'vector) rates)))

(defun packed-frames (passes uniforms floats ints rates)
  "Encode a validated uniform snapshot for the browser."
  (values (wire:uniforms :passes (coerce passes 'vector) :floats floats :ints ints)
          (%rows-frame passes uniforms rates)))
