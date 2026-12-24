(defpackage #:lisp-graphics/wire/frame
  (:use #:cl #+jscl-target #:jscl/ffi)
  (:documentation "A frame declared once and compiled into both images.

This file is read with :JSCL-TARGET pushed onto *FEATURES* when the
cross-compiler reads it and absent when SBCL loads it, so one DEFFRAME gives the
building side a constructor and the receiving side a reader per field. Neither
can name a field the other does not have, because there is one list.

The lambda list DEFFRAME makes is closed, and this is the one place in the tree
where that is right: a frame's fields are its schema, so naming one that was not
declared should not compile. Game vocabulary is the opposite case and registers
openly.

No :LOCAL-NICKNAMES: the client loads this file.")
  (:export #:defframe #:frames #:frame-fields #:frame-declared-p
           #:schema-hash #:schema-line #:absent-p #:frame-type
           #:*frames* #:+kinds+ #:register
           #:new-frame #:set-field #:field-of #:decode #:read-field
           #:build #:read-of))
(in-package #:lisp-graphics/wire/frame)

(defvar *frames* '()
  "Declared frames as (name . fields), a field being (name . kind). An alist
kept sorted rather than a hash table, because SCHEMA-HASH folds it in order and
both images have to walk it identically.")

(defparameter +kinds+
  '(:int :float :string :bool :raw :vector
    :f32-blob :u8-blob :u16-blob :u32-blob)
  "Every field kind there is. A frame naming one that is not here does not
compile, which is the point of writing the list down.")

(defun frames ()
  (mapcar #'car *frames*))

(defun frame-fields (name)
  (cdr (assoc name *frames* :test #'string=)))

(defun frame-declared-p (name)
  (and (assoc name *frames* :test #'string=) t))

(defun register (name fields)
  (setf *frames*
        (sort (cons (cons name fields)
                    (remove name *frames* :key #'car :test #'string=))
              #'string< :key #'car))
  name)

(defun schema-line (name fields)
  "One frame as a canonical string. It is what gets hashed, so it must not
depend on anything that differs between the images: no symbol printing, no
package prefixes, no float formatting."
  (let ((out (make-string-output-stream)))
    (write-string name out)
    (write-char #\: out)
    (dolist (f fields)
      (write-string (car f) out)
      (write-char #\= out)
      (write-string (string-downcase (symbol-name (cdr f))) out)
      (write-char #\, out))
    (get-output-stream-string out)))

(defun %fold (string hash)
  "djb2 without the xor, folded into HASH.

No bitwise operation and no integer division anywhere in here. Every JSCL number
is a double with 53 bits of mantissa, so a 64-bit FNV would diverge between the
images silently, in exactly the mechanism whose whole job is to catch silent
divergence. Multiplying a value under 2^32 by 33 reaches 2^37, which a double
still holds exactly."
  (let ((h hash))
    (dotimes (i (length string) h)
      (setf h (mod (+ (* h 33) (char-code (char string i))) 4294967296)))))

(defun schema-hash ()
  "One number for every frame this image knows, in either direction.

A client built against an older frame shape reads a key the server no longer
sends, throws inside a handler, and leaves a blank screen with nothing in either
log to say why. The client reports this number on connect and the server refuses
a mismatch by name, which is what replaces comparing file write dates."
  (let ((h 5381))
    (dolist (entry *frames* h)
      (setf h (%fold (schema-line (car entry) (cdr entry)) h)))))

(defun absent-p (x)
  "Whether a field the wire was supposed to carry is not there.

Three cases on the client, each of which cost somebody an afternoon. CLBOOL
throws a type error on a real JS object, so a plain WHEN on a value that turned
out to be an object takes the branch and then reads a property off nothing.
Undefined is not null. And jzon writes CL NIL as JSON false, so an absent value
arrives as false rather than as null.

And one on the server, which is jzon's half of the same disagreement: it reads
JSON null as the symbol NULL, which is not NIL and is a perfectly good string
designator. A field the browser did not set therefore reads back as the four
letters N-U-L-L, and a game comparing it against its own names is comparing
against a name it never chose rather than finding nothing. SET-FIELD writes JS
null for a field nobody set, so this is the arriving end of that."
  #+jscl-target (or (eq x nil) (eq x #j:null) (eq x #j:undefined) (eq x #j:false))
  #-jscl-target (or (null x) (eq x 'null)))

#-jscl-target
(defmethod com.inuoe.jzon:write-value ((writer com.inuoe.jzon:writer) (value lisp-graphics/wire/blob:raw))
  (let ((placing lisp-graphics/wire/blob:*placing*))
    (if placing
        (let ((index (fill-pointer placing)))
          (vector-push-extend value placing)
          (com.inuoe.jzon:with-object writer
            (com.inuoe.jzon:write-key writer "$b")
            (com.inuoe.jzon:write-value writer index)))
        (com.inuoe.jzon:write-value writer (lisp-graphics/wire/blob:raw-base64 value)))))

#-jscl-target
(progn
  (defun new-frame (type)
    (let ((table (make-hash-table :test 'equal)))
      (setf (gethash "type" table) type)
      table))

  (defun field-of (frame name)
    (gethash name frame))

  (defun frame-type (frame)
    (gethash "type" frame))

  (defun set-field (frame name kind value)
    (setf (gethash name frame)
          (ecase kind
            (:int (and value (round value)))
            (:float (and value (float value 1.0)))
            (:string value)
            (:bool (and value t))
            (:raw value)
            (:vector (and value (coerce value 'vector)))
            (:f32-blob (and value (lisp-graphics/wire/blob:raw-f32 value)))
            (:u8-blob (and value (lisp-graphics/wire/blob:raw-u8 value)))
            (:u16-blob (and value (lisp-graphics/wire/blob:raw-u16 value)))
            (:u32-blob (and value (lisp-graphics/wire/blob:u32-blob value)))))
    frame)

  (defun read-field (kind value)
    "A field of a frame the CLIENT built, as jzon parsed it.

Numbers arrive as doubles whatever the declaration said, so an :INT is rounded
here rather than trusted. A blob inbound is left as its string: nothing on the
server wants a typed array, and decoding one nobody asked for is how a bad
frame becomes an error in the wrong place."
    (cond ((absent-p value) nil)
          ((eq kind :int) (round value))
          ((eq kind :float) (float value 1.0))
          ((eq kind :bool) (and value t))
          (t value))))

#+jscl-target
(progn
  (defun new-frame (type)
    (let ((object (new #j:Object)))
      (setf (oget object "type") (jsstring type))
      object))

  (defun field-of (frame name)
    (oget frame name))

  (defun frame-type (frame)
    (clstring (oget frame "type")))

  (defun set-field (frame name kind value)
    "One field onto a frame the browser is building.

A :STRING goes out through JSSTRING. A CL string is a JS array of one-character
strings here, and JSON.stringify writes an array: the server then reads a type
of #(\"h\" \"e\" \"l\" \"l\" \"o\") and says it is not a string designator, which
is true and says nothing about where it came from. The mirror of what DECODE
does on the way in.

A FIELD THE CALLER DID NOT SET IS JS NULL, AND NOTHING MAY LEAVE CL NIL IN A
FRAME. The JSCL NIL is an object holding its package, which holds its symbol
table, which holds NIL: JSON.stringify walks that and throws Converting circular
structure to JSON. It throws inside whatever built the frame, which is an event
listener, so the frame is not sent, nothing is logged, and the page goes on
drawing. It cost an afternoon here: an ACT frame gained an ACTION field for
keymaps and the pointer path, which sets a name and two numbers and no action,
stopped sending anything at all. Every press, silently, with the picture still
moving.

A constructor takes every field as a keyword and defaults them all to NIL, so
this is the ordinary case and not the odd one -- any frame with a field its
caller had no value for goes through here."
    (setf (oget frame name)
          (cond ((eq kind :bool) (if value #j:true #j:false))
                ((null value) #j:null)
                ((eq kind :string) (jsstring value))
                (t value)))
    frame)

  (defvar *decoder* nil
    "The base64 decode loop, built once, as native JavaScript.

THE LOOP HAS TO BE JAVASCRIPT'S AND NOT JSCL'S. The horror-lge renderer measured
it: a vertex buffer for a four storey building is sixteen megabytes, so a
per-byte loop written in Lisp is sixteen million iterations of cross-compiled
code with a method call in each one, and that was most of the eight seconds the
building took to appear. The same loop as native JS is a few tens of
milliseconds. Sprite frames are small enough that nobody noticed; meshes and
textures are not.

This is the one place in the tree where a string of JavaScript is built and run.
It is defensible because it is MECHANISM and not content: it decodes bytes and
has no idea what they are. The rule the client lives by is that it knows how to
draw what arrives and not what the thing is, and a byte loop does not touch
that. :NONE rather than NIL when the constructor is refused, so a browser that
will not build a function is asked once and not once a field.")

  (defun %decoder ()
    (or *decoder*
        (setf *decoder*
              (handler-case
                  (new #j:Function "s"
                       "const b=atob(s),n=b.length,a=new Uint8Array(n);for(let i=0;i<n;i++)a[i]=b.charCodeAt(i);return a;")
                (error () :none)))))

  (defun %bytes-slowly (base64)
    "The decode loop in Lisp, for a browser that refused to build the other one.

Correct at any size and unusable at a large one, which is the whole reason
%DECODER exists. It is here so that a content policy forbidding the Function
constructor costs frame rate rather than the picture."
    (let* ((binary (#j:atob base64))
           (n (oget binary "length"))
           (out (new #j:Uint8Array n)))
      (dotimes (i n out)
        (setf (oget out i) ((oget binary "charCodeAt") i)))))

  (defun %view-p (value)
    (not (eq (oget value "byteLength") #j:undefined)))

  (defun %bytes (base64)
    "A base64 string as a Uint8Array."
    (let ((decoder (%decoder)))
      (if (eq decoder :none)
          (%bytes-slowly base64)
          (funcall decoder base64))))

  (defun decode (kind value)
    "One field, as the declaration says it should arrive.

A :STRING comes back as a CL string and not the JS one the wire carried. Every
CL string function -- CONCATENATE, STRING=, SEARCH -- signals on a JS string
with a type error naming [object Object], a long way from the field that
carried it. Converting here is the only place that has to know."
    (cond ((absent-p value) nil)
          ((eq kind :string) (clstring value))
          ((eq kind :u8-blob) (if (%view-p value) value (%bytes value)))
          ((eq kind :f32-blob) (new #j:Float32Array (oget (if (%view-p value) value (%bytes value)) "buffer")))
          ((eq kind :u16-blob) (new #j:Uint16Array (oget (if (%view-p value) value (%bytes value)) "buffer")))
          ((eq kind :u32-blob) (new #j:Uint32Array (oget (if (%view-p value) value (%bytes value)) "buffer")))
          ((eq kind :bool) t)
          (t value))))

(defun build (type &rest plist)
  "A frame of TYPE from a plist of field names to values, driven by the
registry rather than by a generated constructor.

DEFFRAME gives the constructor to the side that sends, which is what production
wants and what a harness cannot use: a test standing in for the browser has to
build a frame the browser would have built. This is how, and it is also how
anything reflective -- a recorder, a fuzzer, a replay -- makes one. An
undeclared field is still an error, because the schema is still the authority."
  (let ((fields (frame-fields type)))
    (unless fields (error "no frame named ~a is declared" type))
    (let ((%frame (new-frame type)))
      (loop :for (key value) :on plist :by #'cddr
            :for name := (string-downcase (string key))
            :for field := (assoc name fields :test #'string=)
            :do (unless field
                  (error "frame ~a has no field ~a; it has ~{~a~^ ~}"
                         type name (mapcar #'car fields)))
                (set-field %frame name (cdr field) value))
      %frame)))

(defun read-of (type name frame)
  "One field of a frame of TYPE, driven by the registry. The counterpart of
BUILD, and for the same callers."
  (let* ((fields (frame-fields type))
         (field (assoc (string-downcase (string name)) fields :test #'string=)))
    (unless field
      (error "frame ~a has no field ~a" type name))
    (let ((raw (field-of frame (car field))))
      #+jscl-target (decode (cdr field) raw)
      #-jscl-target (read-field (cdr field) raw))))

(defmacro defframe (name options &body fields)
  "Declare frame NAME carrying FIELDS, each written (field-name kind).

OPTIONS is a plist. :FROM says which image builds it, :SERVER by default. The
side that builds a frame gets a constructor named NAME taking one keyword per
field; the side that receives it gets a reader per field named NAME-FIELD. Both
sides register the declaration, because SCHEMA-HASH covers every frame in either
direction and a client disagreeing about an inbound frame is as broken as one
disagreeing about an outbound one."
  (let* ((frame (string-downcase (symbol-name name)))
         (from (getf options :from :server))
         (decls (loop :for (fname kind) :in fields
                      :do (unless (member kind +kinds+)
                            (error "~s is not a field kind in frame ~a; it must ~
                                    be one of ~{~a~^ ~}"
                                   kind frame +kinds+))
                      :collect (cons (string-downcase (symbol-name fname)) kind)))
         (args (mapcar (lambda (f) (intern (string-upcase (car f)))) decls))
         (decoder (if (eq from :server) 'decode 'read-field)))
    (unless (member from '(:server :client))
      (error ":from in frame ~a is ~s; it must be :server or :client" frame from))
    (let ((build `(defun ,name (&key ,@args)
                    (let ((%frame (new-frame ,frame)))
                      ,@(loop :for f :in decls
                              :for a :in args
                              :collect `(set-field %frame ,(car f) ,(cdr f) ,a))
                      %frame)))
          (read `(progn
                   ,@(loop :for f :in decls
                           :collect
                           `(defun ,(intern (concatenate 'string
                                                         (symbol-name name) "-"
                                                         (string-upcase (car f))))
                                (%frame)
                              (,decoder ,(cdr f) (field-of %frame ,(car f))))))))
      `(progn
         (register ,frame ',decls)
         ,(if (eq from :server)
              `(progn #-jscl-target ,build #+jscl-target ,read)
              `(progn #+jscl-target ,build #-jscl-target ,read))))))
