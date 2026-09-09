(defpackage #:lge2/audio/space
  (:use #:cl)
  (:shadow #:space)
  (:local-nicknames (#:d #:lge2/data)
                    (#:bulk #:lge2/gl/bulk)
                    (#:registry #:lge2/gl/registry)
                    (#:wire #:lge2/wire/space))
  (:documentation "The rooms a game's noises are heard in, and how much of each
one the ear is standing in.

An impulse response and a wet level on it. The response is a few seconds of PCM
-- the sound a room makes when something claps in it -- and convolving the mix
with it is the whole of what reverberation is.

WHY THIS IS ENGINE WORK AND OCCLUSION IS NOT. Occlusion is a question about what
stands between two points, which needs geometry, which this engine does not have
-- see LGE2/AUDIO/EMITTER. A convolution needs none: it is a response and a mix,
both of which are the engine's.

IDEMPOTENT AND WHOLE, LIKE AN EMITTER. There is no ENTER verb and no LEAVE verb;
a game sets the level of every space it has, every tick, and LGE2/SERVE/ECHO
makes the unchanged ones a string comparison each. Several may be wet at once,
which is what a threshold is.

The octets go out through the asset path, exactly as a clip's do.")
  (:export #:space #:defspace #:spaces #:named #:forget #:hush
           #:name #:url #:wet #:fade #:impulse
           #:frame-of #:frames #:silence))
(in-package #:lge2/audio/space)

(defvar *spaces* (d:table))

(defclass space ()
  ((name :initarg :name :reader name)
   (impulse :initarg :impulse :reader impulse)
   (url :initarg :url :reader url)
   (wet :initarg :wet :accessor wet)
   (fade :initarg :fade :accessor fade))
  (:documentation "One acoustic place: what it does to a sound, and how much of
it is being heard. The impulse is kept and not only its URL, so FORGET can take
the octets back out of the asset path."))

(defmethod print-object ((s space) stream)
  (print-unreadable-object (s stream :type t)
    (format stream "~a ~,2f wet" (name s) (wet s))))

(defun named (name) (d:at (d:all *spaces*) name))

(defun spaces ()
  (sort (d:vals (d:all *spaces*)) #'string< :key #'name))

(defparameter +fade+ 0.6
  "Seconds a wet level takes to reach a new value, unless a caller says. Long,
because a tail is already a second or two and one cut in fifty milliseconds is
heard as a cut. Six tenths is about the time it takes to walk through a door.")

(defun %impulse (name octets)
  (unless (typep octets '(vector (unsigned-byte 8)))
    (error "space ~a declares ~s as its impulse response; that is a vector of ~
            octets, encoded however the browser will decode it -- the same ~
            bytes a clip is made of, because a response IS a clip"
           name octets))
  (when (zerop (length octets))
    (error "space ~a declares an empty impulse response; decodeAudioData ~
            rejects an empty buffer and a rejected promise is not an error ~
            anything on the page will catch"
           name))
  octets)

(defun %wet (name amount)
  (unless (and (realp amount) (<= 0 amount))
    (error "space ~a is ~s wet; that is a share of the mix heard through the ~
            room and it cannot be negative. A negative one inverts the tail, ~
            which cancels against the dry path instead of adding to it"
           name amount))
  (float amount 1.0))

(defun space (name &key impulse (wet 0.0) (fade +fade+))
  "Declare NAME as an acoustic place with IMPULSE as its response, WET of the
mix heard through it, arriving over FADE seconds.

IMPULSE MAY BE OMITTED ONCE THE SPACE EXISTS, and that is what makes this the
only verb there is. A game declares its corridor once with the octets, and then
sets its wet level every tick by calling this again with a number -- the same
call, the same name, the response it already had. There is no second function
because there is no second thing: the room and how much of it you are in are one
state and this is it, whole.

A WET LEVEL DOES NOT NOTIFY THE REGISTRY AND A RESPONSE DOES. LGE2/GAME/SERVE
resends a changed declaration to every client and prints a line saying so, and a
game turning a wet level every tick would do that sixty times a second. A turn
is just a turn; new octets are a redefinition.

Answers the name, as every registering function in this tree does."
  (let ((held (named name)))
    (when (and (null held) (null impulse))
      (error "no space is declared as ~s and this call carries no impulse ~
              response, so there is nothing to be wet with. Declare it once ~
              with its octets; after that a wet level alone is enough"
             name))
    (%wet name wet)
    (cond
      ((null impulse)
       (setf (wet held) (%wet name wet)
             (fade held) (float fade 1.0)))
      (t
       (%impulse name impulse)
       (when held (bulk:unship :space name))
       (d:keep! *spaces* name
                (make-instance 'space
                               :name name :impulse impulse
                               :url (bulk:ship :space name (list impulse)
                                               :type "audio/wav" :always t)
                               :wet (%wet name wet)
                               :fade (float fade 1.0)))
       (registry:changed :space name))))
  name)

(defmacro defspace (name &body options)
  `(space ,name ,@options))

(defun frame-of (s)
  (wire:space :name (name s) :url (url s) :wet (wet s) :fade (fade s)
              :stop nil))

(defun silence (name)
  "Drop the space called NAME and take its response out of the asset path. The
frame is answered and not sent, this file holding no socket. NIL for a name
nobody declared, which is not an error."
  (let ((held (named name)))
    (when held
      (bulk:unship :space name)
      (d:drop! *spaces* name)
      (registry:changed :space name)
      (wire:space :name name :stop t))))

(defun forget (name) (silence name))

(defun hush ()
  "Drop every space, and answer (KEY . FRAME) pairs that say so. Paired for the
reason LGE2/AUDIO/EMITTER:HUSH is: a stop lands in the slot the state landed in,
and one sent unkeyed leaves the echo holding the old payload."
  (loop :for name :in (mapcar #'name (spaces))
        :for frame := (silence name)
        :when frame :collect (cons (wire:space-key name) frame)))

(defun frames ()
  "Every space as a frame under the key it lands in, for the greeting."
  (loop :for s :in (spaces)
        :collect (cons (wire:space-key (name s)) (frame-of s))))
