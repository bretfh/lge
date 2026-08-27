(defpackage #:lge2/game/knob
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data))
  (:documentation "Numbers worth turning while the game runs, by the name you
turn them under.

A DEBUGGING AFFORDANCE AND NOT A CONFIGURATION SYSTEM. Every number here is
already a special variable that a REPL could SETF directly; what this adds is
that the set of them is enumerable, so a session can ask what there is to try
without reading the source, and later so something on the page can list them.

It is here because two examples had written it identically. KNOB and KNOBS were
character-for-character the same in examples/stage and examples/flock, which is
the clearest evidence there is that a thing belongs to the engine rather than to
a game.

A knob names a symbol and not a value, so the variable stays the one the game's
own code reads. Turning one is visible on the next frame for the same reason
redefining a function is: nothing captured it.")
  (:export #:defknob #:knob #:knobs #:knob-value #:forget-knob))
(in-package #:lge2/game/knob)

(defvar *knobs* (d:table))

(defun knob-of (name)
  (or (car (d:at (d:all *knobs*) name))
      (error "no knob called ~s; there is ~{~s~^ ~}"
             name (sort (d:keys (d:all *knobs*)) #'string< :key #'string))))

(defun turn (name place &key after &allow-other-keys)
  "Register PLACE, a symbol naming a special, under NAME.

AFTER is called with no arguments once the value has been set, for a knob whose
number was baked into something at declaration time. An animation clip holds the
keyframes it was declared with and not the numbers they came from, so a knob that
moves one has to redeclare it -- and a knob that appears to do nothing is a knob
lying about what it is for. Open, and a plist, because the engine cannot know
what a game bakes."
  (unless (symbolp place)
    (error "a knob names a symbol, and ~s is not one" place))
  (d:keep! *knobs* name (cons place after))
  name)

(defmacro defknob (name place &body options)
  `(turn ,name ',place ,@options))

(defun forget-knob (name)
  (d:drop! *knobs* name))

(defun knob-after (name)
  (cdr (d:at (d:all *knobs*) name)))

(defun knob-value (name)
  (symbol-value (knob-of name)))

(defun knobs ()
  "Every knob and what it is set to, sorted, for reading at a REPL."
  (sort (mapcar (lambda (name) (list name (symbol-value (knob-of name))))
                (d:keys (d:all *knobs*)))
        #'string< :key (lambda (row) (string (first row)))))

(defun knob (name value)
  "Turn the knob called NAME to VALUE.

Floated, because every knob so far is one and a game reading a rational out of a
special it declared as a float is a type error a long way from here. A knob that
wants to be an integer can be turned with SETF on its own variable, which is all
this ever was."
  (let ((place (knob-of name))
        (after (knob-after name)))
    (setf (symbol-value place) (float value 1.0))
    (when after (funcall after))
    (symbol-value place)))
