(defpackage #:lisp-graphics/wire/space
  (:use #:cl #:lisp-graphics/wire/frame)
  (:shadow #:space)
  (:documentation "The room a sound is in, and how much of it is heard.

An impulse response and a wet level. The response is a URL fetched over HTTP and
decoded exactly as a clip is, because it is one. Declaration and state are one
frame: a game says what a corridor sounds like and how much of it it is standing
in, and both are the answer to the same question -- so this is idempotent and
whole, keyed by NAME, and LISP-GRAPHICS/SERVE/ECHO makes an unchanged one a string
comparison.

Two spaces at once is a crossfade, which is what a threshold is: one response
falls away while another rises, and that is two wet levels a game sets.")
  (:export #:space #:space-name #:space-url #:space-wet #:space-fade
           #:space-stop #:space-key))
(in-package #:lisp-graphics/wire/space)

(defun space-key (name)
  "The slot a space's state lands in on the client.

Spelled here for the reason LISP-GRAPHICS/WIRE/SOUND:EMIT-KEY is: the key must be exactly
the slot the receiver files the frame under, and one image has to say it where
both read it."
  (concatenate 'string "space:" name))

(defframe space ()
  (name :string)
  (url :string)
  (wet :float)
  (fade :float)
  (stop :bool))
