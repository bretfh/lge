(defpackage #:lge2/wire/handshake
  (:use #:cl #:lge2/wire/frame)
  (:documentation "The frames the engine itself sends, before any game has said
anything.

WELCOME goes out the moment a socket opens and carries the server's schema hash.
HELLO comes back with the client's. If they differ, the bundle in the browser
was built from different sources than the image serving it, and every later
frame is a guess: the server says so with FAULT and stops rather than letting a
renderer look broken for an hour.

READY IS A DIFFERENT QUESTION FROM HELLO AND ARRIVES SECONDS LATER. Hello says
the two images agree; ready says the browser has drawn. Between them it boots a
whole Lisp, compiles a shader and uploads a mesh, and the meter caught what that
costs: examples/flock spent 99.8 per cent of a connection -- one megabyte, fifty
five frames -- broadcasting boid positions at a page that could not draw any of
them. A greeting is worth sending to a client that cannot yet draw, because it
is what lets it start. A tick is not.

No :LOCAL-NICKNAMES: the client loads this file.")
  (:export #:welcome #:hello #:ready #:fault
           #:welcome-id #:welcome-schema #:hello-schema #:ready-frames
           #:fault-about #:fault-detail))
(in-package #:lge2/wire/handshake)

(defframe welcome ()
  (id :string)
  (schema :int))

(defframe hello (:from :client)
  (schema :int))

(defframe ready (:from :client)
  (frames :int))

(defframe fault ()
  (about :string)
  (detail :string))
