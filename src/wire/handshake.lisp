(defpackage #:lge2/wire/handshake
  (:use #:cl #:lge2/wire/frame)
  (:documentation "The frames the engine itself sends, before any game has said
anything.

WELCOME goes out the moment a socket opens and carries the server's schema hash.
HELLO comes back with the client's. If they differ, the bundle in the browser
was built from different sources than the image serving it, and every later
frame is a guess: the server says so with FAULT and stops rather than letting a
renderer look broken for an hour.

No :LOCAL-NICKNAMES: the client loads this file.")
  (:export #:welcome #:hello #:fault
           #:welcome-id #:welcome-schema #:hello-schema
           #:fault-about #:fault-detail))
(in-package #:lge2/wire/handshake)

(defframe welcome ()
  (id :string)
  (schema :int))

(defframe hello (:from :client)
  (schema :int))

(defframe fault ()
  (about :string)
  (detail :string))
