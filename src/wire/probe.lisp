(defpackage #:lisp-graphics/wire/probe
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "A round trip, measured from the page.

PING goes up with the page's clock and a sequence number and PONG comes straight
back with both, from the socket layer and not from the game, so what it measures
is the wire and the server's socket thread and nothing a tick does. The client
keeps the stamp against the sequence it sent, so the echo is a courtesy to a
harness standing in for a browser rather than the thing the page relies on.

THE STAMP IS WHOLE MILLISECONDS. performance.now is a double and a :FLOAT here
is single on the server, which at the fifth hour of a session is a stamp
rounded to the nearest half millisecond and a round trip that jitters by that
much for no reason. A millisecond is finer than anything this measures.")
  (:export #:ping #:ping-stamp #:ping-seq
           #:pong #:pong-stamp #:pong-seq))
(in-package #:lisp-graphics/wire/probe)

(defframe ping (:from :client)
  (stamp :int)
  (seq :int))

(defframe pong ()
  (stamp :int)
  (seq :int))
