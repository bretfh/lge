(defpackage #:lisp-graphics/wire/repl
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "One form out, one answer back: the engine's own REPL channel.

There are two live images here and the browser's is only reachable through a
socket. The relay in src/serve/relay.lisp is the other way to reach it and it is
not this one on purpose: the relay is a byte-exact pipe between emacs and the
browser's slynk, and putting our own traffic down it means inventing
continuation ids beside SLY's and being wrong about one of them eventually. A
frame costs two declarations and competes with nothing.

ID IS WHAT MAKES AN ANSWER AN ANSWER. More than one page may hold the socket, so
one EVALUATE can be answered several times; and a REPL that asked, gave up
waiting, and asked again would otherwise read the first page's late answer as the
second question's result. The asking side keeps a slot per id and drops anything
it is no longer waiting for, which it can only do because the id came back.

BAD rather than a condition. There is nobody on the browser's side to take a
throw and the asking REPL is in the other image, so what went wrong travels as
the value, with BAD set to say that is what it is. The same shape src/client/
slynk.lisp already uses for SLY's :ABORT.

No :LOCAL-NICKNAMES: the client loads this file.")
  (:export #:evaluate #:said
           #:evaluate-id #:evaluate-form
           #:said-id #:said-value #:said-bad))
(in-package #:lisp-graphics/wire/repl)

(defframe evaluate ()
  (id :int)
  (form :string))

(defframe said (:from :client)
  (id :int)
  (value :string)
  (bad :bool))
