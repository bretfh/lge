(defpackage #:lisp-graphics/game
  (:use #:cl)
  (:documentation "Subclass GAME. Specialize SETUP to initialize resources,
TICK to update the simulation in seconds, and TEARDOWN to release them.
Methods can be redefined between frames. Browser serving is optional.")
  (:import-from #:lisp-graphics/game/protocol
                #:game #:setup #:tick #:teardown #:act #:greet #:declared)
  (:export #:game #:setup #:tick #:teardown #:act #:greet #:declared))
