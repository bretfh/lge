(defpackage #:lisp-graphics/ecs/world
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data) (#:store #:lisp-graphics/ecs/store))
  (:documentation "Which entities exist, and every component's rows.

An entity is an index and nothing else. What survives a tick is a REF, which
carries a generation alongside the index, so an id held across a destruction
does not silently name whatever was made next.

Freed indices come back last in first out, deliberately: recycling immediately
means a stale ref is caught by the next spawn rather than a thousand ticks
later.")
  (:export #:world #:make-world #:*world* #:with-world #:*materialise*
           #:store-of #:ensure-store #:store-count-of
           #:spawn #:kill #:alive-p #:live-count #:high #:reset
           #:ref-of #:index-of #:generation-of))
(in-package #:lisp-graphics/ecs/world)

(defstruct (world (:constructor %world))
  (stores (make-array 0 :adjustable t :fill-pointer 0))
  (gens (make-array 0 :element-type '(unsigned-byte 32))
        :type (simple-array (unsigned-byte 32) (*)))
  (free (make-array 0 :element-type '(unsigned-byte 32))
        :type (simple-array (unsigned-byte 32) (*)))
  (freed 0 :type fixnum)
  (high 0 :type fixnum)
  (cap 0 :type fixnum))

(defvar *world* nil)
(lisp-graphics/app/runtime:register-local '*world* (constantly nil))

(defvar *materialise* nil
  "How to build a store this world has not got, given a component id.

A hook, because the answer lives in the component registry and this file loads
before it. COMPONENT fills it in. Without it a component declared at the REPL
after a world was made is invisible to that world, and the first thing to touch
it indexes past the end of the store vector.")

(defun make-world ()
  (%world))

(defmacro with-world (world &body body)
  `(let ((*world* ,world)) ,@body))

(defun ensure-store (id name fields &optional (world *world*))
  "The store for component ID in WORLD, made if this world has not got one.

A world does not know what components exist until one is used in it, so a
component declared at the REPL after a world was made reaches that world the
first time anything touches it rather than needing the world rebuilt."
  (let ((stores (world-stores world)))
    (loop :while (<= (fill-pointer stores) id)
          :do (vector-push-extend nil stores))
    (or (aref stores id)
        (setf (aref stores id) (store:make-store name fields)))))

(defun store-of (id &optional (world *world*))
  "The store for component ID, made on demand if this world has not got one."
  (let ((stores (world-stores world)))
    (if (and (< id (fill-pointer stores)) (aref stores id))
        (aref stores id)
        (funcall *materialise* id world))))

(defun store-count-of (id)
  (store:store-count (store-of id)))

(defun high (&optional (world *world*))
  (world-high world))

(defun live-count (&optional (world *world*))
  (- (world-high world) (world-freed world)))

(defun %widen (array n)
  (let ((out (make-array n :element-type '(unsigned-byte 32)
                           :initial-element 0)))
    (replace out array)
    out))

(defun %room-for (world n)
  (when (> n (world-cap world))
    (let ((size (max 64 n (* 2 (world-cap world)))))
      (setf (world-gens world) (%widen (world-gens world) size)
            (world-free world) (%widen (world-free world) size)
            (world-cap world) size))))

(defun spawn (&optional (world *world*))
  "A fresh entity index."
  (if (plusp (world-freed world))
      (let ((at (1- (world-freed world))))
        (setf (world-freed world) at)
        (aref (world-free world) at))
      (let ((e (world-high world)))
        (%room-for world (1+ e))
        (setf (world-high world) (1+ e))
        e)))

(defun kill (e &optional (world *world*))
  "Take E out of every store and put its index back."
  (loop :for s :across (world-stores world)
        :when s :do (store:drop-row s e))
  (%room-for world (1+ e))
  (setf (aref (world-gens world) e) (1+ (aref (world-gens world) e))
        (aref (world-free world) (world-freed world)) e)
  (incf (world-freed world))
  t)

(defun generation-of (e &optional (world *world*))
  (if (< e (length (world-gens world))) (aref (world-gens world) e) 0))

(defun ref-of (e &optional (world *world*))
  "E with its generation, for keeping across ticks."
  (logior (ash (generation-of e world) 32) e))

(defun index-of (r &optional (world *world*))
  "The entity R names, or NIL if that index has been reused since."
  (let ((e (logand r #xffffffff))
        (gen (ash r -32)))
    (and (= gen (generation-of e world)) e)))

(defun alive-p (e &optional (world *world*))
  (and (< e (world-high world))
       (loop :for i :below (world-freed world)
             :never (= e (aref (world-free world) i)))))

(defun reset (&optional (world *world*))
  (loop :for s :across (world-stores world) :when s :do (store:clear s))
  (setf (world-freed world) 0
        (world-high world) 0)
  world)
