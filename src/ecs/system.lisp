(defpackage #:lisp-graphics/ecs/system
  (:use #:cl)
  (:shadow #:phase)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:component #:lisp-graphics/ecs/component))
  (:documentation "DEFSYSTEM and DEFPHASE, in the registry shape.

A system says which components it reads and which it writes, and that
declaration is the whole input to the scheduler. Naming one that is not declared
is an ERROR and never a warning: a typo there does not fail, it makes two
systems appear not to conflict, and they then run in the same wave and race.

A keyword passes through as a resource name, so a system that broadcasts or
writes a spatial index declares itself in the same vocabulary as one that
touches a component.

:SPLIT says the system's range may be divided across workers. It is a promise
about WRITES only -- the scheduler already puts anything that writes what this
reads in another wave, so cross-entity READS are safe by construction. It says:
this writes no row but the one it is visiting, and its result does not depend on
the order it visits them in.")
  (:export #:system #:defsystem #:systems #:named #:forget #:in-phase
           #:phase #:defphase #:phases #:phase-order #:*epoch*
           #:sys-name #:sys-run #:sys-phase #:sys-reads #:sys-writes #:sys-split
           #:key-of))
(in-package #:lisp-graphics/ecs/system)

(defvar *systems* (d:table))
(defvar *phases* (d:table))
(defvar *epoch* (d:box 0)
  "Bumped whenever a declaration changes, so anything derived from them knows
to be worked out again.")

(defclass system ()
  ((name :initarg :name :reader sys-name)
   (run :initarg :run :reader sys-run)
   (phase :initarg :phase :reader sys-phase)
   (reads :initarg :reads :reader sys-reads)
   (writes :initarg :writes :reader sys-writes)
   (split :initarg :split :reader sys-split)))

(defmethod print-object ((s system) stream)
  (print-unreadable-object (s stream :type t)
    (format stream "~a in ~a" (sys-name s) (sys-phase s))))

(defclass phase ()
  ((name :initarg :name :reader phase-name)
   (before :initarg :before :reader phase-before)
   (after :initarg :after :reader phase-after)))

(defun named (name)
  (d:at (d:all *systems*) name))

(defun systems ()
  (d:vals (d:all *systems*)))

(defun phases ()
  (d:vals (d:all *phases*)))

(defun forget (name)
  (d:drop! *systems* name)
  (d:swap! *epoch* #'1+))

(defun key-of (s)
  "A system's name as a string two images agree on, package and all.

The schedule sorts by this and never by the order things were declared in, so a
file loaded in a different order still gives the same waves."
  (let ((n (sys-name s)))
    (concatenate 'string (package-name (symbol-package n)) ":" (symbol-name n))))

(defun phase (name &key before after)
  (d:keep! *phases* name (make-instance 'phase :name name :before before
                                               :after after))
  (d:swap! *epoch* #'1+)
  name)

(defmacro defphase (name &body options)
  `(phase ,name ,@options))

(defun phase-order ()
  "Every declared phase, in an order that honours what they said about each
other, and settled by name where they said nothing.

A cycle is an error rather than an arbitrary order: two phases each claiming to
be after the other is a mistake in the declarations, not something to resolve."
  (let* ((all (sort (mapcar #'phase-name (phases)) #'string< :key #'symbol-name))
         (edges (loop :for p :in (phases)
                      :append (loop :for b :in (alexandria:ensure-list
                                                (phase-before p))
                                    :collect (cons (phase-name p) b))
                      :append (loop :for a :in (alexandria:ensure-list
                                                (phase-after p))
                                    :collect (cons a (phase-name p)))))
         (out '()))
    (loop :while all
          :do (let ((ready (remove-if (lambda (n)
                                        (find-if (lambda (e)
                                                   (and (eq (cdr e) n)
                                                        (member (car e) all)))
                                                 edges))
                                      all)))
               (unless ready
                 (error "these phases cannot be ordered, they name each other: ~s"
                        all))
               (setf out (append out ready)
                     all (set-difference all ready))))
    out))

(defun %check (names what who)
  (dolist (n names names)
    (unless (or (keywordp n) (component:named n))
      (error "~a of system ~a names ~s, which is not a declared component. ~
              A name that is not there does not fail, it makes two systems look ~
              as though they do not conflict."
             what who n))))

(defun system (name &key run phase reads writes split &allow-other-keys)
  (unless (d:at (d:all *phases*) phase)
    (error "system ~a is in phase ~s, which is not declared" name phase))
  (%check reads "the reads" name)
  (%check writes "the writes" name)
  (d:keep! *systems* name
           (make-instance 'system :name name :run run :phase phase
                                  :reads reads :writes writes :split split))
  (d:swap! *epoch* #'1+)
  name)

(defun in-phase (which)
  (sort (remove-if-not (lambda (s) (eq which (sys-phase s))) (systems))
        #'string< :key #'key-of))

(defmacro defsystem (name options &body body)
  "Declare a system called NAME. OPTIONS is a plist taking :PHASE, :READS,
:WRITES and :SPLIT, and anything else is passed through. The body is a function
of one argument, bound to DT.

:READS and :WRITES are quoted rather than spliced. Splicing the plist is the
obvious thing and is wrong: (:reads (pos vel)) then reaches the call as a form,
so it calls POS with the value of VEL, and what you get is an unbound variable
naming a component that is sitting right there in the source."
  (let ((dt (intern "DT" (symbol-package name)))
        (extra (loop :for (key value) :on options :by #'cddr
                     :unless (member key '(:phase :reads :writes :split))
                       :append (list key value))))
    `(progn
       (defun ,name (,dt)
         (declare (ignorable ,dt))
         ,@body)
       (system ',name :run #',name
                      :phase ,(getf options :phase)
                      :reads ',(getf options :reads)
                      :writes ',(getf options :writes)
                      :split ,(getf options :split)
                      ,@extra)
       ',name)))
