(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/agrees
  (:use #:cl #:lisp-graphics/ecs/component #:lisp-graphics/ecs/iterate)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:sys #:lisp-graphics/ecs/system)
                    (#:store #:lisp-graphics/ecs/store)
                    (#:world #:lisp-graphics/ecs/world)
                    (#:pool #:lisp-graphics/run/pool)
                    (#:schedule #:lisp-graphics/ecs/schedule)
                    (#:command #:lisp-graphics/ecs/command)))
(in-package #:lisp-graphics/test/agrees)

(defvar *checks* 0)
(defvar *failures* 0)
(defparameter +ticks+ 200)
(defparameter +entities+ 900)
(defparameter +splits+ 7)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defcomponent pos (x :f32) (y :f32))
(defcomponent vel (dx :f32) (dy :f32))
(defcomponent heat (v :f32))

(sys:defphase :simulate)
(sys:defphase :settle :after :simulate)

(sys:defsystem move (:phase :simulate :reads (pos vel) :writes (pos) :split t)
  (do-entities (e pos vel)
    (incf (pos-x e) (* (vel-dx e) dt))
    (incf (pos-y e) (* (vel-dy e) dt))))

(sys:defsystem cool (:phase :simulate :reads (heat) :writes (heat) :split t)
  (do-entities (e heat)
    (setf (heat-v e) (* (heat-v e) 0.99))))

(sys:defsystem bounce (:phase :settle :reads (pos) :writes (vel) :split t)
  (do-entities (e pos vel)
    (when (or (< (pos-x e) 0.0) (> (pos-x e) 500.0))
      (setf (vel-dx e) (- (vel-dx e))))
    (when (or (< (pos-y e) 0.0) (> (pos-y e) 500.0))
      (setf (vel-dy e) (- (vel-dy e))))))

(defun build (seed)
  (let ((w (world:make-world)))
    (world:with-world w
      (ensure-pos-store) (ensure-vel-store) (ensure-heat-store)
      (let ((state (sb-ext:seed-random-state seed)))
        (dotimes (i +entities+)
          (let ((e (world:spawn)))
            (add-pos e :x (random 500.0 state) :y (random 500.0 state))
            (add-vel e :dx (- (random 60.0 state) 30.0)
                       :dy (- (random 60.0 state) 30.0))
            (when (zerop (mod i 4))
              (add-heat e :v (random 1.0 state)))))))
    w))

(defun snapshot (w)
  "Every store, in name order: its count, its dense array VERBATIM, and each
column.

Unsorted, deliberately. Dense order IS iteration order, so two worlds whose
dense arrays are permutations of each other agree this tick and diverge on the
next; sorting would hide the divergence for exactly one tick and then report it
somewhere unrelated."
  (world:with-world w
    (loop :for c :in (components)
          :for s := (world:store-of (id-of c))
          :for n := (store:store-count s)
          :collect (list (name-of c)
                         n
                         (coerce (subseq (store:store-dense s) 0 n) 'list)
                         (loop :for i :below (length (fields-of c))
                               :collect (coerce (subseq (svref (store:store-columns s) i)
                                                        0 n)
                                                'list))))))

(defun tick-world (w dt pool)
  (world:with-world w
    (let ((pool:*pool* pool)
          (schedule:*splits* +splits+))
      (schedule:run-tick dt))))

(check "a phase becomes waves that put a conflict later"
       (let ((names (mapcar (lambda (wave) (mapcar #'sys:sys-name wave))
                            (schedule:schedule :simulate))))
         (and (= 1 (length names))
              (equal '(cool move) (sort (copy-list (first names)) #'string<
                                        :key #'symbol-name)))))

(check "two systems that share nothing land in one wave"
       (not (schedule:conflictp (sys:named 'move) (sys:named 'cool))))

(check "a writer and a reader of the same component conflict"
       (schedule:conflictp (sys:named 'move) (sys:named 'bounce)))

(defun mentions (form thing)
  "Whether THING appears anywhere in FORM, as a tree and not as printed text."
  (cond ((equal form thing) t)
        ((consp form) (or (mentions (car form) thing)
                          (mentions (cdr form) thing)))
        (t nil)))

(defparameter +looked-up+
  '(lisp-graphics/ecs/component:id-of (lisp-graphics/ecs/component:named 'pos))
  "The form a component id has to be read through where the code runs.

AN ID IS A COUNTER IN DECLARATION ORDER, so which number a component gets
depends on what else was loaded before it, and a macro that expanded to the
number wrote that answer into a fasl. Load that fasl into an image where another
system declared two components first and every column read belongs to somebody
else -- not a crash, a store with the wrong number of columns. examples/orrery
compiled alone and read examples/flock's POSITION where it wanted its own ORBIT,
and what said so was an AREF past the end of a two-element vector.")

(check "a component id is looked up where the code runs and not baked into it"
       (mentions (macroexpand-1 '(with-columns ((x pos x)) x)) +looked-up+))

(check "the same is true of do-entities"
       (mentions (macroexpand-1 '(do-entities (e pos vel) e)) +looked-up+))

(check "the waves do not care what order the systems were declared in"
       (let ((before (mapcar (lambda (w) (mapcar #'sys:sys-name w))
                             (schedule:schedule :simulate))))
         (sys:system 'cool :run (sys:sys-run (sys:named 'cool)) :phase :simulate
                       :reads '(heat) :writes '(heat) :split t)
         (equal before (mapcar (lambda (w) (mapcar #'sys:sys-name w))
                               (schedule:schedule :simulate)))))

(check "a system naming a component nobody declared does not register"
       (handler-case (progn (sys:system 'bogus :run (lambda (dt) dt) :phase :simulate
                                            :reads '(nonesuch) :writes '())
                            nil)
         (error () t)))

(check "a system in a phase nobody declared does not register"
       (handler-case (progn (sys:system 'bogus :run (lambda (dt) dt) :phase :nowhere
                                            :reads '() :writes '())
                            nil)
         (error () t)))

(check "phases run in the order they declared"
       (equal '(:simulate :settle) (sys:phase-order)))

(check "a split range covers everything exactly once"
       (let ((seen (make-array 100 :initial-element 0)))
         (dotimes (k +splits+)
           (let ((*slice* (cons k +splits+)))
             (multiple-value-bind (lo hi) (span 100)
               (loop :for i :from lo :below hi :do (incf (aref seen i))))))
         (every (lambda (x) (= x 1)) seen)))

(let ((a (build 20260825))
      (b (build 20260825))
      (workers (pool:make-pool 8))
      (diverged nil))
  (check "two worlds from one seed start identical"
         (equal (snapshot a) (snapshot b)))
  (check "serial and pooled agree on every one of two hundred ticks"
         (progn
           (dotimes (n +ticks+)
             (unless diverged
               (tick-world a (/ 1.0 60) nil)
               (tick-world b (/ 1.0 60) workers)
               (unless (equal (snapshot a) (snapshot b))
                 (setf diverged n))))
           (when diverged
             (fail "they parted company on tick ~a" diverged))
           (null diverged)))
  (pool:stop-pool workers))

(let ((a (build 7)) (b (build 7)))
  (check "splitting a range does not change what comes out of it"
         (progn
           (dotimes (n 50)
             (world:with-world a
               (let ((pool:*pool* nil) (schedule:*splits* 1))
                 (schedule:run-tick (/ 1.0 60))))
             (world:with-world b
               (let ((pool:*pool* nil) (schedule:*splits* 13))
                 (schedule:run-tick (/ 1.0 60)))))
           (equal (snapshot a) (snapshot b)))))

(defcomponent doomed (n :u32))

(sys:defsystem reap (:phase :settle :reads (doomed) :writes (doomed) :split t)
  (do-entities (e doomed)
    (if (zerop (doomed-n e))
        (command:drop 'doomed e)
        (decf (doomed-n e)))))

(let ((w (build 5)))
  (check "a system may not change shape while a wave is running"
         (world:with-world w
           (let ((caught nil))
             (dotimes (i 60)
               (let ((e (world:spawn)))
                 (add-doomed e :n (mod i 3))))
             (let ((before (rows-of 'doomed)))
               (let ((pool:*pool* nil) (schedule:*splits* 5))
                 (schedule:run-tick (/ 1.0 60)))
               (setf caught (< (rows-of 'doomed) before)))
             caught))))

(let ((a (build 11)) (b (build 11)) (workers (pool:make-pool 8)))
  (world:with-world a (dotimes (i 60) (add-doomed (world:spawn) :n (mod i 4))))
  (world:with-world b (dotimes (i 60) (add-doomed (world:spawn) :n (mod i 4))))
  (check "deferred drops land the same way serial and pooled"
         (progn
           (dotimes (n 30)
             (world:with-world a
               (let ((pool:*pool* nil) (schedule:*splits* 7))
                 (schedule:run-tick (/ 1.0 60))))
             (world:with-world b
               (let ((pool:*pool* workers) (schedule:*splits* 7))
                 (schedule:run-tick (/ 1.0 60)))))
           (equal (snapshot a) (snapshot b))))
  (pool:stop-pool workers)
  (sys:forget 'reap))

(defvar *drift* 0.0)

(sys:defsystem creep (:phase :settle :reads (pos) :writes (:drift) :split t)
  (do-entities (e pos)
    (setf *drift* (+ (* *drift* 0.5) (pos-x e)))))

(let ((a (build 99)) (b (build 99)) (caught nil)
      (workers (pool:make-pool 8)))
  (check "the check can still see a system that depends on order"
         (progn
           (dotimes (n 40)
             (setf *drift* 0.0)
             (world:with-world a
               (let ((pool:*pool* nil) (schedule:*splits* 1))
                 (schedule:run-tick (/ 1.0 60))))
             (let ((one *drift*))
               (setf *drift* 0.0)
               (world:with-world b
                 (let ((pool:*pool* workers) (schedule:*splits* 9))
                   (schedule:run-tick (/ 1.0 60))))
               (unless (= one *drift*) (setf caught t))))
           caught))
  (pool:stop-pool workers)
  (sys:forget 'creep))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
