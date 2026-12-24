(defpackage #:lisp-graphics/client/instances
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:aget #:alen)
  (:import-from #:lisp-graphics/wire/view #:instances-name #:instances-layout #:instances-count
                #:instances-data #:instances-key #:draws-pass #:draws-mesh #:draws-key
                #:draws-from #:draws-pick #:draws-patch-at #:draws-patch)
  (:import-from #:lisp-graphics/client/render #:keep-draw #:layout-named)
  (:import-from #:lisp-graphics/client/mesh #:add-instances #:mesh-named)
  (:import-from #:lisp-graphics/client/blend #:keep-rows #:blended-p #:spread)
  (:export #:accept-instances #:accept-shared-draws))
(in-package #:lisp-graphics/client/instances)

(defvar *sets* (new #j:Object))
(defvar *users* (new #j:Object))

(defun %set (key)
  (let ((held (oget *sets* key)))
    (if (eq held #j:undefined)
        (let ((set (new #j:Object)))
          (setf (oget set "users") (new #j:Array)
                (oget set "floats") nil
                (oget set "layout") nil
                (oget *sets* key) set))
        held)))

(defun %out (rec size)
  (let ((held (oget rec "out")))
    (if (and (not (eq held #j:undefined)) (= (alen held) size))
        held
        (setf (oget rec "out") (new #j:Float32Array size)))))

(defun %compose (rec set)
  (let ((floats (oget set "floats"))
        (layout (oget set "layout")))
    (when (and floats layout (mesh-named (oget rec "mesh")))
      (let* ((stride (/ (oget layout "stride") 4))
             (pick (oget rec "pick"))
             (n (if pick (alen pick) 0))
             (patch (oget rec "patch"))
             (at (oget rec "at"))
             (out (%out rec (* n stride))))
        (dotimes (i n)
          (let ((src (* (aget pick i) stride))
                (dst (* i stride)))
            (when (<= (+ src stride) (alen floats))
              ((oget out "set") ((oget floats "subarray") src (+ src stride)) dst))
            (when patch
              (setf (oget out (+ dst at)) (aget patch i)))))
        (when (plusp n)
          (add-instances (oget rec "key") layout (new #j:Uint8Array (oget out "buffer"))))
        (keep-draw (oget rec "key") (oget rec "pass") (oget rec "mesh") n)))))

(defun %spread (set)
  (let ((users (oget set "users")))
    (dotimes (i (alen users))
      (%compose (aget users i) set))))

(defun accept-instances (parsed)
  (let* ((key (instances-key (instances-name parsed)))
         (layout (layout-named (instances-layout parsed)))
         (count (instances-count parsed))
         (bytes (instances-data parsed)))
    (when (and layout bytes)
      (let ((set (%set key))
            (copy ((oget bytes "slice"))))
        (setf (oget set "layout") layout
              (oget set "floats") (new #j:Float32Array (oget copy "buffer")))
        (when (and (blended-p layout) (keep-rows key layout (or count 0) copy))
          (spread key (lambda (out)
                        (setf (oget set "floats") out)
                        (%spread set))))
        (%spread set)))))

(defun %leave (key)
  (let ((rec (oget *users* key)))
    (unless (eq rec #j:undefined)
      (let* ((users (oget (oget rec "set") "users"))
             (at ((oget users "indexOf") rec)))
        (when (>= at 0)
          ((oget users "splice") at 1))))))

(defun accept-shared-draws (parsed)
  (let* ((pass (draws-pass parsed))
         (mesh (draws-mesh parsed))
         (key (draws-key pass mesh))
         (set (%set (instances-key (draws-from parsed))))
         (rec (new #j:Object)))
    (%leave key)
    (setf (oget rec "key") key
          (oget rec "pass") pass
          (oget rec "mesh") mesh
          (oget rec "pick") (draws-pick parsed)
          (oget rec "patch") (draws-patch parsed)
          (oget rec "at") (or (draws-patch-at parsed) 0)
          (oget rec "set") set
          (oget *users* key) rec)
    ((oget (oget set "users") "push") rec)
    (cond ((oget set "floats") (%compose rec set))
          ((mesh-named mesh) (keep-draw key pass mesh 0)))))
