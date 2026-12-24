(defpackage #:lisp-graphics/client/arrive
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/wire/frame #:decode #:absent-p)
  (:import-from #:lisp-graphics/client/render #:accept-draws #:keep-draw #:layout-named)
  (:import-from #:lisp-graphics/client/mesh #:mesh-named #:add-instances)
  (:import-from #:lisp-graphics/client/blend #:keep-rows)
  (:import-from #:lisp-graphics/client/instances #:accept-shared-draws)
  (:documentation "A draws frame for a key already seen, handled without one Lisp string.")
  (:export #:arrive-draws))
(in-package #:lisp-graphics/client/arrive)

(defvar *seen* (new #j:Object))

(defun %remember (pass mesh which)
  (let ((key (concatenate 'string (clstring pass) "/" (clstring mesh)))
        (layout (layout-named (clstring which))))
    (when layout
      (let ((rec (new #j:Object)))
        (setf (oget rec "key") key
              (oget rec "pass") (clstring pass)
              (oget rec "mesh") (clstring mesh)
              (oget rec "which") which
              (oget rec "layout") layout
              (oget rec "layouts") lisp-graphics/client/render::*layouts*)
        rec))))

(defun arrive-draws (parsed)
  (let ((pass (oget parsed "pass"))
        (mesh (oget parsed "mesh"))
        (which (oget parsed "layout"))
        (count (oget parsed "instances"))
        (data (oget parsed "data")))
    (cond
      ((not (absent-p (oget parsed "drawId"))) (accept-draws parsed))
      ((not (absent-p (oget parsed "from")))
       (accept-shared-draws parsed))
      ((or (absent-p pass) (absent-p mesh) (absent-p which) (absent-p data)
            (absent-p count) (not (plusp count)))
       (accept-draws parsed))
      (t
        (let* ((js ((oget pass "concat") "/" mesh))
               (held (oget *seen* js))
               (rec (if (and (not (eq held #j:undefined))
                             (eq (oget held "layouts") lisp-graphics/client/render::*layouts*)
                             (eq (oget held "which") which))
                        held
                        (setf (oget *seen* js) (%remember pass mesh which)))))
          (if (or (null rec) (null (mesh-named (oget rec "mesh"))))
              (accept-draws parsed)
              (let ((bytes (decode :u8-blob data))
                    (key (oget rec "key"))
                    (layout (oget rec "layout")))
                (keep-rows key layout count bytes)
                (add-instances key layout bytes)
                (keep-draw key (oget rec "pass") (oget rec "mesh") count (oget parsed "textures")))))))))
