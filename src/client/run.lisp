(defpackage #:lge2/client/run
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:element #:say #:complain #:aget #:alen)
  (:import-from #:lge2/client/net #:connect #:on #:send)
  (:import-from #:lge2/client/gl #:init #:add-program #:clear #:viewport
                #:draw-quads #:set-1f)
  (:import-from #:lge2/wire/shaders #:shaders-programs)
  (:import-from #:lge2/wire/scene #:config-width #:config-height #:config-clear
                #:config-program #:config-shape #:scene-packed #:scene-tint
                #:scene-count #:scene-time #:act)
  (:export #:boot #:give-back #:*canvas* #:*packed* #:*count* #:*program*
           #:*readback*))
(in-package #:lge2/client/run)

(defvar *canvas* nil)
(defvar *packed* nil)
(defvar *tint* nil)
(defvar *count* 0)
(defvar *time* 0.0)
(defvar *program* nil)
(defvar *shape* nil)
(defvar *width* 960)
(defvar *height* 540)
(defvar *clear* '(0.05 0.05 0.07))
(defvar *ready* nil)
(defvar *readback* nil
  "Whether this page was asked to hand its canvas back rather than be looked at.

A harness driving a real browser has no way to see a canvas: a screenshot races
the compositor and reports black, and a page holding a live socket and a
requestAnimationFrame loop never goes idle, so headless virtual time never
finishes. In this mode the page draws one frame, writes the canvas into the DOM
as a data URL, and CLOSES THE SOCKET so it has nothing left to do.")
(defvar *given-back* nil)

(defun %shaders (frame)
  (let ((programs (shaders-programs frame)))
    (dotimes (i (alen programs))
      (let* ((p (aget programs i))
             (name (clstring (oget p "name"))))
        (add-program name (oget p "vertex") (oget p "fragment")
                     (oget p "uniforms"))
        (say (concatenate 'string "program ok: " name))))
    (setf *ready* t)))

(defun %config (frame)
  (let ((clear (config-clear frame)))
    (setf *width* (config-width frame)
          *height* (config-height frame)
          *program* (config-program frame)
          *shape* (config-shape frame))
    (unless (eq clear nil)
      (setf *clear* (list (aget clear 0) (aget clear 1) (aget clear 2))))
    (setf (oget *canvas* "width") *width*
          (oget *canvas* "height") *height*)
    (viewport *width* *height*)))

(defun %scene (frame)
  (setf *packed* (scene-packed frame)
        *tint* (scene-tint frame)
        *count* (scene-count frame)
        *time* (scene-time frame)))

(defun draw ()
  (clear (first *clear*) (second *clear*) (third *clear*))
  (when (and *ready* *program* *packed* (plusp *count*))
    (set-1f *program* "u_time" *time*)
    (draw-quads *program* *packed* *tint* *count* *width* *height* *shape*)))

(defun give-back ()
  "The canvas as a PNG data URL, in the DOM, and the socket shut."
  (setf *given-back* t)
  (let ((url (clstring ((oget *canvas* "toDataURL") "image/png")))
        (box (element "readback")))
    (unless (or (eq box nil) (eq box #j:null))
      (setf (oget box "textContent") url))
    (setf (oget #j:document "title")
          (concatenate 'string "READBACK-" (clstring (#j:String (length url)))))
    (let ((socket (lge2/client/net:socket)))
      (unless (or (eq socket nil) (eq socket #j:null))
        ((oget socket "close"))))))

(defun %tick (stamp)
  (declare (ignore stamp))
  (handler-case (draw)
    (error (e) (complain (concatenate 'string "the frame threw: "
                                     (princ-to-string e)))))
  (if (and *readback* (not *given-back*) *ready* (plusp *count*))
      (handler-case (give-back)
        (error (e) (complain (concatenate 'string "readback: "
                                          (princ-to-string e)))))
      (#j:requestAnimationFrame #'%tick)))

(defun %named-key (event)
  (oget event "code"))

(defun %watch-input ()
  ((oget #j:window "addEventListener") "keydown"
   (lambda (event)
     (unless (clbool (oget event "repeat"))
       (send (act :name (%named-key event) :down t :x 0.0 :y 0.0)))))
  ((oget #j:window "addEventListener") "keyup"
   (lambda (event)
     (send (act :name (%named-key event) :down nil :x 0.0 :y 0.0))))
  ((oget *canvas* "addEventListener") "pointerdown"
   (lambda (event)
     (let ((box ((oget *canvas* "getBoundingClientRect"))))
       (send (act :name "pointer" :down t
                  :x (- (oget event "clientX") (oget box "left"))
                  :y (- (oget event "clientY") (oget box "top"))))))))

(defun boot ()
  (handler-case
      (progn
        (setf *canvas* (element "view"))
        (when (or (eq *canvas* nil) (eq *canvas* #j:null))
          (error "the page has no canvas called view"))
        (setf *readback*
              (and (search "readback"
                           (clstring (oget #j:window:location "search")))
                   t))
        (init *canvas* *readback*)
        (on "shaders" #'%shaders)
        (on "config" #'%config)
        (on "scene" #'%scene)
        (connect)
        (%watch-input)
        (#j:requestAnimationFrame #'%tick)
        (say "lge2 client up"))
    (error (e)
      (complain (concatenate 'string "the client did not start: "
                             (princ-to-string e))))))

(boot)
