(require :asdf)
(asdf:load-system :stage)
(load (merge-pathnames "live-harness.lisp" *load-truename*))

(defpackage #:lisp-graphics/test/widget-live
  (:use #:cl)
  (:local-nicknames (#:page #:lisp-graphics/test/live-harness)
                    (#:serve #:lisp-graphics/game/serve)
                    (#:place #:lisp-graphics/ui/layout)
                    (#:wid #:lisp-graphics/ui/widget)
                    (#:ui #:lisp-graphics/ui/screen)))
(in-package #:lisp-graphics/test/widget-live)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (if ,form
                            (format t "~&  ok  ~a~%" ,name)
                            (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun report-and-exit ()
  (format t "~&~d checks, ~d failures~%" *checks* *failures*)
  (finish-output)
  (sb-ext:exit :code (if (plusp *failures*) 1 0)))

(setf *random-state* (make-random-state t))
(defparameter +port+ (+ 8700 (random 40)))
(defparameter +debug-port+ (+ 8750 (random 40)))
(defparameter +shot+ "output/widget-menu.png")
(defparameter +shot-after+ "output/widget-menu-pressed.png")

(defun rect-of (id)
  "Where the widget called ID landed, in the offscreen target's pixels."
  (let ((found nil))
    (place:walk (ui:placed-of (ui:named "menu"))
                (lambda (p)
                  (when (equal id (wid:widget-id (place:placed-node p)))
                    (setf found p))))
    (unless found (error "the menu has no widget called ~a" id))
    (list (place:placed-x found) (place:placed-y found)
          (place:placed-w found) (place:placed-h found))))

(defun canvas-middle-of (id)
  "The middle of ID's rectangle, in CANVAS pixels.

The offscreen target is magnified onto the canvas by the present pass, so the
ratio is the canvas's size over the target's, and it is this file's business to
know it for the same reason it is STAGE:PRESSED-AT's."
  (destructuring-bind (x y w h) (rect-of id)
    (let ((across (/ (float stage::*canvas-wide* 1.0) stage::*wide*))
          (down (/ (float stage::*canvas-high* 1.0) stage::*high*)))
      (list (round (* across (+ x (/ w 2))))
            (round (* down (+ y (/ h 2))))))))

(defun box-of-canvas ()
  "Where the canvas is on the page and how big it is being shown, as four
numbers: left, top, the width it is drawn at and the width it is drawn in."
  (page:page-js "var c=document.getElementById('view');var b=c.getBoundingClientRect();
                 return [b.left,b.top,b.width,b.height,c.width,c.height]"))

(defun viewport-of (canvas-x canvas-y)
  "CANVAS-X and CANVAS-Y as a point in the viewport, the way the operating
system would give one to the browser.

Through the rectangle and not straight through, because the whole point of the
check below is a canvas whose CSS size is not its pixel size."
  (let* ((box (box-of-canvas))
         (left (aref box 0)) (top (aref box 1))
         (shown-w (aref box 2)) (shown-h (aref box 3))
         (wide (aref box 4)) (high (aref box 5)))
    (list (round (+ left (* canvas-x (/ shown-w wide))))
          (round (+ top (* canvas-y (/ shown-h high)))))))

(defun press (id)
  (destructuring-bind (cx cy) (canvas-middle-of id)
    (destructuring-bind (vx vy) (viewport-of cx cy)
      (format t "~&      ~a at target ~a, canvas ~a,~a, viewport ~a,~a~%"
              id (rect-of id) cx cy vx vy)
      (page:click vx vy))))

(defun waited-for (test &key (seconds 6.0))
  (loop :repeat (max 1 (round (/ seconds 0.15)))
        :when (funcall test) :do (return t)
        :do (sleep 0.15)))

(serve:start 'stage:stage :port +port+)
(sleep 0.5)

(unwind-protect
     (progn

(check "the page comes up and holds a graph"
       (page:open-page (format nil "http://localhost:~d/" +port+) +debug-port+))

(check "nothing on the page has complained"
       (let ((text (page:fault-text)))
         (or (null text) (string= "" text)
             (fail "the page says: ~a" text))))

(check "the client was told the ui owns the mouse"
       (waited-for (lambda ()
                     (eql 0 (page:page-js
                             "return L('(if (lisp-graphics/client/input:may-lock-p) 1 0)')")))))

(check "a click does not take the pointer lock"
       (progn (press "orbit")
              (sleep 0.5)
              (eql 1 (page:page-js
                      "return document.pointerLockElement === null ? 1 : 0"))))

(check "the press reached this image and found the button under it"
       (waited-for (lambda () (equal '("menu" "orbit" "orbit") stage:*last-press*))))

(check "the button did what it said and the menu says so now"
       (and (zerop stage::*orbit*)
            (let ((seen '()))
              (place:walk (ui:placed-of (ui:named "menu"))
                          (lambda (p)
                            (setf seen (append seen (place:placed-lines p)))))
              (and (member "ORBIT OFF" seen :test #'string=)
                   (not (member "ORBIT ON" seen :test #'string=))))))

(check "the second button is found too, and it is not the first one"
       (progn (setf stage:*last-press* '())
              (press "swing")
              (and (waited-for (lambda ()
                                 (equal '("menu" "swing" "swing")
                                        stage:*last-press*)))
                   (zerop stage::*swing*))))

(check "a press in the picture but not on a widget finds nothing"
       (progn (setf stage:*last-press* '())
              (destructuring-bind (vx vy) (viewport-of 1200 300)
                (page:click vx vy))
              (and (waited-for (lambda () (equal '(nil nil nil)
                                                 stage:*last-press*)))
                   t)))

(check "a canvas given a CSS size still hit-tests where it looks"
       (progn
         (page:page-js "var c=document.getElementById('view');
                        c.style.width='640px';c.style.height='360px';return 1")
         (sleep 0.4)
         (setf stage:*last-press* '())
         (let ((box (box-of-canvas)))
           (and (= 640 (aref box 2))
                (= 1280 (aref box 4))
                (progn (press "orbit")
                       (waited-for (lambda ()
                                     (equal '("menu" "orbit" "orbit")
                                            stage:*last-press*))))))))

(check "and the screenshot is a drawn frame"
       (progn (page:page-js "var c=document.getElementById('view');
                             c.style.width='';c.style.height='';return 1")
              (sleep 0.6)
              (> (length (page:shoot +shot-after+)) 9000)))

       nil)
  (progn (page:close-page)
         (serve:stop)))

(report-and-exit)
