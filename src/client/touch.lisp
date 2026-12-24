(defpackage #:lisp-graphics/client/touch
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:aget #:alen)
  (:import-from #:lisp-graphics/client/net #:send)
  (:import-from #:lisp-graphics/client/input #:virtual-action #:send-key #:release-virtual
                #:nudge-look #:touch-mode-p #:set-touch-mode #:may-lock-p
                #:action-of #:*on-grab*)
  (:import-from #:lisp-graphics/wire/scene #:act)
  (:import-from #:lisp-graphics/wire/frame #:absent-p)
  (:import-from #:lisp-graphics/wire/touch #:controls-items #:notice-text #:notice-seconds
                #:+touch+ #:+hidden+)
  (:export #:watch-touch #:accept-controls #:accept-notice #:report-touch))
(in-package #:lisp-graphics/client/touch)

(defparameter +style+
  "#lisp-graphics-touch{position:fixed;inset:0;z-index:15;pointer-events:none;color:#d6d9c9;font:12px/1.3 monospace;-webkit-touch-callout:none;-webkit-user-select:none;user-select:none;-webkit-tap-highlight-color:transparent}
#lisp-graphics-touch[hidden],#lisp-graphics-touch [hidden]{display:none!important}
#lisp-graphics-touch button{font:inherit;letter-spacing:1px;min-width:48px;min-height:48px;border:1px solid #6b736680;border-radius:0;background:#080b09a8;color:inherit;padding:10px;touch-action:none;cursor:pointer;pointer-events:auto}
#lisp-graphics-touch button:focus-visible{outline:2px solid #dea84f;outline-offset:2px}
#lisp-graphics-touch button.pressed,#lisp-graphics-touch button:active,#lisp-graphics-touch [aria-pressed=true]{color:#dea84f;border-color:#dea84f;background:#161b16d9}
.lisp-graphics-look{position:absolute;inset:0 0 0 40%;touch-action:none;pointer-events:auto}
.lisp-graphics-stick{position:absolute;bottom:max(26px,env(safe-area-inset-bottom));left:max(24px,env(safe-area-inset-left));width:116px;height:116px;border:1px solid #d6d9c940;border-radius:50%;background:#080b0926;touch-action:none;pointer-events:auto}
.lisp-graphics-stick i{position:absolute;left:39px;top:39px;width:36px;height:36px;border:1px solid #d6d9c980;border-radius:50%;background:#d6d9c933;transform:translate(var(--x,0px),var(--y,0px));pointer-events:none}
.lisp-graphics-corner{position:absolute;right:max(12px,env(safe-area-inset-right));top:max(12px,env(safe-area-inset-top));display:flex;gap:6px}
.lisp-graphics-row{position:absolute;right:max(20px,env(safe-area-inset-right));bottom:max(24px,env(safe-area-inset-bottom));display:grid;grid-template-columns:repeat(2,auto);gap:6px}
#lisp-graphics-notice{position:fixed;z-index:16;left:50%;transform:translateX(-50%);bottom:12px;max-width:calc(100% - 32px);padding:8px 12px;background:#0b0e0cf2;color:#dea84f;text-align:center;font:12px/1.3 monospace}
#lisp-graphics-notice[hidden]{display:none}
.lisp-graphics-touch-mode canvas{touch-action:none;-webkit-touch-callout:none;-webkit-user-select:none;user-select:none}
@media(max-width:600px) and (orientation:portrait){
 .lisp-graphics-touch-mode canvas:not(.lisp-graphics-fill){position:absolute;top:calc(50% - 190px);width:100vw!important;height:auto!important;max-height:none;image-rendering:pixelated}
 .lisp-graphics-stick{bottom:auto;top:calc(50% + 60px);left:24px}
 .lisp-graphics-row{bottom:auto;top:calc(50% + 66px);right:24px}
 .lisp-graphics-look{left:38%}
 .lisp-graphics-corner{top:calc(50% - 248px)}}
@media(max-height:450px){.lisp-graphics-stick{bottom:12px}.lisp-graphics-row{bottom:12px;right:max(12px,env(safe-area-inset-right))}}")

(defvar *canvas* nil)
(defvar *panel* nil)
(defvar *notice* nil)
(defvar *notice-timer* nil)
(defvar *items* nil)
(defvar *stick* nil)
(defvar *stick-pointer* nil)
(defvar *stick-held* '())
(defvar *stick-actions* nil)
(defvar *look* nil)
(defvar *look-gain* 1.8)
(defvar *pressed* '())

(defun %make (tag &optional class)
  (let ((node ((oget #j:document "createElement") (jsstring tag))))
    (when class (setf (oget node "className") (jsstring class)))
    node))

(defun %field (item name)
  (let ((value (oget item name)))
    (if (absent-p value) nil value)))

(defun %text (item name)
  (let ((value (%field item name)))
    (and value (clstring value))))

(defun %hold (action down)
  (let ((held (member action *stick-held* :test #'equal)))
    (when (if down (not held) held)
      (setf *stick-held* (if down
                             (cons action *stick-held*)
                             (remove action *stick-held* :test #'equal)))
      (virtual-action action down))))

(defun %stick-at (x y)
  (when *stick*
    (let ((style (oget *stick* "style")))
      ((oget style "setProperty") "--x" (jsstring (format nil "~apx" x)))
      ((oget style "setProperty") "--y" (jsstring (format nil "~apx" y))))))

(defun %stop-stick ()
  (setf *stick-pointer* nil)
  (dolist (action (copy-list *stick-held*)) (%hold action nil))
  (%stick-at 0 0))

(defun %press (item down)
  (let ((action (%text item "action"))
        (key (%text item "key")))
    (cond (action (virtual-action action down))
          (key (send-key key down)))))

(defun release-all ()
  (%stop-stick)
  (setf *look* nil)
  (dolist (entry *pressed*)
    ((oget (oget (cdr entry) "classList") "remove") "pressed"))
  (setf *pressed* '())
  (release-virtual))

(defun %end-press (event button item)
  (let ((entry (assoc (oget event "pointerId") *pressed*)))
    (when (and entry (eq (cdr entry) button))
      (setf *pressed* (remove entry *pressed*))
      ((oget (oget button "classList") "remove") "pressed")
      (%press item nil))))

(defun %capture (node event)
  (handler-case ((oget node "setPointerCapture") (oget event "pointerId"))
    (error () nil)))

(defun %button (item)
  (let ((button (%make "button")))
    (setf (oget button "type") (jsstring "button")
          (oget button "textContent") (jsstring (or (%text item "label") "")))
    (when (%text item "name")
      ((oget button "setAttribute") "aria-label" (jsstring (%text item "name"))))
    (when (%field item "pressed")
      ((oget button "setAttribute") "aria-pressed"
       (jsstring (if (clbool (%field item "pressed")) "true" "false"))))
    ((oget button "addEventListener") "pointerdown"
     (lambda (event)
       ((oget event "preventDefault"))
       ((oget event "stopPropagation"))
       (unless (rassoc button *pressed*)
         (%capture button event)
         (push (cons (oget event "pointerId") button) *pressed*)
         ((oget (oget button "classList") "add") "pressed")
         (%press item t))))
    (dolist (type '("pointerup" "pointercancel" "lostpointercapture"))
      ((oget button "addEventListener") type
       (lambda (event) (%end-press event button item))))
    ((oget button "addEventListener") "click"
     (lambda (event)
       (when (eql (oget event "detail") 0)
         (%press item t)
         (%press item nil))))
    button))

(defun %stick-move (event)
  (when (eql (oget event "pointerId") *stick-pointer*)
    (let* ((box ((oget *stick* "getBoundingClientRect")))
           (dx (- (oget event "clientX") (oget box "x") (/ (oget box "width") 2)))
           (dy (- (oget event "clientY") (oget box "y") (/ (oget box "height") 2)))
           (scale (min 1 (/ 42 (max 1 (#j:Math:hypot dx dy)))))
           (names *stick-actions*))
      (%stick-at (* dx scale) (* dy scale))
      (when (getf names :run)
        (%hold (getf names :run) (< dy -48)))
      (let ((across (> (abs dx) (* 0.5 (abs dy))))
            (along (> (abs dy) (* 0.5 (abs dx)))))
        (%hold (getf names :left) (and across (< dx -16)))
        (%hold (getf names :right) (and across (> dx 16)))
        (%hold (getf names :up) (and along (< dy -16)))
        (%hold (getf names :down) (and along (> dy 16)))))))

(defun %stick (item)
  (let ((stick (%make "div" "lisp-graphics-stick")))
    (setf *stick* stick
          *stick-actions* (list :left (or (%text item "left") "left")
                                :right (or (%text item "right") "right")
                                :up (or (%text item "up") "forward")
                                :down (or (%text item "down") "back")
                                :run (%text item "run")))
    ((oget stick "setAttribute") "aria-label" (jsstring (or (%text item "label") "Move")))
    ((oget stick "appendChild") (%make "i"))
    ((oget stick "addEventListener") "pointerdown"
     (lambda (event)
       ((oget event "preventDefault"))
       (unless *stick-pointer*
         (setf *stick-pointer* (oget event "pointerId"))
         (%capture stick event)
         (%stick-move event))))
    ((oget stick "addEventListener") "pointermove"
     (lambda (event)
       (when (and (null *stick-pointer*) (plusp (oget event "buttons")))
         (setf *stick-pointer* (oget event "pointerId"))
         (%capture stick event))
       (%stick-move event)))
    (dolist (type '("pointerup" "pointercancel" "lostpointercapture"))
      ((oget stick "addEventListener") type
       (lambda (event)
         (when (eql (oget event "pointerId") *stick-pointer*) (%stop-stick)))))
    stick))

(defun %look (item)
  (let ((zone (%make "div" "lisp-graphics-look")))
    (setf *look-gain* (or (%field item "gain") 1.8))
    ((oget zone "setAttribute") "aria-label" (jsstring (or (%text item "label") "Drag to look")))
    ((oget zone "addEventListener") "pointerdown"
     (lambda (event)
       ((oget event "preventDefault"))
       (unless *look*
         (setf *look* (list (oget event "pointerId") (oget event "clientX") (oget event "clientY")))
         (%capture zone event))))
    ((oget zone "addEventListener") "pointermove"
     (lambda (event)
       (when (and *look* (eql (first *look*) (oget event "pointerId")))
         (nudge-look (* *look-gain* (- (oget event "clientX") (second *look*)))
                     (* *look-gain* (- (oget event "clientY") (third *look*))))
         (setf *look* (list (first *look*) (oget event "clientX") (oget event "clientY"))))))
    (dolist (type '("pointerup" "pointercancel" "lostpointercapture"))
      ((oget zone "addEventListener") type
       (lambda (event)
         (when (and *look* (eql (first *look*) (oget event "pointerId")))
           (setf *look* nil)))))
    zone))

(defun %show ()
  (when *panel*
    (setf (oget *panel* "hidden")
          (if (and (touch-mode-p) *items* (> (alen *items*) 0)) #j:false #j:true))
    (let ((classes (oget (oget #j:document "documentElement") "classList")))
      (if (touch-mode-p)
          ((oget classes "add") "lisp-graphics-touch-mode")
          ((oget classes "remove") "lisp-graphics-touch-mode")))))

(defun %build ()
  (release-all)
  (setf (oget *panel* "textContent") (jsstring "")
        *stick* nil)
  (let ((corner (%make "div" "lisp-graphics-corner"))
        (row (%make "div" "lisp-graphics-row")))
    (when *items*
      (dotimes (i (alen *items*))
        (let* ((item (aget *items* i))
               (kind (%text item "kind")))
          (cond ((equal kind "stick") ((oget *panel* "appendChild") (%stick item)))
                ((equal kind "look") ((oget *panel* "prepend") (%look item)))
                ((equal (%text item "place") "corner") ((oget corner "appendChild") (%button item)))
                (t ((oget row "appendChild") (%button item)))))))
    ((oget *panel* "appendChild") corner)
    ((oget *panel* "appendChild") row))
  (%show))

(defun accept-controls (parsed)
  (let ((items (controls-items parsed)))
    (setf *items* (if (absent-p items) nil items))
    (%build)))

(defun accept-notice (parsed)
  (let ((text (or (notice-text parsed) ""))
        (seconds (or (notice-seconds parsed) 0)))
    (when *notice-timer* (#j:clearTimeout *notice-timer*) (setf *notice-timer* nil))
    (setf (oget *notice* "textContent") (jsstring text)
          (oget *notice* "hidden") (if (zerop (length text)) #j:true #j:false))
    (when (and (plusp seconds) (plusp (length text)))
      (setf *notice-timer*
            (#j:setTimeout (lambda ()
                             (setf (oget *notice* "hidden") #j:true *notice-timer* nil))
                           (* seconds 1000))))))

(defun report-touch ()
  (send (act :name +touch+ :down (touch-mode-p) :x 0.0 :y 0.0)))

(defun %mode (on)
  (unless (eq (and on t) (and (touch-mode-p) t))
    (release-all)
    (set-touch-mode on)
    (%show)
    (report-touch)))

(defun %ours (target)
  (or (eq target *canvas*)
      (clbool ((oget *panel* "contains") target))))

(defun %switching-key-p (code)
  (or (action-of code)
      (member code '("Escape" "Enter" "Space" "ArrowUp" "ArrowDown" "ArrowLeft" "ArrowRight")
              :test #'string=)))

(defun watch-touch (canvas)
  (setf *canvas* canvas)
  (let ((style (%make "style")))
    (setf (oget style "textContent") (jsstring +style+))
    ((oget (oget #j:document "head") "appendChild") style))
  (setf *panel* (%make "section")
        *notice* (%make "p"))
  (setf (oget *panel* "id") (jsstring "lisp-graphics-touch")
        (oget *panel* "hidden") #j:true
        (oget *notice* "id") (jsstring "lisp-graphics-notice")
        (oget *notice* "hidden") #j:true)
  ((oget *panel* "setAttribute") "aria-label" "Touch controls")
  ((oget *notice* "setAttribute") "role" "status")
  ((oget *notice* "setAttribute") "aria-live" "polite")
  (let ((body (oget #j:document "body")))
    ((oget body "appendChild") *panel*)
    ((oget body "appendChild") *notice*))
  (dolist (type '("mousedown" "mouseup" "mousemove" "click" "selectstart" "dragstart"))
    ((oget *panel* "addEventListener") type
     (lambda (event) ((oget event "stopPropagation")))))
  (let ((coarse ((oget #j:window "matchMedia") "(pointer:coarse)")))
    (set-touch-mode (clbool (oget coarse "matches"))))
  (setf *on-grab* (lambda () (release-all)))
  ((oget #j:document "addEventListener") "pointerdown"
   (lambda (event)
     (when (%ours (oget event "target"))
       (let ((on (equal (clstring (oget event "pointerType")) "touch")))
         (if (may-lock-p)
             (%mode on)
             (#j:setTimeout (lambda () (%mode on)) 0)))))
   #j:true)
  ((oget #j:document "addEventListener") "keydown"
   (lambda (event)
     (when (%switching-key-p (clstring (oget event "code")))
       (%mode nil)))
   #j:true)
  ((oget #j:document "addEventListener") "contextmenu"
   (lambda (event)
     (when (and (touch-mode-p) (%ours (oget event "target")))
       ((oget event "preventDefault")))))
  (dolist (type '("blur" "pagehide"))
    ((oget #j:window "addEventListener") type
     (lambda (event) (declare (ignore event)) (release-all))))
  ((oget #j:document "addEventListener") "visibilitychange"
   (lambda (event)
     (declare (ignore event))
     (when (clbool (oget #j:document "hidden"))
       (release-all)
       (send (act :name +hidden+ :down t :x 0.0 :y 0.0)))))
  (%show))
