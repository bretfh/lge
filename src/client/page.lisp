(defpackage #:lge2/client/page
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/net #:send)
  (:import-from #:lge2/client/input #:release-held #:locked-p)
  (:import-from #:lge2/wire/scene #:act)
  (:import-from #:lge2/wire/page #:navigate-url #:navigate-how #:navigate-confirm #:+where+)
  (:export #:accept-navigate #:report-where #:watch-where #:close-sheet))
(in-package #:lge2/client/page)

(defvar *sheet* nil)

(defun report-where ()
  (send (act :name +where+ :action (clstring (oget #j:location "hash"))
             :down nil :x 0.0 :y 0.0)))

(defun watch-where ()
  ((oget #j:window "addEventListener") "hashchange"
   (lambda (event) (declare (ignore event)) (report-where))))

(defun close-sheet ()
  (when *sheet*
    ((oget *sheet* "remove"))
    (setf *sheet* nil)))

(defun %styled (tag css)
  (let ((node ((oget #j:document "createElement") (jsstring tag))))
    (setf (oget (oget node "style") "cssText") (jsstring css))
    node))

(defun %open-sheet (url)
  (close-sheet)
  (let ((shade (%styled "div" "position:fixed;inset:0;z-index:30;background:#000c;display:flex;align-items:center;justify-content:center;padding:12px"))
        (frame (%styled "iframe" "width:min(640px,100%);height:min(760px,calc(100dvh - 88px));border:1px solid #8c927e;border-radius:8px;background:#101812"))
        (shut (%styled "button" "position:absolute;top:max(12px,env(safe-area-inset-top));right:max(12px,env(safe-area-inset-right));min-height:44px;padding:8px 16px;border:1px solid #8c927e;border-radius:6px;background:#111812;color:#f4f1e7;font:16px system-ui,sans-serif;cursor:pointer")))
    (setf (oget shade "id") (jsstring "lge2-sheet")
          (oget frame "src") (jsstring url)
          (oget frame "title") (jsstring "Page")
          (oget shut "type") (jsstring "button")
          (oget shut "textContent") (jsstring "Close"))
    ((oget shut "addEventListener") "click"
     (lambda (event) (declare (ignore event)) (close-sheet)))
    ((oget shade "addEventListener") "click"
     (lambda (event) (when (eq (oget event "target") shade) (close-sheet))))
    ((oget shade "appendChild") frame)
    ((oget shade "appendChild") shut)
    ((oget (oget #j:document "body") "appendChild") shade)
    (setf *sheet* shade)
    ((oget shut "focus"))))

(defun accept-navigate (parsed)
  (let ((url (navigate-url parsed))
        (how (navigate-how parsed))
        (confirm (navigate-confirm parsed)))
    (when (or (zerop (length confirm))
              (clbool ((oget #j:window "confirm") (jsstring confirm))))
      (release-held)
      (when (locked-p) ((oget #j:document "exitPointerLock")))
      (if (string= how "over")
          (%open-sheet url)
          ((oget #j:location "assign") (jsstring url))))))
