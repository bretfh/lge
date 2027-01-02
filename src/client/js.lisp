(defpackage #:lisp-graphics/client/js
  (:use #:cl #:jscl/ffi)
  (:export #:+true+ #:+false+ #:+null+ #:element #:say #:complain
           #:number-of #:string-of #:aget #:alen))
(in-package #:lisp-graphics/client/js)

(defvar +true+ #j:true)
(defvar +false+ #j:false
  "JS false, spelled out. CL NIL through the FFI is the JSCL NIL object, which
is an object, which is TRUTHY: as uniformMatrix4fv's transpose flag it
transposes every matrix, and to bindFramebuffer it never returns to the canvas.
Nothing about that fails loudly, so nothing passes NIL to a JS boolean.")
(defvar +null+ #j:null)

(defun %window-alias (old name)
  (let ((property (new #j:Object)))
    (setf (oget property "configurable") #j:true
          (oget property "get") (lambda () (oget #j:window name))
          (oget property "set") (lambda (value) (setf (oget #j:window name) value)))
    (#j:Object:defineProperty #j:window (jsstring old) property)))

(%window-alias "lge2eye" "lgeEye")
(%window-alias "lge2stats" "lgeStats")

(defun element (id)
  (#j:document:getElementById id))

(defun say (text)
  (#j:console:log (jsstring text)))

(defun complain (text)
  "Put TEXT where a person will see it. A browser with nobody watching its
console is the normal case, and a client that threw silently looks exactly like
a renderer that drew nothing.

TEXT goes through JSSTRING. A CL string is not a JS string here, and assigning
one to textContent hands the DOM an array, which it renders comma separated:
t,h,e, ,c,l,i,e,n,t. The message arrives and is unreadable, which is worse than
it not arriving."
  (#j:console:error (jsstring text))
  (let ((box (element "fault")))
    (unless (or (eq box nil) (eq box #j:null))
      (setf (oget box "textContent") (jsstring text))
      (setf (oget (oget box "style") "display") "block"))))

(defun number-of (x)
  (#j:Number x))

(defun string-of (x)
  (#j:String x))

(defun aget (array i)
  (oget array i))

(defun alen (array)
  (oget array "length"))
