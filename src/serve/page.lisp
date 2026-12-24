(defpackage #:lisp-graphics/serve/page
  (:use #:cl)
  (:local-nicknames (#:build #:lisp-graphics/build/client)
                    (#:digest #:lisp-graphics/serve/digest))
  (:documentation "The shell the browser loads, and nothing else. It carries a
canvas, a place to say what went wrong, and two script tags. Everything about
how the page looks that a game could want to change arrives as a frame, so
there is nothing here to configure.")
  (:export #:render #:loader #:asset-url #:static-path #:bundle #:*title* #:*canvas*
           #:*unsupported* #:*layers*))
(in-package #:lisp-graphics/serve/page)

(defvar *title* "lisp-graphics")
(defvar *canvas* "view")
(defvar *unsupported* nil)
(defvar *layers* nil)

(defun static-path (name)
  (merge-pathnames (format nil "static/~a" name) (build:root)))

(defvar *bundles* '()
  "Name to (write-date length hash . octets) for each static file served, read
once per content and answered from memory after that.")

(defun %read-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun bundle (name)
  "The static file NAME as (hash . octets), or NIL when there is no such file.

HASHED OVER ITS BYTES AND NEVER DATED. Every file in a Guix store is stamped the
first second of 1970, so a URL that carried the write date was the same URL on
every deploy, and a browser asked whether the file had changed since 1970 was
told no by the file's own clock: it kept the last bundle and the server refused
it by schema. The hash names the content, a new bundle is a new URL, and the old
one can be held for a year without ever being wrong."
  (let ((path (static-path name)))
    (when (probe-file path)
      (let* ((date (file-write-date path))
             (length (with-open-file (in path :element-type '(unsigned-byte 8))
                       (file-length in)))
             (held (cdr (assoc name *bundles* :test #'string=))))
        (if (and held (eql (first held) date) (eql (second held) length))
            (cddr held)
            (let* ((octets (%read-octets path))
                   (entry (list* date length (digest:hash-of octets) octets)))
              (setf *bundles* (cons (cons name entry)
                                    (remove name *bundles* :key #'car
                                                           :test #'string=)))
              (cddr entry)))))))

(defun asset-url (path)
  "PATH with the hash of the file's content on the end. See BUNDLE."
  (let ((held (bundle (subseq path 1))))
    (if held
        (format nil "~a?v=~a" path (car held))
        path)))

(defun styles ()
  (lass:compile-and-write
   '(* :margin 0 :padding 0 :box-sizing border-box)
   '(html :height "100%" :width "100%")
   '(body :background "#000" :overflow hidden :height "100%" :width "100%"
     :display flex :align-items center :justify-content center
     :user-select none :-webkit-touch-callout none)
   '(canvas :display block :-webkit-user-drag none :touch-action none
     :max-width "100vw" :max-height "100dvh" :object-fit contain :min-width 0)
   '(".lisp-graphics-layer" :position relative :z-index 1)
   '("#readback" :display none)
   '("#fault" :position fixed :left 0 :right 0 :top 0
     :font "13px/1.5 monospace" :color "#ffb4a2" :background "#2a0f0f"
     :padding "10px 14px" :white-space pre-wrap :display none :z-index 10)
   '(".msg" :width "30em" :max-width "100%" :padding "2em" :text-align center
     :color "#d6d9c9"
     :font "14px/1.7 ui-monospace, Menlo, Consolas, monospace")
   '(".msg p" :margin 0)
   '(".msg a" :color "#f2cf7a")
   '("[hidden]" :display "none !important")
   '(".msg .dim" :color "#6b7366" :margin-top "0.35em")))

(defun loader ()
  "The script that decides whether this browser is given the client at all.

IN FRONT OF THE BUNDLES AND NOT INSIDE THEM. GL:INIT raises when the context
comes back null, which is a fault a visitor can only reach after paying for
three and a half megabytes of jscl and client -- and what it puts on the page
is the engine complaining about a webgl2 context. The probe here costs a
throwaway canvas, and a browser that cannot draw is told so having downloaded
the page and nothing else.

ASYNC IS FALSE ON BOTH. A script element made this way defaults to async, and
two async scripts run in whichever order they arrive; jscl defines the runtime
that client is compiled against."
  (format nil "(function(){var ok=false;~
try{ok=!!(window.WebGL2RenderingContext&&~
document.createElement(\"canvas\").getContext(\"webgl2\"));}~
catch(e){ok=false;}~
if(!ok){document.getElementById(\"nogl\").hidden=false;~
~@[try{fetch(~s,{cache:\"no-store\"}).catch(function(){});}catch(e){}~]return;}~
document.getElementById(~s).hidden=false;~
[~s,~s].forEach(function(src){var s=document.createElement(\"script\");~
s.src=src;s.async=false;document.head.appendChild(s);});}());"
          (getf *unsupported* :report) *canvas* (asset-url "/jscl.js") (asset-url "/client.js")))

(defun render ()
  (spinneret:with-html-string
    (:doctype)
    (:html :lang "en"
           (:head (:meta :charset "UTF-8")
                  (:meta :name "viewport"
                         :content "width=device-width,initial-scale=1,viewport-fit=cover")
                  (:title *title*)
                  (:style (styles))
                  (dolist (layer *layers*)
                    (:style :id (format nil "lisp-graphics-layer-~a-style" (first layer))
                            (:raw (third layer)))))
           (:body
            (:div :id "fault")
            (dolist (layer *layers*)
              (:div :id (format nil "lisp-graphics-layer-~a" (first layer)) :class "lisp-graphics-layer"
                    (:raw (second layer))))
            (:pre :id "readback")
            (:canvas :id *canvas* :width 960 :height 540 :hidden t)
            (:div :id "nogl" :class "msg" :hidden t
                  (:p "This browser does not support WebGL.")
                  (:p :class "dim"
                      "Update this browser or try another one. If it is"
                      "up to date, turn on hardware acceleration in its settings.")
                  (when (getf *unsupported* :link)
                    (:p :class "dim"
                        (:a :href (getf *unsupported* :link)
                            (getf *unsupported* :text "Tell us which browser this is.")))))
            (:noscript
             (:div :class "msg"
                   (:p "Please enable Javascript for full functionality.")))
            (:script (:raw (loader)))))))
