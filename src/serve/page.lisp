(defpackage #:lge2/serve/page
  (:use #:cl)
  (:local-nicknames (#:build #:lge2/build/client)
                    (#:digest #:lge2/serve/digest))
  (:documentation "The shell the browser loads, and nothing else. It carries a
canvas, a place to say what went wrong, and two script tags. Everything about
how the page looks that a game could want to change arrives as a frame, so
there is nothing here to configure.")
  (:export #:render #:asset-url #:static-path #:bundle #:*title* #:*canvas*))
(in-package #:lge2/serve/page)

(defvar *title* "lge2")
(defvar *canvas* "view")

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
   '(html :height "100%")
   '(body :background "#000" :overflow hidden :height "100%"
     :display flex :align-items center :justify-content center
     :user-select none :-webkit-touch-callout none)
   '(canvas :display block :-webkit-user-drag none :touch-action none)
   '("#readback" :display none)
   '("#fault" :position fixed :left 0 :right 0 :top 0
     :font "13px/1.5 monospace" :color "#ffb4a2" :background "#2a0f0f"
     :padding "10px 14px" :white-space pre-wrap :display none :z-index 10)))

(defun render ()
  (spinneret:with-html-string
    (:doctype)
    (:html :lang "en"
           (:head (:meta :charset "UTF-8")
                  (:title *title*)
                  (:style (styles)))
           (:body
            (:div :id "fault")
            (:pre :id "readback")
            (:canvas :id *canvas* :width 960 :height 540)
            (:script :src (asset-url "/jscl.js"))
            (:script :src (asset-url "/client.js"))))))
