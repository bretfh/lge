(defpackage #:lge2/serve/page
  (:use #:cl)
  (:local-nicknames (#:build #:lge2/build/client))
  (:documentation "The shell the browser loads, and nothing else. It carries a
canvas, a place to say what went wrong, and two script tags. Everything about
how the page looks that a game could want to change arrives as a frame, so
there is nothing here to configure.")
  (:export #:render #:asset-url #:static-path #:*title* #:*canvas*))
(in-package #:lge2/serve/page)

(defvar *title* "lge2")
(defvar *canvas* "view")

(defun static-path (name)
  (merge-pathnames (format nil "static/~a" name) (build:root)))

(defun asset-url (path)
  "PATH with the file's write date on the end, so a rebuilt bundle can never be
served out of a browser cache that still holds the last one."
  (let ((file (static-path (subseq path 1))))
    (if (probe-file file)
        (format nil "~a?v=~d" path (file-write-date file))
        path)))

(defun styles ()
  (lass:compile-and-write
   '(* :margin 0 :padding 0 :box-sizing border-box)
   '(html :height "100%")
   '(body :background "#000" :overflow hidden :height "100%"
     :display flex :align-items center :justify-content center)
   '(canvas :display block :image-rendering pixelated)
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
