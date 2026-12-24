(defpackage #:lisp-graphics/client/readback
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:say #:complain #:element #:aget #:+null+)
  (:import-from #:lisp-graphics/client/target #:readback)
  (:documentation "What is actually on the canvas, handed to a harness that
cannot see one: the framebuffer sampled, summarised into the DOM and the title,
and the socket shut so the server hears the page is done.")
  (:export #:give-back))
(in-package #:lisp-graphics/client/readback)

(defun %sample (pixels count step)
  "How many of every STEP-th pixel of COUNT are not black, and how bright the
brightest channel among them was, as a two element list.

A grid and not every pixel. A full-screen readback is two million bytes and a
per-byte loop in cross-compiled Lisp over that is seconds; every sixteenth pixel
is a few thousand reads and answers the only question a harness has, which is
whether anything was drawn at all."
  (let ((lit 0) (seen 0) (top 0))
    (loop :for i :from 0 :below count :by step
          :do (let* ((at (* i 4))
                     (r (aget pixels at))
                     (g (aget pixels (+ at 1)))
                     (b (aget pixels (+ at 2)))
                     (high (max r (max g b))))
                (setf seen (+ seen 1))
                (when (> high 8) (setf lit (+ lit 1)))
                (when (> high top) (setf top high))))
    (list lit seen top)))

(defun %number (x)
  (clstring (#j:String x)))

(defun give-back (canvas)
  "What is actually on the canvas, read off the framebuffer, in the DOM, and the
socket shut.

readPixels and not toDataURL. A compositor screenshot of a headless browser is
unreliable and has told this project a black frame was fine more than once; the
framebuffer itself is the only thing that knows."
  (let* ((w (oget canvas "width"))
         (h (oget canvas "height"))
         (pixels (readback "screen" w h)))
    (if (eq pixels nil)
        (complain "there is no screen target to read back")
        (let* ((found (%sample pixels (* w h) 16))
               (text (concatenate 'string (%number w) "x" (%number h)
                                  " lit " (%number (first found))
                                  "/" (%number (second found))
                                  " max " (%number (third found)))))
          (say (concatenate 'string "readback " text))
          (let ((box (element "readback")))
            (unless (or (eq box nil) (eq box +null+))
              (setf (oget box "textContent") (jsstring text))))
          (setf (oget #j:document "title")
                (jsstring (concatenate 'string "READBACK-" text))))))
  (lisp-graphics/client/net:hang-up))

