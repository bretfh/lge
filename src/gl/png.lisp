(defpackage #:lisp-graphics/gl/png
  (:use #:cl)
  (:documentation "A picture on disk as the octets a texture is made of.

READING A FILE IS NOT DECLARING A TEXTURE, which is why this is not in
gl/texture.lisp any more. Nothing else in that file touches the disk, nothing
else in it names opticl, and a game that builds its levels in the image never
reaches this at all. It is still reached as LISP-GRAPHICS/GL/TEXTURE:PNG-OCTETS, because
that is where every caller in this tree already looks and moving a file should
not move a name.")
  (:export #:png-octets #:png-octets-of #:jpeg-octets))
(in-package #:lisp-graphics/gl/png)

(defun png-octets (path)
  "The PNG at PATH as RGBA8 octets, and its width and height.

Octets and not an image: what a texture holds is bytes. Grey and RGB widen to
RGBA with an opaque alpha, since a source with no alpha channel is an opaque
source and not an error. Sixteen bits a channel is refused, never narrowed."
  (%rgba (opticl:read-png-file path) path))

(defun jpeg-octets (path)
  "Return the JPEG at PATH as RGBA8 octets, its width and its height."
  (%rgba (opticl:read-jpeg-file path) path))

(defun png-octets-of (octets)
  (%rgba (flexi-streams:with-input-from-sequence (in octets) (opticl:read-png-stream in))
         "an embedded picture"))

(defun %rgba (image path)
  (let* ((dims (array-dimensions image))
         (height (first dims))
         (width (second dims))
         (channels (if (cddr dims) (third dims) 1))
         (out (make-array (* width height 4)
                          :element-type '(unsigned-byte 8))))
    (unless (subtypep (array-element-type image) '(unsigned-byte 8))
      (error "~a is ~s a channel; a texture is eight bit octets"
             path (array-element-type image)))
    (dotimes (y height (values out width height))
      (dotimes (x width)
        (let ((at (* 4 (+ (* y width) x))))
          (flet ((channel (c) (if (cddr dims) (aref image y x c) (aref image y x))))
            (setf (aref out at) (channel 0)
                  (aref out (+ at 1)) (if (< channels 3) (channel 0) (channel 1))
                  (aref out (+ at 2)) (if (< channels 3) (channel 0) (channel 2))
                  (aref out (+ at 3)) (cond ((= channels 2) (channel 1))
                                            ((= channels 4) (channel 3))
                                            (t 255)))))))))
