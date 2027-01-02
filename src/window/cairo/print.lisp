(in-package #:lisp-graphics/window/cairo)

(bindings
 (new-pdf "cairo_pdf_surface_create" :pointer :string :double :double)
 (finish-pdf "cairo_surface_finish" :void :pointer)
 (pdf-page "cairo_show_page" :void :pointer)
 (draw-status "cairo_status" :int :pointer)
 (status-message "cairo_status_to_string" :string :int))

(defun checked-pdf (status)
  (unless (zerop status) (error "Cannot write PDF. ~A" (status-message status))))

(defun pdf-surface (path width height)
  (unless (foreign-library-loaded-p 'cairo) (use-foreign-library cairo))
  (unless (foreign-library-loaded-p 'pango) (use-foreign-library pango))
  (let ((image (new-pdf (uiop:native-namestring path) (d width) (d height))) (cr nil))
    (handler-case
        (progn
          (checked-pdf (surface-status image))
          (setf cr (context image))
          (checked-pdf (draw-status cr))
          (make-instance 'cairo-surface :native image :ctx cr :layout (make-layout cr) :scale 1))
      (error (e) (when cr (free-context cr)) (free-image image) (error e)))))

(defun print-tree (surface tree width height margin)
  (let* ((inner-width (- width (* 2 margin))) (inner-height (- height (* 2 margin)))
         (host (lisp-graphics/ui:open-view (make-instance 'lisp-graphics/ui:component)
                                          :width inner-width :height inner-height))
         (lisp-graphics/ui::*decorating* host) (*surface* surface))
    (unwind-protect
         (progn
           (setf (lisp-graphics/ui/runtime:app-backend host) host
                 (lisp-graphics/ui/runtime:app-surface host) surface
                 (lisp-graphics/ui/runtime:app-theme host) (lisp-graphics/ui/runtime:theme :light :base #xffffff))
           (rect surface 0 0 width height #xffffff)
           (with-clip (surface margin margin inner-width inner-height)
             (lisp-graphics/ui/runtime:compose-tree host tree margin margin inner-width inner-height)))
      (lisp-graphics/ui:close-view host))))

(defmethod lisp-graphics/ui::write-pdf ((backend (eql :cairo)) path pages width height margin)
  (let ((target (merge-pathnames path)))
    (uiop:with-temporary-file (:pathname file :directory (uiop:pathname-directory-pathname target)
                               :type "pdf" :stream stream)
      (close stream)
      (let ((surface (pdf-surface file width height)))
        (unwind-protect
             (progn
               (dolist (tree pages)
                 (print-tree surface tree width height margin)
                 (pdf-page (surface-ctx surface))
                 (checked-pdf (draw-status (surface-ctx surface))))
               (finish-pdf (surface-native surface))
               (checked-pdf (surface-status (surface-native surface))))
          (dispose surface)))
      (uiop:rename-file-overwriting-target file target))))
