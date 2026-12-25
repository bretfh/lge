(in-package #:lisp-graphics/studio/native)

(defun default-workshop (path)
  (make-pathname :name (concatenate 'string (pathname-name path) ".workshop") :type "json" :defaults path))

(defun history-file (sidecar)
  (make-pathname :name (concatenate 'string "." (pathname-name sidecar)) :type "recovery" :defaults sidecar))

(defun file-entry (path)
  ;; PROBE-FILE misses dangling symlinks. They still own the destination.
  (handler-case (sb-posix:lstat (namestring path))
    (sb-posix:syscall-error (e)
      (unless (= sb-posix:enoent (sb-posix:syscall-errno e)) (error e)))))

(defun design-directory (path)
  (merge-pathnames (make-pathname :directory (list :relative (format nil "~A.ui" (pathname-name path))))
                   (uiop:pathname-directory-pathname path)))

(defun design-system (dir)
  "A copied design retains the original Lisp package and ASDF system name."
  (let ((systems (directory (merge-pathnames "*.asd" dir) :resolve-symlinks nil)))
    (when (cdr systems) (error "Multiple application systems in ~A" dir))
    (car systems)))

(defun publish-new (path text)
  ;; Hard-link the flushed sibling into an unclaimed name. A racing writer
  ;; wins or loses atomically, never overwrites an existing file.
  (uiop:with-temporary-file (:stream out :pathname tmp :external-format :utf-8
                              :directory (uiop:pathname-directory-pathname path))
    (write-string text out)
    (finish-output out)
    (sb-posix:fsync (sb-sys:fd-stream-fd out))
    (let ((identity (sb-posix:fstat (sb-sys:fd-stream-fd out))))
      (sb-posix:link (namestring tmp) (namestring path))
      identity)))

(defun copy-design (from to workshop)
  "Copy Studio-owned files without reading them as Lisp. Return the Workshop
text with relative links to exported art adjusted for the new folder name."
  (let ((src (design-directory from)) (dest (design-directory to)))
    (unless (probe-file (merge-pathnames "view.lisp" src)) (return-from copy-design workshop))
    (unless (uiop:subpathp (truename src) (truename (uiop:pathname-directory-pathname from)))
      (error "Design folder outside the project"))
    (when (uiop:subpathp (truename (uiop:pathname-directory-pathname to)) (truename src))
      (error "Choose a destination outside the source design folder"))
    (lisp-graphics/studio/objects:locked
     src
     (lambda ()
       (let* ((files (append (loop for name in '("design.sexp" "view.lisp" "actions.lisp" ".layout" ".view-revision")
                                   for file = (merge-pathnames name src) when (file-entry file) collect file)
                             (list (or (design-system src) (error "Missing design system")))
                             (directory (merge-pathnames "art-*.png" src) :resolve-symlinks nil)))
              (board (when workshop (json:parse workshop)))
              (changed nil))
         (dolist (file files)
           (unless (sb-posix:s-isreg (sb-posix:stat-mode (file-entry file)))
             (error "Expected a regular file in the design folder: ~A" file)))
         (sb-posix:mkdir (namestring dest) #o700)
         (dolist (file files)
           (let ((target (merge-pathnames (file-namestring file) dest)))
             (with-open-file (in file :element-type '(unsigned-byte 8))
               (with-open-file (out target :direction :output :if-exists :error :element-type '(unsigned-byte 8))
                 (uiop:copy-stream-to-stream in out :element-type '(unsigned-byte 8))))
             (when (and board (equal "png" (pathname-type file)))
               (loop for item across (field board "art")
                     when (equal (field item "path") (enough-namestring file (uiop:pathname-directory-pathname from)))
                       do (setf (gethash "path" item) (enough-namestring target (uiop:pathname-directory-pathname to))
                                changed t)))))
         (if changed (json:stringify board :pretty t) workshop))))))
