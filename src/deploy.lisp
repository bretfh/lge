(defpackage #:lisp-graphics/deploy
  (:use #:cl)
  (:export #:save #:own-libraries #:beside)
  (:documentation "Save the running Lisp as a program with the C libraries it opens. On macOS that is an application, elsewhere a file with lib/ beside it."))
(in-package #:lisp-graphics/deploy)

(setf deploy:*library-location* #+darwin #p"../Frameworks/" #-darwin #p"lib/")

(defparameter *opened* '(lisp-graphics/sdl::sdl3 lisp-graphics/window/cairo::cairo lisp-graphics/window/cairo::pango))
(defparameter *left* '("ld-linux" "libc" "libm" "libdl" "libpthread" "librt" "libresolv" "libgcc_s" "libstdc++")
  "Libraries every Linux has, which must be its own because its graphics driver uses them too.")

(defun native (path) (uiop:native-namestring path))
(defun run (&rest command) (uiop:run-program command :output :string :error-output :output))
(defun lines (&rest command) (mapcar (lambda (line) (string-trim '(#\Tab #\Space) line)) (uiop:run-program command :output :lines)))
(defun beside (name)
  "Where the running program keeps the folder called NAME of what it serves."
  (merge-pathnames (format nil "~A~A/" #+darwin "../Resources/" #-darwin "" name) (uiop:pathname-directory-pathname sb-ext:*runtime-pathname*)))
(defun own-libraries ()
  "The folder of libraries that came with the running program, or NIL when it was started from source."
  (when (deploy:deployed-p) (uiop:directory-exists-p (deploy:library-directory))))

(defun left-p (name)
  (some (lambda (each) (and (uiop:string-prefix-p each name) (find (char name (length each)) ".-"))) *left*))
#-darwin
(defun needed (path)
  "Every library that the one at PATH needs, as absolute paths."
  (loop for line in (lines "ldd" (native path))
        for arrow = (search "=> /" line) for end = (and arrow (position #\Space line :start (+ arrow 3)))
        for file = (and arrow (pathname (subseq line (+ arrow 3) end)))
        do (when (search "not found" line) (error "~A needs ~A" path line))
        when (and file (not (left-p (file-namestring file)))) collect file))

#+darwin
(progn
  (defun before (text mark) (subseq text 0 (search mark text)))
  (defun names-in (path)
    "The names by which the file at PATH asks for libraries that macOS does not have."
    (let ((own (rest (lines "otool" "-D" (native path)))))
      (loop for line in (rest (lines "otool" "-L" (native path))) for name = (before line " (compatibility")
            unless (or (member name own :test #'equal) (uiop:string-prefix-p "/usr/lib/" name) (uiop:string-prefix-p "/System/" name)) collect name)))
  (defun search-folders (path)
    (append (loop for (command nil value) on (lines "otool" "-l" (native path)) when (equal command "cmd LC_RPATH") collect (before (subseq value 5) " (offset"))
            '("@loader_path/" "/opt/homebrew/lib/" "/usr/local/lib/")))
  (defun found (name path)
    "The file that NAME means when the file at PATH asks for it."
    (flet ((from-here (text)
             (if (uiop:string-prefix-p "@loader_path/" text) (merge-pathnames (subseq text 13) (uiop:pathname-directory-pathname (truename path))) (pathname text))))
      (or (if (uiop:string-prefix-p "@rpath/" name)
              (loop for folder in (search-folders path)
                    for file = (uiop:file-exists-p (merge-pathnames (subseq name 7) (uiop:ensure-directory-pathname (from-here folder)))) when file return file)
              (uiop:file-exists-p (from-here name)))
          (error "~A needs ~A" path name))))
  (defun needed (path)
    "Every library that the file at PATH needs, as absolute paths."
    (let ((all nil))
      (labels ((visit (path)
                 (dolist (name (names-in path))
                   (let ((file (found name path)))
                     (unless (find (file-namestring name) all :key #'car :test #'equal)
                       (push (cons (file-namestring name) file) all)
                       (visit file))))))
        (visit path))
      (loop for (name . file) in all collect (merge-pathnames name file))))
  (defun relocate (path place)
    "Make the file at PATH find its libraries in PLACE, and sign it again."
    (let ((file (native path)) (names (names-in path)))
      (run "chmod" "u+w" file)
      (when (equal "dylib" (pathname-type path)) (run "install_name_tool" "-id" (format nil "@rpath/~A" (file-namestring path)) file))
      (dolist (name names) (run "install_name_tool" "-change" name (format nil "~A~A" place (file-namestring name)) file))
      (run "codesign" "--force" "--sign" "-" file))))

(defun source-of (name)
  (let ((file (cffi::foreign-library-pathname (cffi::get-foreign-library name))))
    (or (loop for folder in (append (uiop:ensure-list (own-libraries)) (uiop:getenv-absolute-directories "LGE_LIBRARIES")
                                    #+darwin '(#p"/opt/homebrew/lib/" #p"/usr/local/lib/") deploy:*system-source-directories*)
              for found = (first (directory (merge-pathnames (file-namestring file) folder) :resolve-symlinks nil)) when found return found)
        (error "Cannot find ~A" file))))

(deploy:define-hook (:cold-boot own-path) ()
  "The name a program is started by can be a link to it or a word found in PATH. SBCL is asked for silence when its image is a file apart."
  (setf sb-ext:*posix-argv* (cons (native sb-ext:*runtime-pathname*) (remove "--noinform" (rest sb-ext:*posix-argv*) :test #'equal))))
(deploy:define-hook (:cold-boot say-errors) ()
  "Deploy leaves without a word when a program fails to start, unless it is asked to debug."
  (setf (uiop:getenv "DEPLOY_DEBUG_BOOT") "1")
  (sb-ext:disable-debugger))
(deploy:define-hook (:deploy needed-libraries 100) (directory)
  (let ((folder (ensure-directories-exist (merge-pathnames deploy:*library-location* directory))) (own (own-libraries)))
    (dolist (file (if own (uiop:directory-files own)
                      (remove-duplicates (append #+darwin (needed sb-ext:*runtime-pathname*)
                                                 (loop for name in *opened* for path = (deploy:library-path (deploy:ensure-library name)) append (cons path (needed path))))
                                         :key #'file-namestring :test #'equal)))
      (uiop:copy-file file (merge-pathnames (file-namestring file) folder)))))
(deploy:define-hook (:deploy relative-libraries -100) (directory)
  (unless (own-libraries)
    (dolist (file (uiop:directory-files (merge-pathnames deploy:*library-location* directory)))
      #+darwin (relocate file "@loader_path/")
      #-darwin (run "patchelf" "--force-rpath" "--set-rpath" "$ORIGIN" (native file)))))

#+darwin
(defun escaped (text)
  (with-output-to-string (out) (loop for c across text do (write-string (case c (#\& "&amp;") (#\< "&lt;") (t (string c))) out))))
#+darwin
(defun make-application (path title)
  "Make the application PATH.app around the image that comes next, and return where that goes."
  (flet ((at (name) (ensure-directories-exist (merge-pathnames (format nil "~A.app/Contents/~A" (file-namestring path) name) path))))
    (let ((runtime (at (format nil "MacOS/~A" (file-namestring path)))))
      (uiop:copy-file sb-ext:*runtime-pathname* runtime)
      (run "chmod" "755" (native runtime))
      (unless (own-libraries) (relocate runtime "@loader_path/../Frameworks/"))
      (run "ln" "-s" "../Resources/sbcl.core" (native (at "MacOS/sbcl.core")))
      (with-open-file (out (at "Info.plist") :direction :output :external-format :utf-8)
        (format out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<plist version=\"1.0\"><dict>~%")
        (loop for (key value) in `(("CFBundleExecutable" ,(file-namestring path)) ("CFBundleName" ,title) ("CFBundlePackageType" "APPL") ("CFBundleVersion" "1")
                                   ("CFBundleIdentifier" ,(format nil "org.lge.~A" (substitute-if-not #\- #'alphanumericp (string-downcase title)))))
              do (format out "<key>~A</key><string>~A</string>~%" key (escaped value)))
        (format out "<key>NSHighResolutionCapable</key><true/>~%</dict></plist>~%"))
      (at "Resources/sbcl.core"))))

(defun save (path main &key (title (file-namestring path)))
  "End this Lisp and leave at PATH a program that calls MAIN, or on macOS the application PATH.app, which still has to be signed."
  #-darwin (progn title)
  (dolist (name *opened*) (unless (cffi:foreign-library-loaded-p name) (cffi:load-foreign-library name)))
  (dolist (library (deploy:list-libraries))
    (let ((mine (member (deploy:library-name library) *opened*)))
      (setf (deploy:library-dont-deploy-p library) t (deploy:library-dont-open-p library) (not mine))
      (when mine (setf (deploy:library-path library) (source-of (deploy:library-name library))))))
  (setf deploy::*compression-factor* nil)
  (pushnew :deploy-console *features*)
  (let ((path (merge-pathnames path)))
    (deploy:deploy 'deploy:deploy-op :type #+darwin :image #-darwin :console :output-file #+darwin (make-application path title) #-darwin path :entry-point main)))
