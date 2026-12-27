(defpackage #:lisp-graphics/game
  (:use #:cl)
  (:documentation "Subclass GAME. Specialize SETUP to initialize resources,
TICK to update the simulation in seconds, and TEARDOWN to release them.
Methods can be redefined between frames. Browser serving is optional.")
  (:import-from #:lisp-graphics/game/protocol
                #:game #:setup #:tick #:teardown #:act #:greet #:declared)
  (:local-nicknames (#:json #:com.inuoe.jzon))
  (:export #:save-game #:load-game #:game #:setup #:tick #:teardown #:act #:greet #:declared))

(in-package #:lisp-graphics/game)

(defun load-game (path game version &key upgrade validate)
  "Return a fresh JSON state for GAME. UPGRADE takes the state, saved version and requested version. Loading never writes the file."
  (check-type version (integer 1 *))
  (check-type game string)
  (let* ((doc (json:parse (uiop:read-file-string path :external-format :utf-8))) (saved (gethash "version" doc)))
    (unless (and (equal game (gethash "game" doc)) (typep saved '(integer 1 *)) (nth-value 1 (gethash "state" doc)))
      (error "This is not a save for ~A." game))
    (let* ((data (gethash "state" doc))
           (state (cond ((= saved version) data)
                        ((and (< saved version) upgrade) (funcall upgrade data saved version))
                        (t (error "Save version ~D does not match version ~D." saved version)))))
      (when (and validate (not (funcall validate state))) (error "Invalid saved state for ~A." game))
      (values state saved))))

(defun save-game (path game version state &key validate)
  "Write a versioned JSON save for GAME. Validate the stored representation before replacing a matching file. Save upgrades to a new path."
  (check-type version (integer 1 *))
  (check-type game string)
  (let ((doc (make-hash-table :test #'equal)) (file (uiop:ensure-absolute-pathname path)))
    (setf (gethash "game" doc) game (gethash "version" doc) version (gethash "state" doc) state)
    (ensure-directories-exist file)
    (uiop:with-temporary-file (:pathname temp :stream out :directory (uiop:pathname-directory-pathname file) :external-format :utf-8)
      (write-line (json:stringify doc) out)
      (finish-output out)
      (load-game temp game version :validate validate)
      (when (probe-file file) (load-game file game version))
      (uiop:rename-file-overwriting-target temp file))
    file))
