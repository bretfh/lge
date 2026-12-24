(require :asdf)
(load (merge-pathnames "common.lisp" *load-truename*))
(in-package #:lisp-graphics/test/baseline)

(defparameter *farreach* (truename (uiop:ensure-directory-pathname (uiop:getenv "FARREACH"))))
(defparameter *pipeline* (truename (uiop:ensure-directory-pathname (uiop:getenv "LGE_PIPELINE"))))

(defun stage (name &optional (dest name))
  (let ((file (path dest)))
    (ensure-directories-exist file)
    (assert (not (probe-file file)))
    (uiop:copy-file name file)
    (let ((hash (digest file)))
      (assert (equal hash (digest name)))
      (record :fixture :file dest :sha256 hash))))

(defun fixtures ()
  (with-open-file (s (path ".cl-source-registry.ignore") :direction :output :if-exists :error)
    (write-line "Isolated test systems" s))
  (stage "examples/courtyard/project.json" "project.json")
  (dolist (name '("jester-rig.glb" "warrior-rig.glb"))
    (stage (merge-pathnames (concatenate 'string "assets/" name) *farreach*) name))
  (dolist (name '("tools/bind.lisp" "tools/takes.lisp" "tools/court-performance.lisp"
                  "assets/jester-court.glb" "assets/jester-base.glb" "assets/jester-hair.glb"
                  "assets/source/jester/performance.sexp"))
    (stage (merge-pathnames name *farreach*) name))
  (dolist (name '("fin-provider/fin.lisp" "fin-provider/fin-provider.asd"))
    (stage (merge-pathnames (concatenate 'string "examples/" name) *pipeline*) name)))

(defun sources (root files)
  "Fingerprint local sources including uncommitted changes."
  (uiop:with-current-directory (root)
    (let ((names (uiop:run-program (append (list "find") files '("-type" "f"))
                                  :output :lines)))
      (uiop:run-program (cons "sha256sum" (sort names #'string<)) :output :string))))

(defparameter *pipeline-files*
  '("3dpipeline.asd" "src" "tools" "guix" "3dpipeline-sbcl" "channels.scm" "manifest.scm"))

(defun freeze-sources (root destination files)
  "Copy sources for a worker and verify the snapshot before loading it."
  (let ((before (sources root files)))
    (ensure-directories-exist destination)
    (uiop:with-current-directory (root)
      (uiop:run-program (append '("cp" "-R") files (list (namestring destination)))))
    (assert (equal before (sources destination files)) () "~A changed during snapshot" root)))

(defun provenance ()
  (with-output-to-string (s)
    (dolist (spec (list (list "lisp-graphics" (uiop:getcwd) "lisp-graphics.asd" "src" "test/a01"
                              "test/live-harness.lisp" "test/headless.lisp" "test/headless.sh")
                        (list "farreach" (path "") "farreach.asd" "src")
                        (list* "3dpipeline" (path "3dpipeline/") *pipeline-files*)))
      (destructuring-bind (name root &rest files) spec
        (format s "~A~%~A" name (sources root files))))))

(defun run-child (name command)
  (let ((log (path (format nil "~A.log" name))) (start (microseconds)))
    (format t "~&Running ~A~%" name)
    (finish-output)
    (let ((code (with-open-file (s log :direction :output :if-exists :error)
                  (nth-value 2 (uiop:run-program command :output s :error-output :output
                                                 :ignore-error-status t)))))
      (unless (zerop code)
        (record :failed :step name :exit code)
        (error "A01 ~A failed. See ~A" name log)))
    (dolist (line (uiop:read-file-lines log))
      (when (uiop:string-prefix-p "A01 " line) (write-line line)))
    (record :child :step name :elapsed-ms (/ (- (microseconds) start) 1000d0))))

(defun experiment ()
  (run-child "providers" '("./lisp-graphics-sbcl" "--script" "test/a01/providers.lisp"))
  (run-child "replay" (list (namestring (merge-pathnames "farreach-sbcl" *farreach*))
                            "--script" (namestring (truename "test/a01/replay.lisp"))))
  (run-child "remap" '("./lisp-graphics-sbcl" "--script" "test/a01/remap.lisp"))
  (loop for (name clip) in '(("jester-rig" "lunge") ("warrior-rig" "drive") ("reordered" "lunge"))
        do (run-child name (list "./lisp-graphics-sbcl" "--script" "test/a01/picking.lisp"
                                 (format nil "~A.glb" name) clip)))
  (let ((a (digest (path "jester-rig-parts.png"))) (b (digest (path "reordered-parts.png"))))
    (assert (equal a b))
    (record :identical-id-captures :sha256 a)))

(freeze-sources *farreach* (path "") '("farreach.asd" "src"))
(freeze-sources *pipeline* (path "3dpipeline/") *pipeline-files*)
(let ((before (provenance)))
  (with-open-file (s (path "sources.sha256") :direction :output :if-exists :error)
    (write-string before s))
  (record :environment :started (get-universal-time) :sbcl (lisp-implementation-version)
          :cpu (machine-type) :sources (digest (path "sources.sha256")))
  (fixtures)
  (measure :experiment #'experiment)
  (assert (equal before (provenance)) () "Sources changed during capture. Repeat from a fresh root.")
  (record :complete :results "results.sexp")
  (format t "~&Measurements collected. Review mismatches in ~A~%" (path "results.sexp")))
