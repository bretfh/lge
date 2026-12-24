(require :asdf)
(defpackage #:lisp-graphics/test/baseline
  (:use #:cl)
  (:export #:path #:record #:measure #:digest #:rss))
(in-package #:lisp-graphics/test/baseline)

(defun path (name)
  "Resolve NAME in the fresh evidence directory shared by this run's processes."
  (merge-pathnames name (truename (uiop:ensure-directory-pathname
                                  (or (uiop:getenv "LGE_BASELINE") (error "Use make studio-baseline"))))))

(defun digest (file)
  (subseq (uiop:run-program (list "sha256sum" (namestring (truename file))) :output :string) 0 64))

(defun rss ()
  "Return the Linux process high-water resident size in KiB, when available."
  (when (probe-file "/proc/self/status")
    (with-open-file (s "/proc/self/status")
      (loop for line = (read-line s nil) while line
            when (uiop:string-prefix-p "VmHWM:" line)
              return (parse-integer line :start 6 :junk-allowed t)))))

(defun record (key &rest fields)
  "Append a measurement as one data form. Child processes run serially."
  (let ((*print-pretty* nil) (*print-length* nil) (*print-level* nil))
    (with-open-file (s (path "results.sexp") :direction :output :if-exists :append
                       :if-does-not-exist :create)
      (write-line (prin1-to-string (cons key fields)) s))
    (format t "~&A01 ~S~%" (cons key fields))
    (finish-output)))

(defun microseconds ()
  (multiple-value-bind (sec us) (sb-ext:get-time-of-day)
    (+ (* sec 1000000) us)))

(defun measure (key fn &optional (runs 1))
  "Time FN in milliseconds. Record wall time and allocation separately from peak RSS."
  (let ((samples nil) (result nil) (bytes (sb-ext:get-bytes-consed)))
    (dotimes (i runs)
      (let ((start (microseconds)))
        (setf result (funcall fn))
        (push (/ (- (microseconds) start) 1000d0) samples)))
    (setf samples (sort samples #'<))
    (flet ((percentile (q) (nth (1- (ceiling (* q runs))) samples)))
      (record :measurement :name key :samples runs :p50-ms (percentile 1/2)
              :p95-ms (percentile 95/100) :allocated-bytes (- (sb-ext:get-bytes-consed) bytes)
              :process-peak-kib (rss)))
    result))
