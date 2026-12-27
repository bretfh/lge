(asdf:load-system :lisp-graphics/project)
(defpackage #:code-test
  (:use #:cl)
  (:local-nicknames (#:studio #:lisp-graphics/studio) (#:ed #:lisp-graphics/editor) (#:source #:lisp-graphics/source)))
(in-package #:code-test)

(defvar *dir* (uiop:ensure-directory-pathname (uiop:getenv "LGE_TEST_DIR")))
(defun put (name text)
  (with-open-file (out (ensure-directories-exist (merge-pathnames name *dir*)) :direction :output :if-exists :supersede)
    (write-string text out)))
(defun rejects (text thunk)
  (let ((said (handler-case (progn (funcall thunk) nil) (error (e) (princ-to-string e)))))
    (assert (and said (search text said)) () "Expected ~S, got ~S" text said)))
(defun lines (&rest lines) (format nil "~{~A~%~}" lines))

(let ((text (lines "(in-package :cl-user)"
                   "(defun f (a b)"
                   "  \"Doc"
                   "keep\""
                   "  (let ((x 1)"
                   "        (y (list a"
                   "                 b)))"
                   "    (when (and x"
                   "               y)"
                   "      (format t \"~A (\""
                   "              x))"
                   "    (labels ((go-on (n)"
                   "               (list n)))"
                   "      (go-on 2))"
                   "    (handler-case (f 1 2)"
                   "      (error (e)"
                   "        (list e)))"
                   "    (if x"
                   "        y"
                   "        '(1"
                   "          #\\("
                   "          2))"
                   "    (multiple-value-bind (p q)"
                   "        (floor 3 2)"
                   "      (list p q))))")))
  (let ((flat (ed:make-buffer (format nil "~{~A~^~%~}" (loop for line in (uiop:split-string text :separator '(#\Newline)) for i from 0
                                                              collect (if (= i 3) line (string-left-trim " " line)))))))
    (studio:indent-lines flat 0 (1- (ed:line-count flat)))
    (unless (equal text (ed:text flat)) (error "Indented as~%~A" (ed:text flat)))))
(format t "~&PASS indentation~%")

(put "boat/boat.asd" "(asdf:defsystem \"boat\" :serial t :components ((:file \"package\") (:file \"hull\") (:file \"sail\")))")
(put "boat/package.lisp" "(defpackage #:boat (:use #:cl) (:export #:launch))
")
(put "boat/hull.lisp" "(in-package #:boat)
;; launch is said here
(defvar *launched* nil)
(defun launch (name &key (speed 3)) \"Put NAME in the water.\" (push (list name speed \"launch\") *launched*))
")
(put "boat/sail.lisp" "(in-package #:boat)
(defun race () (launch \"Ada\" :speed 9) (mapcar #'launch '(\"Lin\")) :launch)
")
(let* ((project (studio:open-project (merge-pathnames "boat/" *dir*)))
       (hull (studio:buffer project "hull.lisp")) (sail (studio:buffer project "sail.lisp")))
  (assert (eq sail (studio:buffer project (merge-pathnames "boat/sail.lisp" *dir*))))
  (studio:load-project project)
  (flet ((at (buffer text) (+ (search text (ed:text buffer)) (length text))) (names (matches) (mapcar #'studio:match-line matches)))
    (assert (equal '(1 4 2 2) (names (studio:uses project "launch"))))
    (assert (equal '(4) (names (studio:find-definitions project "boat:launch"))))
    (assert (studio:find-definitions project "lisp-graphics/ui:button"))
    (assert (= 9 (length (studio:search-project project "launch"))))
    (assert (eq (uiop:find-symbol* :launch :boat) (studio:operator-at (ed:text sail) (at sail "Ada"))))
    (assert (equal "(launch name &key (speed 3))" (studio:call-text (uiop:find-symbol* :launch :boat))))
    (assert (equal '("launch") (studio:completions project "(in-package :boat) (lau" 23)))
    (assert (equal '(":speed") (studio:completions project "(in-package :boat) (launch 1 :sp" 32)))
    (assert (member "boat:launch" (studio:completions project "(boat:l" 7) :test #'equal)))
  (ed:replace-range hull 0 0 ";; mine
")
  (rejects "Save hull.lisp first" (lambda () (studio:apply-change project (make-instance 'studio:rename-definition :project project :old "launch" :new "set-off"))))
  (ed:save hull)
  (rejects "already defined" (lambda () (make-instance 'studio:rename-definition :project project :old "launch" :new "race")))
  (studio:apply-change project (make-instance 'studio:rename-definition :project project :old "launch" :new "set-off"))
  (assert (search "(defun set-off (name" (ed:text hull)))
  (assert (search "(set-off \"Ada\" :speed 9) (mapcar #'set-off '(\"Lin\")) :launch)" (ed:text sail)))
  (assert (search "#:set-off" (uiop:read-file-string (merge-pathnames "boat/package.lisp" *dir*))))
  (assert (search ";; launch is said here" (ed:text hull)))
  (studio:undo project)
  (assert (search "(defun launch (name" (ed:text hull)))
  (let ((text (ed:text sail)))
    (put "boat/sail.lisp" (concatenate 'string text "; theirs
"))
    (assert (null (studio:reload-files project)))
    (assert (search "; theirs" (ed:text sail)))
    (ed:replace-range sail 0 0 "; mine
")
    (put "boat/sail.lisp" (concatenate 'string text "; again
"))
    (assert (= 1 (length (studio:reload-files project))))
    (rejects "changed on disk" (lambda () (ed:save sail)))
    (let ((merged (studio:merge-text (ed::original sail) (ed:text sail) (uiop:read-file-string (merge-pathnames "boat/sail.lisp" *dir*)))))
      (assert (and (search "; mine" merged) (search "; again" merged) (not (search "; theirs" merged)))))
    (assert (null (studio:merge-text "abc" "axc" "ayc"))))
  (let ((run (studio:start-program (make-instance 'studio:evaluation :project project :system "boat" :package "BOAT"
                                                                     :text "(print :hello) (race) (values *launched* 2)"))))
    (assert (eq :finished (studio:wait run)))
    (assert (equal 2 (second (studio:evaluation-values run))))
    (assert (search ":HELLO" (studio:program-output run)))))
(let ((old (lines "(defclass deck () ((a) (b :initform 1)))" "(defmacro m () 1)")))
  (flet ((after (new) (mapcar #'type-of (studio:install-changes (format nil "(in-package :code-test)~%~A" old) (format nil "(in-package :code-test)~%~A" new)))))
    (assert (equal '(studio:needs-restart) (after (lines "(defclass deck () ((a)))" "(defmacro m () 1)"))))
    (assert (equal '() (after (lines "(defclass deck () ((a) (b :initform 1) (c)))" "(defmacro m () 1)"))))
    (assert (equal '(studio:needs-recompile) (after (lines "(defclass deck () ((a) (b :initform 1)))" "(defmacro m () 2)"))))))
(format t "~&PASS one buffer per file, uses, definitions, completion, rename, reload and merge~%")

(defclass keep-deck () ((crew :initform 5)))
(defun capacity () 9)
(let ((before "(in-package :code-test) (defclass keep-deck () ((crew :initform 5))) (defun capacity () 9)")
      (deck (make-instance 'keep-deck)))
  (dolist (new '("(in-package :code-test) (defun capacity () 99) (defclass keep-deck () ())"
                 "(in-package :code-test) (defclass keep-deck () ((crew :type string)))"))
    (assert (typep (first (studio:install-changes before new)) 'studio:needs-restart))
    (assert (= 5 (slot-value deck 'crew)))
    (assert (= 9 (funcall 'capacity))))
  (assert (handler-case (progn (studio:install-changes before "(in-package :code-test) (defun capacity () 42) (defun oops () (let ((1 2)) 3))") nil)
            (error () t)))
  (assert (= 9 (funcall 'capacity)))
  (studio:install-changes before "(in-package :code-test) (defclass keep-deck () ((crew :initform 5) (extra :initform 1))) (defun capacity () 21)")
  (assert (= 21 (funcall 'capacity)))
  (assert (and (= 5 (slot-value deck 'crew)) (= 1 (slot-value deck 'extra)))))
(format t "~&PASS incompatible definitions and failed compilation leave the running code intact~%")

(let ((message (handler-case
                   (studio:install-changes "(in-package :code-test)"
                                           (lines "(in-package :code-test)" "(defun capacity () 33)"
                                                  "(defparameter *cargo* (error \"no space\"))"
                                                  "(defun unreachable () 55)"))
                 (error (e) (princ-to-string e)))))
  (assert (and (search "stopped at *cargo*" message :test #'char-equal)
               (search "installed: capacity" message :test #'char-equal)
               (search "no space" message) (= 33 (capacity)) (not (fboundp 'unreachable)))))

(let ((before (lines "(in-package :code-test)" "(defmacro sail-speed () 5)"))
      (after (lines "(in-package :code-test)" "(defmacro sail-speed () 11)")))
  (put "wind/wind.asd" "(asdf:defsystem \"wind\" :serial t :components ((:file \"wind\") (:file \"course\")))")
  (put "wind/wind.lisp" before)
  (put "wind/course.lisp" (lines "(in-package :code-test)"
                                  "(defun north () (sail-speed)) (defun south () (- (sail-speed)))"
                                  "(defparameter *remember* (sail-speed))"))
  (let ((project (studio:open-project (merge-pathnames "wind/" *dir*))))
    (studio:load-project project)
    (put "wind/wind.lisp" after)
    (let ((effect (first (studio:install-changes before after))))
      (assert (= 5 (north)))
      (studio:settle effect project)
      (assert (and (= 11 (north)) (= -11 (south)) (= 5 (symbol-value '*remember*)))))))
(format t "~&PASS initializer failure identifies installed definitions and macro users recompile from saved source~%")
