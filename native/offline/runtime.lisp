(defpackage #:lisp-graphics/offline
  (:use #:cl)
  (:export #:asset #:assets #:install #:dispatch #:start #:step-game))
(in-package #:lisp-graphics/offline)

;; Capture these vectors once, while building the world. No filesystem lookup
;; survives in the game. Names sharing identical content share one vector.
(defvar *assets* nil)
(defvar *bodies* nil)
(defvar *output* nil)
(defvar *shape* nil)
(defvar *width* nil)
(defvar *height* nil)
(defvar *rate* nil)
(defvar *initial* nil)

(defun configure (output width height rate initial shape entries sizes)
  (setf *output* output *width* width *height* height *rate* rate
        *initial* initial *shape* shape)
  (with-open-file (in (concatenate 'string output ".assets")
                      :element-type '(unsigned-byte 8))
    (setf *bodies*
          (map 'vector
               (lambda (n)
                 (let ((v (make-array n :element-type '(unsigned-byte 8))))
                   (unless (= n (read-sequence v in)) (error "Truncated assets"))
                   v))
               sizes))
    (when (read-byte in nil nil) (error "Trailing asset data")))
  (setf *assets* entries))

(defun assets ()
  "Return (name MIME-type digest body-index) for each embedded resource."
  (copy-tree *assets*))

(defun asset (name)
  "Find a resource by logical name. Treat its shared octets as read-only."
  (let ((entry (assoc name *assets* :test #'string=)))
    (unless entry (error "Missing embedded asset ~S" name))
    (aref *bodies* (fourth entry))))

(defvar *graph* nil)
(defvar *reset* nil)
(defvar *advance* nil)
(defvar *input* nil)
(defvar *packed* nil)
(defvar *tints* nil)
(defvar *count* nil)
(defvar *probe* nil)
(defvar *check* nil)
(defvar *label* nil)
(defvar *time* 0.0)
(defvar *state* (make-array 4 :element-type 'single-float :initial-element 0.0))

(defun install (&key reset advance input count packed tints probe check label graph)
  (unless (every #'functionp (list reset advance input count (or graph packed) (or graph tints)))
    (error "Missing offline game callback"))
  (setf *graph* graph *reset* reset *advance* advance *input* input *count* count
        *packed* packed *tints* tints *probe* probe *check* check *label* label))

(defun start (&optional (seed 1))
  (setf *time* 0.0)
  (funcall *reset* *initial* seed))

(defun step-game (ticks)
  (check-type ticks (integer 0 *))
  (let ((seconds (/ 1.0 *rate*)))
    (dotimes (i ticks *time*)
      (funcall *advance* seconds)
      (incf *time* seconds))))

(defun dispatch (op n x y)
  (case op
    (0 (setf *time* 0.0) (funcall *reset* n x))
    (1 (step-game n))
    (2 (funcall *input* "Space" 0 0))
    (3 (funcall *input* "KeyR" 0 0))
    (4 (funcall *input* "pointer" x y))
    #-lge-offline-graph
    (5 (let* ((count (funcall *count*)) (rows (funcall *packed*)) (rgb (funcall *tints*)))
         (unless (and (= (* 4 count) (length rows)) (= count (length rgb)))
           (error "Inconsistent sprite buffers"))
         (return-from dispatch
           (lisp-graphics/client/sprite:expand rows rgb count *width* *height* *shape*))))
    (6 (return-from dispatch (funcall *probe*)))
    (7 (return-from dispatch (aref *bodies* n)))
    (8 (when *check* (funcall *check* n)))
    (9 (funcall *input* (if (zerop x) "keyup" "keydown") n 0))
    (12 (funcall *input* "look" n x))
    (13 (funcall *input* "action" n 0))
    (otherwise (return-from dispatch (funcall *graph* op n x y))))
  (setf (aref *state* 0) (float (funcall *count*) 1.0)
        (aref *state* 1) *time*
        (aref *state* 2) (if *label* (float (funcall *label*) 1.0) 0.0))
  *state*)
