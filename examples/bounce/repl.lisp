(in-package :bounce)
(export '(replay ticks snapshot))

(defun ticks (n)
  "Advance N fixed time steps and return the current simulation clock."
  (check-type n (integer 0 *))
  (lisp-graphics/offline:dispatch 1 n 0 0)
  *clock*)

(defun snapshot ()
  "Return the current clock, gravity, positions and colours as fresh data."
  (list *clock* *gravity* (packed) (tints)))

(defun read-command (line)
  ;; Recordings contain only four decimal integers. Never evaluate Lisp text.
  (let ((at 0) (fields nil))
    (unless (<= 7 (length line) 48) (error "Bad command length"))
    (dotimes (i 4)
      (let ((end (position #\Space line :start at)))
        (unless (if (= i 3) (null end) end) (error "Bad replay field count"))
        (push (parse-integer line :start at :end end) fields)
        (when end (setf at (1+ end)))))
    (nreverse fields)))

(defun replay (path &optional limit)
  "Restore an offline recording through LIMIT physics ticks, or to its end.
Inputs recorded after the requested tick are left unapplied. Return the
number of ticks played. Call SNAPSHOT or BODIES to inspect the state."
  (when limit (check-type limit (integer 0 *)))
  (with-open-file (in path)
    (unless (equal "LGE-BOUNCE-1" (read-line in nil nil))
      (error "Unsupported recording"))
    (destructuring-bind (op count seed y) (read-command (read-line in))
      (unless (and (zerop op) (<= 1 count 16384) (<= 0 seed #x3fffffff) (zerop y))
        (error "Invalid initial state"))
      (lisp-graphics/offline:dispatch op count seed y))
    (let ((played 0))
      (loop until (and limit (= played limit))
            for line = (read-line in nil nil) while line
            do (destructuring-bind (op n x y) (read-command line)
                 (case op
                   (1 (unless (<= 1 n 6) (error "Invalid advance"))
                      (let ((steps (if limit (min n (- limit played)) n)))
                        (ticks steps)
                        (incf played steps)))
                   ((2 3 4) (unless (and (zerop n) (<= 0 x *width*) (<= 0 y *height*))
                              (error "Invalid input"))
                            (lisp-graphics/offline:dispatch op n x y))
                   (otherwise (error "Unknown input code ~D" op)))))
      played)))
