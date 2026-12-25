(defpackage #:lisp-graphics/data
            (:use #:cl)
            (:shadow #:map #:keys)
            (:export #:map #:no-map #:mapp
                     #:at #:with #:without #:size #:emptyp #:keys #:vals #:pairs #:do-map
                     #:box #:held #:swap! #:cas #:put!
                     #:table #:all #:keep! #:drop! #:claim #:clear!))
(in-package #:lisp-graphics/data)

(defvar +no-map+ (fset:empty-map))

(defun no-map () +no-map+)

(defun map (&rest pairs)
  (loop :with out := +no-map+
        :for (key value) :on pairs :by #'cddr
        :do (setf out (fset:with out key value))
        :finally (return out)))

(defun mapp (x) (fset:map? x))

(defgeneric at (collection key &optional default)
            (:method ((c fset:map) key &optional default)
                     (multiple-value-bind (value foundp) (fset:lookup c key)
                                          (if foundp value default)))
            (:method ((c null) key &optional default)
                     (declare (ignore key))
                     default)
            (:method ((c hash-table) key &optional default)
                     (gethash key c default))
            (:method ((c cons) key &optional default)
                     (if (integerp key) (or (nth key c) default) (getf c key default))))

(defun with (m key value) (fset:with m key value))

(defun without (m key) (fset:less m key))

(defun size (m) (fset:size m))

(defun emptyp (m) (zerop (size m)))

(defun keys (m) (fset:convert 'list (fset:domain m)))

(defun vals (m) (mapcar (lambda (k) (at m k)) (keys m)))

(defun pairs (m) (mapcar (lambda (k) (cons k (at m k))) (keys m)))

(defmacro do-map ((key value m &optional result) &body body)
  `(progn (fset:do-map (,key ,value ,m) ,@body) ,result))

(defun box (&optional value)
  "A place one value stands in, that any thread may replace without a lock."
  (list value))

(defun held (box) (car box))

(defun cas (box old new)
  (eq old (lisp-graphics/implementation:compare-and-swap (car box) old new)))

(defun swap! (box function &rest arguments)
  "Replace what BOX holds with FUNCTION of it, and answer that. FUNCTION runs
again if another thread got there first, so it must be pure, and it must not
answer :END, which is how the swap is told to give up."
  (loop for old = (held box)
        for new = (apply function old arguments)
        when (or (eq new :end) (cas box old new)) return new))

(defun put! (box value)
  (swap! box (lambda (had) (declare (ignore had)) value))
  value)

(defun table ()
  "A name-to-thing table nothing has to lock to touch: a map in a box.

A hash table is for an identity map keyed by objects, or for scratch one call
owns. Anything two threads read is a table."
  (box +no-map+))

(defun all (table) (held table))

(defun keep! (table key value)
  (swap! table (lambda (m) (fset:with m key value)))
  value)

(defun drop! (table key)
  (swap! table (lambda (m) (fset:less m key)))
  nil)

(defun claim (table key value)
  "Put VALUE at KEY unless something is there already, and answer whatever is
there afterwards, so the loser of a race gets the winner's object."
  (fset:lookup (swap! table (lambda (m)
                              (if (fset:lookup m key) m (fset:with m key value))))
               key))

(defun clear! (table) (put! table +no-map+))
