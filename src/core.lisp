(defpackage #:lisp-graphics/core
  (:use #:cl)
  (:documentation "Compose a scene tree. MOUNT a root, DRIVE it with events and elapsed seconds, then UNMOUNT it.")
  (:export #:node #:scene #:parent #:children #:attach #:detach #:context
           #:mount #:unmount #:enter #:leave #:invalidate #:dirty-p
           #:advance #:handle-event #:dispatch #:render #:drive #:next-wakeup
           #:wait-time #:describe-node #:inspect-tree #:headless #:*observer* #:observed))
(in-package #:lisp-graphics/core)

(defvar *observer* nil
  "A function of a node, :DRAW for a whole frame, :ADVANCE, :VIEW or :RENDER, and a thunk to call once. It measures work without changing it.")
(defmacro observed ((node stage) &body body)
  "Do BODY, the STAGE of NODE, under the observer when there is one."
  (let ((work (gensym)))
    `(flet ((,work () ,@body)) (if *observer* (funcall *observer* ,node ,stage #',work) (,work)))))

(defclass node ()
  ((parent :initform nil :reader parent)
   (children :initform nil :reader children)
   (context :initform nil :reader context)
   (dirty :initform t :accessor dirty-p))
  (:documentation "One owner and ordered children. Mutate the tree through ATTACH and DETACH."))
(defclass scene (node) ()
  (:documentation "A mountable root. A scene may itself be a child of another scene."))
(defclass headless () ()
  (:documentation "Host for driving a scene without opening a window."))

(setf (documentation 'parent 'function) "Return the node's owner, or NIL at a root."
      (documentation 'children 'function) "Children in attachment order. Use ATTACH and DETACH to modify the tree."
      (documentation 'context 'function) "Return the host while the node is mounted, otherwise NIL."
      (documentation 'dirty-p 'function) "True when this subtree needs rendering on the next DRIVE.")

(defgeneric enter (node host)
  (:documentation "Acquire resources on the owning thread before children enter.")
  (:method ((node node) host) (declare (ignore host))))
(defgeneric leave (node host)
  (:documentation "Release resources after children leave, including on failed startup.")
  (:method ((node node) host) (declare (ignore host))))
(defgeneric advance (node seconds)
  (:documentation "Advance local state. DRIVE owns traversal and passes elapsed seconds.")
  (:method ((node node) seconds) (declare (ignore seconds))))
(defgeneric render (node host)
  (:documentation "Submit local work when invalidated. Specialize on the host for backend work.")
  (:method ((node node) host) (declare (ignore host))))
(defgeneric handle-event (node event)
  (:documentation "Return true to consume an event. Unhandled input bubbles to the parent.")
  (:method ((node node) event) (declare (ignore event)) nil))
(defgeneric next-wakeup (node)
  (:documentation "Seconds until local work is due, or NIL to wait for input.")
  (:method ((node node)) nil))
(defgeneric describe-node (node)
  (:documentation "Return local inspection data as a property list. INSPECT-TREE adds children.")
  (:method ((node node)) (list :class (class-name (class-of node)))))
(defun inspect-tree (node)
  "Return a nested property list describing NODE and its descendants."
  (append (describe-node node) (list :children (mapcar #'inspect-tree (children node)))))

(defun invalidate (node)
  "Mark NODE and its ancestors dirty so the next DRIVE renders their changes."
  (loop for p = node then (parent p) while p do (setf (dirty-p p) t))
  t)

(defun unmount (node)
  "Leave children in reverse order. Release every resource even if a method fails."
  (let ((host (context node)) (failure nil))
    (when host
      (dolist (child (reverse (children node)))
        (handler-case (unmount child) (error (c) (unless failure (setf failure c)))))
      (unwind-protect (leave node host) (setf (slot-value node 'context) nil))
      (when failure (error failure)))))

(defun mount (node host)
  "Enter NODE and its descendants on HOST. Release acquired resources if startup fails."
  (when (or (null host) (context node)) (error "Invalid mount of ~S" node))
  (let ((ok nil))
    (unwind-protect
         (progn
           (setf (slot-value node 'context) host)
           (enter node host)
           (dolist (child (children node))
             (unless (context child) (mount child host)))
           (invalidate node)
           (setf ok t)
           node)
      (unless ok (unmount node)))))

(defun detach (child)
  "Unmount CHILD and remove it from its parent. Return CHILD for reuse."
  (let ((owner (parent child)))
    (when owner
      (unwind-protect (unmount child)
        (setf (slot-value owner 'children) (remove child (children owner))
              (slot-value child 'parent) nil)
        (invalidate owner))))
  child)

(defun attach (owner child)
  "Install CHILD exactly once. A failed mount leaves the original tree intact."
  (when (or (parent child) (context child)
            (loop for p = owner then (parent p) while p thereis (eq p child)))
    (error "Duplicate ownership or cycle for ~S" child))
  (setf (slot-value child 'parent) owner
        (slot-value owner 'children) (append (children owner) (list child)))
  (when (context owner)
    (let ((mounted nil))
      (unwind-protect (progn (mount child (context owner)) (setf mounted t))
        (unless mounted (detach child)))))
  (invalidate owner)
  child)

(defun dispatch (target event)
  "Bubble EVENT from TARGET to its ancestors until a handler consumes it."
  (loop for p = target then (parent p) while p thereis (handle-event p event)))

(defun wait-time (node)
  "Minimum delay in seconds for the whole subtree. Dirty work is immediate."
  (if (dirty-p node) 0
      (let ((delay (next-wakeup node)))
        (dolist (child (children node) delay)
          (let ((other (wait-time child)))
            (when other (setf delay (if delay (min delay other) other))))))))

(defun update-tree (node elapsed)
  (observed (node :advance) (advance node elapsed))
  (dolist (child (children node))
    (when (eq node (parent child)) (update-tree child elapsed))))

(defun draw-tree (node host)
  (when (dirty-p node)
    (setf (dirty-p node) nil)
    (let ((drawn nil))
      (unwind-protect
           (progn
             (dolist (child (children node))
               (when (eq node (parent child)) (draw-tree child host)))
             (observed (node :render) (render node host))
             (setf drawn t))
        (unless drawn (invalidate node))))))

(defun drive (root &key events seconds (host (context root)))
  "A single turn. Hosts supply input and elapsed time. Omit SECONDS for an input-only turn."
  (dolist (event events) (dispatch root event))
  (when seconds (update-tree root seconds))
  (when (dirty-p root) (observed (root :draw) (draw-tree root host)))
  (wait-time root))
