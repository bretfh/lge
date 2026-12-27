(in-package #:lisp-graphics/app)

(defparameter *keys*
  (let ((names (make-array 256 :initial-element nil)))
    (loop for c across "ABCDEFGHIJKLMNOPQRSTUVWXYZ" for i from 4 do
      (setf (aref names i) (format nil "Key~C" c)))
    (loop for c across "1234567890" for i from 30 for j from 89 do
      (setf (aref names i) (format nil "Digit~C" c) (aref names j) (format nil "Numpad~C" c)))
    (loop for (start . group) in
          '((40 "Enter" "Escape" "Backspace" "Tab" "Space" "Minus" "Equal" "BracketLeft"
                "BracketRight" "Backslash" nil "Semicolon" "Quote" "Backquote" "Comma"
                "Period" "Slash" "CapsLock")
            (73 "Insert" "Home" "PageUp" "Delete" "End" "PageDown" "ArrowRight" "ArrowLeft"
                "ArrowDown" "ArrowUp" "NumLock" "NumpadDivide" "NumpadMultiply" "NumpadSubtract"
                "NumpadAdd" "NumpadEnter")
            (99 "NumpadDecimal")
            (224 "ControlLeft" "ShiftLeft" "AltLeft" "MetaLeft"
                 "ControlRight" "ShiftRight" "AltRight" "MetaRight"))
          do (replace names group :start1 start))
    names))
(defun key-name (usage)
  "Return the physical name for a key event, e.g. KeyW for 26, or NIL for unmapped keys."
  (when (typep usage '(unsigned-byte 8)) (aref *keys* usage)))
(defun key-code (key)
  "Resolve a binding such as :W, KeyW or :UP to a USB keyboard usage. Unknown names return NIL."
  (if (typep key '(integer 0 511)) key
      (let ((name (string key)))
        (or (cdr (assoc name '((:right . 79) (:left . 80) (:down . 81) (:up . 82)
                               (:shift . 225) (:control . 224)) :test #'string-equal))
            (when (= 1 (length name))
              (let ((i (position (char-upcase (char name 0)) "ABCDEFGHIJKLMNOPQRSTUVWXYZ1234567890")))
                (when i (+ i 4))))
            (position name *keys* :test (lambda (a b) (and b (string-equal a b))))))))
(defun physical-button (key mouse pad touch)
  (unless (= 1 (count-if #'identity (list key mouse pad touch))) (error "Choose one physical input."))
  (cond (key (or (key-code key) (error "Unknown physical key ~S" key)))
        (mouse (check-type mouse (integer 1 255)) (list :mouse mouse))
        (pad (check-type pad (integer 0 255)) (list :pad pad))
        (touch (check-type touch (or keyword string)) (list :touch touch))))

(defun bind-action (host action &key key mouse pad touch (edge :press) (target (root host)) viewer replace)
  "Dispatch ACTION to TARGET once on :PRESS or :RELEASE. Choose a KEY, MOUSE button, PAD button or named TOUCH region.
A VIEWER binding overrides the same action and edge for that viewer. REPLACE removes prior bindings in that scope."
  (check-type edge (member :press :release))
  (when viewer (rt:require-viewer host viewer))
  (let* ((state (context-session host)) (code (physical-button key mouse pad touch)))
    (when replace
      (setf (session-bindings state)
            (remove-if (lambda (b) (and (eq target (first b)) (eq edge (third b)) (equal action (fourth b)) (eq viewer (fifth b))))
                       (session-bindings state))))
    (pushnew (list target code edge action viewer) (session-bindings state) :test #'equal))
  action)

(defun applicable-bindings (state viewer)
  (let* ((all (session-bindings state))
         (local (when viewer (remove-if-not (lambda (b) (eq viewer (fifth b))) all))))
    (loop for binding in all
          when (if (fifth binding) (eq (fifth binding) viewer)
                   (not (some (lambda (b) (and (eq (first b) (first binding)) (eq (third b) (third binding))
                                               (equal (fourth b) (fourth binding)))) local)))
            collect binding)))

(defun action-inputs (host action &key (target (root host)) (viewer (current-viewer)) (edge :press))
  "List the active input bindings of ACTION as keyword arguments for BIND-ACTION."
  (loop for (owner code trigger value) in (applicable-bindings (context-session host) viewer)
        when (and (eq target owner) (eq edge trigger) (equal value action))
          collect (if (integerp code) (list :key (or (key-name code) code)) (copy-list code))))

(defun action-held-p (host action &key (target (root host)) (viewer (or (current-viewer) (first (viewers host)))))
  "Whether VIEWER holds any button assigned to press ACTION on TARGET."
  (let* ((state (context-session host)) (held (gethash viewer (session-held state))))
    (loop for (owner code edge value) in (applicable-bindings state viewer)
          thereis (and (eq target owner) (eq edge :press) (equal action value) (member code held :test #'equal) t))))

(defun send-button (state code down)
  (let* ((keys (session-held state)) (viewer rt:*viewer*) (held (member code (gethash viewer keys) :test #'equal))
         (edge (if down :press :release)) (bound nil))
    (if down (pushnew code (gethash viewer keys) :test #'equal)
        (setf (gethash viewer keys) (remove code (gethash viewer keys) :test #'equal)))
    (dolist (binding (applicable-bindings state viewer) bound)
      (destructuring-bind (target key trigger action owner) binding
        (declare (ignore owner))
        (when (equal key code)
          (setf bound t)
          (when (and (eq edge trigger) (if down (not held) held))
            (core:dispatch target action)))))))

(defun dispatch-button (host event)
  (let* ((kind (first event)) (down (member kind '(:down :key :pad-down :touch-down)))
         (code (ecase kind
                 ((:key :key-up) (physical-button (second event) nil nil nil))
                 ((:down :up) (physical-button nil (or (fourth event) 1) nil nil))
                 ((:pad-down :pad-up) (physical-button nil nil (second event) nil))
                 ((:touch-down :touch-up) (physical-button nil nil nil (second event))))))
    (unless (send-button (context-session host) code down)
      (core:dispatch (root host) (if (integerp code) (list* kind code (or (cddr event) '(0))) event)))))

(defun action-bindings (host &optional (viewer (current-viewer)))
  "List (target physical-input edge action) for VIEWER, including inherited bindings."
  (when viewer (rt:require-viewer host viewer))
  (loop for (target code edge action) in (applicable-bindings (context-session host) viewer)
        collect (list target (if (consp code) (copy-list code) (list :key (or (key-name code) code))) edge action)))

(defun touch-region (host name left top width height)
  "Bind a named touch region to a normalized rectangle. The most recent region takes priority.
Zero width or height removes it. Contacts keep their original region until released."
  (check-type name (or string keyword))
  (dolist (n (list left top width height)) (check-type n (real 0 1)))
  (when (or (> (+ left width) 1) (> (+ top height) 1)) (error "Touch region extends beyond the viewport."))
  (let ((state (context-session host)))
    (setf (session-regions state) (remove name (session-regions state) :key #'first :test #'equal))
    (when (and (plusp width) (plusp height))
      (push (list name left top (+ left width) (+ top height)) (session-regions state))))
  name)

(defun device-event (host event)
  (let* ((state (context-session host)) (contacts (session-contacts state)) (viewer rt:*viewer*)
         (kind (first event)) (pad (member kind '(:pad-down :pad-up :pad-lost)))
         (device (if pad (list :pad (third event) (second event)) (list :touch (second event)))))
    (labels ((release (contact)
               (let ((code (cdr contact)))
                 (setf (gethash viewer contacts) (remove contact (gethash viewer contacts)))
                 (unless (rassoc code (gethash viewer contacts) :test #'equal)
                   (dispatch-button host (list (if (eq :touch (first code)) :touch-up :pad-up) (second code)))))))
      (case kind
        (:pad-lost
         (dolist (contact (gethash viewer contacts))
           (when (and (eq :pad (caar contact)) (equal (second event) (second (car contact)))) (release contact))))
        ((:finger-down :pad-down)
         (let ((code (if pad (physical-button nil nil (second event) nil)
                         (loop with x = (third event) with y = (fourth event)
                               for (name left top right bottom) in (session-regions state)
                               when (and (<= left x) (< x right) (<= top y) (< y bottom))
                                 return (list :touch name)))))
           (cond ((not code) (core:dispatch (root host) event))
                 ((not (assoc device (gethash viewer contacts) :test #'equal))
                  (let ((held (rassoc code (gethash viewer contacts) :test #'equal)))
                    (push (cons device code) (gethash viewer contacts))
                    (unless held (dispatch-button host (list (if pad :pad-down :touch-down) (second code)))))))))
        ((:finger-up :pad-up)
         (let ((contact (assoc device (gethash viewer contacts) :test #'equal)))
           (if contact (release contact) (core:dispatch (root host) event))))
        (:finger-move
         (unless (assoc device (gethash viewer contacts) :test #'equal)
           (core:dispatch (root host) event)))))))
