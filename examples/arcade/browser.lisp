(in-package #:arcade)

(defun hud-draws-frame ()
  (multiple-value-bind (data count layout) (hud-rows)
    (view:draws :pass "hud" :mesh text:+quad-mesh+ :instances count :layout layout :data data)))

(defun signs-draws-frame ()
  (multiple-value-bind (data count which) (sign-rows)
                       (view:draws :pass "signs" :mesh text:+quad-mesh+ :instances count
                                   :layout which :data data)))

(defun room-draws-frame ()
  (view:draws :pass "world" :mesh "room" :instances 1
              :layout "solid-rows" :data (room-rows-bytes)))

(defun view-frame ()
  (multiple-value-bind (camera projection eye) (view-matrices)
    (view:view :projection projection :camera camera :eye eye)))

(defun draws-frame ()
  (view:draws :pass "world" :mesh "cabinet" :instances (length +cabinets+)
              :layout "solid-rows" :data (rows-bytes)))

(defun frames ()
  (list (cons (view:draws-key "world" "cabinet") (draws-frame))
        (cons (view:draws-key "world" "room") (room-draws-frame))
        (cons (view:draws-key "signs" text:+quad-mesh+) (signs-draws-frame))
        (cons (view:draws-key "hud" text:+quad-mesh+) (hud-draws-frame))
        (cons view:+view-key+ (view-frame))))

(defmethod game:greet ((g arcade) id)
           (call-next-method)
           (dolist (pair (frames))
             (lisp-graphics/serve/socket:send-to id (cdr pair) :key (car pair))))

(defmethod game:act ((g arcade) id what)
           (declare (ignore id))
           (let ((type (frame:frame-type what)))
             (cond ((string= "look" type)
                    (incf *spin* (* 0.004 (view:look-dx what))))
                   ((and (string= "act" type) (lisp-graphics/wire/scene:act-down what)
                         (not (string= "pointer" (lisp-graphics/wire/scene:act-name what))))
                    (fly (keymap:action (lisp-graphics/wire/scene:act-action what)))))))

(defmethod game:tick :after ((g arcade) seconds)
  (declare (ignore seconds))
  (unless (typep (core:context g) 'app:context)
    (dolist (pair (frames)) (lisp-graphics/serve/socket:broadcast (cdr pair) :key (car pair)))))
