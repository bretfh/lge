;; Loaded only in a private test process. The original ACT and TICK methods
;; remain in charge of input and physics. Change the shader only after the
;; game's own Space handler changes gravity, and restore it on the next Space.
(in-package :bounce)
(defvar *base-fragment* *fragment*)
(defvar *last-gravity* *gravity*)
(defvar *last-body* nil)
(defvar *updates* 0)
(defmethod game:tick :after ((g bounce) seconds)
  (declare (ignore g seconds))
  (unless (eq *last-body* (aref *bodies* 0))
    (when *last-body* (pushnew :shuffle cl-user::*observed*) (format t "~&TEST shuffle~%") (finish-output))
    (setf *last-body* (aref *bodies* 0)))
  (unless (= *last-gravity* *gravity*)
    (setf *last-gravity* *gravity*
          *fragment* (if (zerop *gravity*)
                         "in vec3 v_color;
                          out vec4 frag;
                          void main(){frag=vec4(0.0,1.0,1.0,1.0);}"
                         *base-fragment*))
    (pushnew (if (zerop *gravity*) :gravity-off :gravity-on) cl-user::*observed*)
    (reshade)
    (format t "~&TEST reshade ~d gravity ~,1f count ~d~%"
            (incf *updates*) *gravity* (length *bodies*))
    (finish-output)))
