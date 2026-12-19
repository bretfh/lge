(in-package #:lge2/studio/native)

(export '(walk-atlas walk-mesh walk-update walk-view))
(host:define-alien-routine "studio_walk_input" host:int (turn host:float :out) (pitch host:float :out))
(host:define-alien-routine "studio_walk_atlas" host:int
  (data sys:system-area-pointer) (size host:int) (layers host:int))
(host:define-alien-routine "studio_walk_mesh" host:int
  (data sys:system-area-pointer) (n host:int) (stride host:int) (layer host:int)
  (indices sys:system-area-pointer) (count host:int))
(host:define-alien-routine "studio_walk_update" host:int
  (id host:int) (data sys:system-area-pointer) (n host:int) (radius host:float))
(host:define-alien-routine "studio_walk_view" host:void
  (x host:float) (y host:float) (z host:float) (yaw host:float) (pitch host:float)
  (running host:int) (line host:c-string) (detail host:c-string))

(defun walk-atlas (rgba size layers)
  "Replace inspection geometry. Call once per new context, before WALK-MESH."
  (check-type rgba (simple-array (unsigned-byte 8) (*)))
  (assert (and (plusp size) (plusp layers) (= (length rgba) (* 4 size size layers))))
  (sys:with-pinned-objects (rgba)
    (assert (plusp (studio-walk-atlas (sys:vector-sap rgba) size layers)))))

(defun walk-mesh (verts indices stride layer)
  "Indexed triangles, XYZ UV normal XYZ, material array index at float offset LAYER."
  (check-type verts (simple-array single-float (*)))
  (check-type indices (simple-array (unsigned-byte 32) (*)))
  (assert (and (<= 8 layer) (< layer stride) (plusp (length verts))
               (zerop (mod (length verts) stride)) (zerop (mod (length indices) 3))))
  (sys:with-pinned-objects (verts indices)
    (let ((id (studio-walk-mesh (sys:vector-sap verts) (length verts) stride layer
                                (sys:vector-sap indices) (length indices))))
      (assert (plusp id)) id)))

(defun walk-update (id verts radius)
  "Update positions in place. RADIUS bounds the motion around the original mesh centre."
  (check-type verts (simple-array single-float (*)))
  (sys:with-pinned-objects (verts)
    (assert (plusp (studio-walk-update id (sys:vector-sap verts) (length verts) radius)))))

(defun walk-view (x y z yaw pitch playing title detail)
  (studio-walk-view x y z yaw pitch (flag playing) title detail))

(defun preview-walk (dt)
  (let ((hook (production-hook :walk)))
    (when hook
      (multiple-value-bind (code turn pitch) (studio-walk-input)
        (when (>= code 0)
          (handler-case
              (funcall hook dt (logand code 63) turn pitch
                       :restart (logbitp 8 code) :next (logbitp 9 code)
                       :follow (logbitp 10 code) :save (logbitp 11 code) :init (logbitp 12 code))
            (error (e) (setf *problem* (princ-to-string e) *refresh* t))))))))
