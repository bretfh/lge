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
              (funcall hook dt (logand code 255) turn pitch
                       :restart (logbitp 8 code) :next (logbitp 9 code)
                       :follow (logbitp 10 code) :save (logbitp 11 code) :init (logbitp 12 code))
            (error (e) (setf *problem* (princ-to-string e) *refresh* t))))))))

(export '(walk-shader walk-uniform walk-overlay walk-audio))
(host:define-alien-routine "studio_walk_shader" host:int (source host:c-string))
(host:define-alien-routine "studio_walk_uniform" host:void
  (name host:c-string) (a host:float) (b host:float) (c host:float) (d host:float))
(host:define-alien-routine "studio_walk_overlay" host:void
  (prompt host:c-string) (item host:c-string) (title host:c-string) (detail host:c-string) (pulse host:float))
(host:define-alien-routine "studio_walk_audio" host:int
  (buffer sys:system-area-pointer) (frames host:int))

(defun walk-shader (source)
  (unless (plusp (studio-walk-shader source)) (error "Could not link Walk material")))
(defun walk-uniform (name a b c d)
  (studio-walk-uniform name (float a 1f0) (float b 1f0) (float c 1f0) (float d 1f0)))
(defun walk-overlay (prompt item title detail pulse)
  (studio-walk-overlay prompt item title detail (float pulse 1f0)))
(defun walk-audio (mix)
  "Fill one bounded queue. MIX takes a frame count and returns 48kHz stereo floats."
  (let ((frames (studio-walk-audio (sys:int-sap 0) 0)))
    (when (plusp frames)
      (let ((data (funcall mix frames)))
        (check-type data (simple-array single-float (*)))
        (assert (= (length data) (* 2 frames)))
        (sys:with-pinned-objects (data)
          (studio-walk-audio (sys:vector-sap data) frames))))))
