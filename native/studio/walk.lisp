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
  (studio-walk-view x y z yaw pitch (if (eq playing :animating) 2 (flag playing)) title detail))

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

(export '(walk-motion walk-motion-line walk-motion-open-p))
(host:define-alien-routine "studio_motion_begin" host:int
  (clip host:c-string) (detail host:c-string) (count host:int))
(host:define-alien-routine "studio_motion_control" host:float
  (i host:int) (label host:c-string) (value host:float)
  (low host:float) (high host:float) (refresh host:int))
(host:define-alien-routine "studio_motion_line" host:void
  (x host:float) (y host:float) (z host:float)
  (u host:float) (v host:float) (w host:float) (side host:int))
(host:define-alien-routine "studio_motion_open" host:int)
(defun walk-motion-open-p () (plusp (studio-motion-open)))
(defun walk-motion (clip detail controls values &key refresh)
  "Register one Walk inspector frame. CONTROLS holds (label low high) rows.
Update the project-owned VALUES vector and return :RESET, :COMPARE or :EXPORT.
Pass REFRESH after replacing the vector. Omit this API for a plain walk."
  (assert (= (length controls) (length values)))
  (let ((action (studio-motion-begin clip detail (length controls))))
    (loop for (name low high) in controls for i from 0 do
      (assert (<= low (aref values i) high))
      (setf (aref values i) (studio-motion-control i name (float (aref values i) 1f0)
                                                  (float low 1f0) (float high 1f0) (flag refresh))))
    (nth action '(nil :reset :compare :export))))
(defun walk-motion-line (start end &optional (side 0))
  "Segment in camera-relative metres, Y up. SIDE is negative on the left."
  (flet ((f (point i) (float (elt point i) 1f0)))
    (studio-motion-line (f start 0) (f start 1) (f start 2)
                        (f end 0) (f end 1) (f end 2) side)))

(export '(walk-layer walk-parameter))
(host:define-alien-routine "studio_walk_material" host:int
  (id host:int) (vertex host:c-string) (fragment host:c-string))
(host:define-alien-routine "studio_walk_parameter" host:int
  (id host:int) (name host:c-string) (n host:int)
  (a host:float) (b host:float) (c host:float) (d host:float))
(defun walk-layer (entity vertices indices)
  "Render an LGE entity in Walk with its own shader and three vec3 attributes."
  (let ((id (walk-mesh vertices indices 9 8)))
    (flet ((stage (type)
             (format nil "#version 300 es~%precision highp float;~%~A"
                     (lge2/gl/shader:effective-source entity type))))
      (unless (plusp (studio-walk-material id (stage :vertex) (stage :fragment)))
        (error "Failed to link Walk layer ~S" entity)))
    id))
(defun walk-parameter (id name value)
  "Update a float or vec4 on a Walk layer."
  (let ((values (if (realp value) (list value) (coerce value 'list))))
    (assert (member (length values) '(1 4)))
    (flet ((f (i) (float (or (nth i values) 0) 1f0)))
      (unless (plusp (studio-walk-parameter id name (length values) (f 0) (f 1) (f 2) (f 3)))
        (error "Missing Walk layer ~A parameter ~A" id name)))))
