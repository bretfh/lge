(in-package #:lisp-graphics/studio/native)

(export '(walk-shader walk-uniform walk-layer walk-parameter walk-overlay))
(defparameter *walk-vertex*
  "layout(location=0) in vec3 position;
layout(location=1) in vec2 uv;
layout(location=2) in vec3 normal;
layout(location=3) in float layer;
uniform mat4 u_camera, u_projection;
out vec3 worldPos, worldNormal, sampleAt;
out float light;
void main(){
  worldPos=position; worldNormal=normal; sampleAt=vec3(uv,layer);
  light=.89+.36*dot(normal,vec3(.36,.8,-.48));
  gl_Position=u_projection*u_camera*vec4(position,1);
}")
(defparameter *walk-fragment*
  "uniform sampler2DArray materials;
in vec3 sampleAt;
in float light;
out vec4 color;
void main(){
 vec4 c=texture(materials,sampleAt);
 if(c.a<.22) discard;
 color=vec4(mix(c.rgb*light,vec3(.58,.66,.70),smoothstep(8.,100.,1./gl_FragCoord.w)),1.);
}")
(defstruct stage-code source fields size sampled)
(defstruct material pipeline vs fs (values (make-hash-table :test 'equal)))
(defun dispose-material (device material)
  (when material (gpu:release-pipeline device (material-pipeline material))))
(defun translate-stage (source vertex locations)
  "Map Walk's GLES declarations to SDL GPU descriptor sets and explicit std140 offsets."
  (let ((fields nil) (offset 0) (sampled nil) (declarations (make-string-output-stream)))
    (flet ((strip (pattern)
             (setf source (cl-ppcre:regex-replace-all pattern source " ")))
           (names (group) (cl-ppcre:split "\\s*,\\s*" (string-trim '(#\Space #\Tab #\Newline) group))))
      (strip "(?s)/\\*.*?\\*/|//[^\\n]*|#version[^\\n]*|\\bprecision\\s+\\w+\\s+\\w+\\s*;")
      (setf source
            (cl-ppcre:regex-replace-all
             "\\buniform\\s+(?:(?:lowp|mediump|highp)\\s+)?(\\w+)\\s+([^;]+);"
             source
             (lambda (whole type group)
               (declare (ignore whole))
               (dolist (name (names group))
                 (unless (cl-ppcre:scan "^\\w+$" name) (error "Unsupported uniform ~A" name))
                 (if (equal type "sampler2DArray")
                     (progn (assert (not (or sampled vertex))) (setf sampled name))
                     (let ((n (or (cdr (assoc type '(("float" . 1) ("vec2" . 2) ("vec3" . 3)
                                                       ("vec4" . 4) ("mat4" . 16)) :test #'equal))
                                  (error "Unsupported Walk type ~A" type))))
                       (push (list name offset n) fields)
                       (format declarations "layout(offset=~D) ~A ~A;~%" (* 4 offset) type name)
                       (incf offset (max 4 n)))))
               "")
             :simple-calls t))
      (assert (<= offset 4096))
      (setf source
            (cl-ppcre:regex-replace-all
             "(?m)(^|(?<=[;}]))[ \\t]*((?:(?:flat|smooth|centroid|noperspective)\\s+)*)(in|out)\\s+(?:(?:highp|mediump|lowp)\\s+)?(\\w+)\\s+(\\w+(?:\\s*,\\s*\\w+)*)\\s*;"
             source
             (lambda (whole start qual io type group)
               (declare (ignore start))
               (if (and vertex (equal io "in")) whole
                   (with-output-to-string (s)
                     (dolist (name (names group))
                       (let ((slot
                               (cond (vertex
                                      (setf (gethash name locations) (cons (hash-table-count locations) type)))
                                     ((equal io "out") (cons 0 type))
                                     (t (gethash name locations)))))
                         (unless (equal (cdr slot) type) (error "No matching vertex output for ~A" name))
                         (format s "layout(location=~D) ~A~A ~A ~A;~%" (car slot) qual io type name))))))
             :simple-calls t))
      (when vertex
        (setf source (cl-ppcre:regex-replace "\\bvoid\\s+main\\s*\\(" source "void lge_position(")))
      (make-stage-code
       :source (with-output-to-string (s)
                 (write-line "#version 450" s)
                 (when sampled (format s "layout(set=2,binding=0) uniform sampler2DArray ~A;~%" sampled))
                 (when fields
                   (format s "layout(std140,set=~D,binding=0) uniform Params {~%~A};~%"
                           (if vertex 1 3) (get-output-stream-string declarations)))
                 (write-line source s)
                 (when vertex
                   (write-line "void main(){lge_position();gl_Position.z=.5*(gl_Position.z+gl_Position.w);}" s)))
       :fields fields :size offset :sampled sampled))))
(defun material-stages (vs fs)
  (let* ((slots (make-hash-table :test 'equal))
         (v (translate-stage vs t slots)) (f (translate-stage fs nil slots)))
    (values v f)))
(defun link-material (d vs fs layout)
  (multiple-value-bind (v f) (material-stages vs fs)
    (make-material :vs v :fs f
                   :pipeline (gpu:build-pipeline d (stage-code-source v) (stage-code-source f) layout
                                                  :uniform (stage-code-fields v)
                                                  :fragment-uniform (stage-code-fields f)
                                                  :sampled (stage-code-sampled f)))))
(defun walk-shader (fragment)
  "Swap programs only after both stages compile and the GPU accepts the pipeline."
  (let* ((walk (current-walk)) (device (walker-device walk))
         (next (link-material device *walk-vertex* fragment '(3 2 3 1)))
         (old (shiftf (walker-material walk) next)))
    (when old (setf (material-values next) (material-values old)))
    (dispose-material device old)
    t))
(defun walk-layer (entity vertices indices)
  (let* ((walk (current-walk)) (d (walker-device walk))
         (program (link-material d (lisp-graphics/gl/shader:effective-source entity :vertex)
                                 (lisp-graphics/gl/shader:effective-source entity :fragment) '(3 3 3))))
    (handler-case
        (let ((id (walk-mesh vertices indices 9 8)))
          (setf (part-material (nth (1- id) (walker-parts walk))) program)
          id)
      (error (e) (dispose-material d program) (error e)))))
(defun walk-parameter (id name value)
  (let* ((part (nth (1- id) (walker-parts (current-walk)))) (mat (and part (part-material part)))
         (v (if (realp value) (vector value) (coerce value 'vector))))
    (unless (and mat (some (lambda (stage)
                             (eql (third (assoc name (stage-code-fields stage) :test #'equal)) (length v)))
                           (list (material-vs mat) (material-fs mat))))
      (error "Missing or incompatible layer parameter ~A" name))
    (setf (gethash name (material-values mat)) (copy-seq v))))
(defun walk-uniform (name x y z w)
  (let ((walk (current-walk)))
    (unless (walker-material walk) (walk-shader *walk-fragment*))
    (setf (gethash name (material-values (walker-material walk))) (vector x y z w))))
(defun walk-sky (walk)
  (let* ((mat (walker-material walk)) (sky (and mat (gethash "sky" (material-values mat)))))
    (if sky (loop for i below 3 sum (ash (round (* 255 (max 0 (min 1 (aref sky i))))) (* 8 (- 2 i)))) :base)))
(defun walk-overlay (prompt item title detail pulse)
  (setf (walker-overlay (current-walk)) (list prompt item title detail pulse)))
(defun pack-stage (stage material matrix camera)
  (when (stage-code-fields stage)
    (let ((out (make-array (stage-code-size stage) :element-type 'single-float :initial-element 0f0)))
      (loop for (name offset size) in (stage-code-fields stage)
            for data = (cond ((equal name "u_camera") matrix)
                             ((equal name "u_projection") (subseq matrix 16))
                             ((member name '("u_eye" "eye") :test #'equal) camera)
                             ((equal name "angles") (vector (- (aref camera 3)) (aref camera 4)))
                             (t (gethash name (material-values material))))
            when data do
              (dotimes (i (min size (length data))) (setf (aref out (+ offset i)) (float (aref data i) 1f0))))
      out)))
(defun draw-walk (walk d cmd rect matrix)
  (let ((*walker* walk))
    (unless (walker-material walk) (walk-shader *walk-fragment*)))
  (unless (walker-texture walk)
    (setf (walker-texture walk) (gpu:rgba-layers d cmd (walker-atlas walk) (walker-size walk) (walker-layers walk))))
  (unless (walker-sampler walk) (setf (walker-sampler walk) (gpu:sampler d)))
  (loop for part in (walker-parts walk) do
    (let* ((mat (or (part-material part) (walker-material walk))) (pipe (material-pipeline mat)))
      (when (part-dirty part)
        (let ((next (gpu:mesh d cmd pipe (if (part-material part) (part-vertices part) (packed-part part))
                              (part-indices part))))
          (when (part-mesh part) (gpu:release-mesh d (part-mesh part)))
          (setf (part-mesh part) next (part-dirty part) nil)))
      (let ((mesh (part-mesh part)))
        (when (or (not (eq pipe (gpu:mesh-pipeline mesh))) (null (gpu:mesh-parameters mesh)))
          (setf (gpu:mesh-pipeline mesh) pipe
                (gpu:mesh-parameters mesh)
                (lambda (matrix)
                  (let ((camera (desk-walk (walker-desk walk))))
                    (values (pack-stage (material-vs mat) mat matrix camera)
                            (pack-stage (material-fs mat) mat matrix camera)))))))))
  (gpu:draw d cmd (mapcar #'part-mesh (walker-parts walk)) rect matrix
            (walker-texture walk) (walker-sampler walk)))
