(in-package #:lisp-graphics/gpu)

;; Explicit pipeline descriptions. Each vertex stream is interleaved
;; single floats. An optional second stream advances once per instance.
(defcstruct shader-info
  (size :size) (code :pointer) (entry :pointer) (format :uint32) (stage :uint32)
  (samplers :uint32) (textures :uint32) (buffers :uint32) (uniforms :uint32) (props :uint32))
(defcstruct input-state (streams :pointer) (count :uint32) (attrs :pointer) (n :uint32))
(defcstruct targets (colors :pointer) (n :uint32) (depth :uint32) (has-depth :uint8) (pad :uint8 :count 3))
(defcstruct raster (fill :int) (cull :int) (front :int) (bias :float :count 3)
  (biased :uint8) (clip :uint8) (pad :uint16))
(defcstruct depth-state (compare :int) (stencil :int :count 8) (masks :uint16)
  (test :uint8) (write-depth :uint8) (padding :uint32))
(defcstruct pipeline-info
  (vs :pointer) (fs :pointer) (input (:struct input-state)) (primitive :uint32)
  (raster (:struct raster)) (samples :uint32 :count 3)
  (depth (:struct depth-state)) (targets (:struct targets)) (props :uint32))
(defcstruct color-info (format :uint32) (blend :uint32 :count 6) (mask :uint8)
  (enable :uint8) (rest :uint8 :count 6))
(defcstruct color-target (texture :pointer) (level :uint32) (layer :uint32) (clear :float :count 4)
  (load :uint32) (store :uint32) (resolve :pointer) (rest :uint32 :count 3))
(defcstruct depth-target (texture :pointer) (clear :float) (load :int) (store :int)
  (stencil-load :int) (stencil-store :int) (flags :uint32))
(defcstruct binding (buffer :pointer) (offset :uint32) (size :uint32))
(bindings
 (new-shader "SDL_CreateGPUShader" :pointer :pointer :pointer)
 (release-shader "SDL_ReleaseGPUShader" :void :pointer :pointer)
 (new-pipeline "SDL_CreateGPUGraphicsPipeline" :pointer :pointer :pointer)
 (free-pipeline "SDL_ReleaseGPUGraphicsPipeline" :void :pointer :pointer)
 (new-buffer "SDL_CreateGPUBuffer" :pointer :pointer :pointer)
 (free-buffer "SDL_ReleaseGPUBuffer" :void :pointer :pointer)
 (upload-buffer "SDL_UploadToGPUBuffer" :void :pointer :pointer :pointer :bool)
 (begin-render "SDL_BeginGPURenderPass" :pointer :pointer :pointer :uint32 :pointer)
 (end-render "SDL_EndGPURenderPass" :void :pointer)
 (viewport "SDL_SetGPUViewport" :void :pointer :pointer)
 (scissor "SDL_SetGPUScissor" :void :pointer :pointer)
 (bind-pipeline "SDL_BindGPUGraphicsPipeline" :void :pointer :pointer)
 (bind-vertices "SDL_BindGPUVertexBuffers" :void :pointer :uint32 :pointer :uint32)
 (bind-indices "SDL_BindGPUIndexBuffer" :void :pointer :pointer :int)
 (push-fragment "SDL_PushGPUFragmentUniformData" :void :pointer :uint32 :pointer :uint32)
 (push-vertex "SDL_PushGPUVertexUniformData" :void :pointer :uint32 :pointer :uint32)
 (draw-indexed "SDL_DrawGPUIndexedPrimitives" :void :pointer :uint32 :uint32 :uint32 :int32 :uint32))

(defvar *builtins* (make-hash-table :test 'equal))
(defvar *compiler* "glslang")
(defvar *cross* "spirv-cross")
(defun shader-bytes (source stage metal)
  (or (gethash (list source stage metal) *builtins*) (compile-stage source stage metal)))
(defun compile-stage (source stage metal)
  (if (typep source '(simple-array (unsigned-byte 8) (*))) source
      (uiop:with-temporary-file (:pathname path :stream stream :type "spv")
        (close stream)
        (with-input-from-string (in source)
          (uiop:run-program (list *compiler* "--stdin" "-S" (if (zerop stage) "vert" "frag")
                                  "-V" "-o" (namestring path))
                            :input in :output *error-output* :error-output :output))
        (if metal
            (babel:string-to-octets
             (concatenate 'string
                          (uiop:run-program (list *cross* (namestring path) "--msl" "--msl-version" "20100")
                                            :output :string)
                          (string #\Null)) :encoding :utf-8)
            (alexandria:read-file-into-byte-vector path)))))

(defun texture-count (sampled)
  "How many textures a fragment shader reads. SAMPLED is a number, NIL for none or anything else for one."
  (cond ((integerp sampled) sampled) (sampled 1) (t 0)))
(defun shader (d source stage uniform &optional sampled)
  (let* ((metal (equal "metal" (driver d))) (bytes (shader-bytes source stage metal)))
    (with-pointer-to-vector-data (p bytes)
      (with-foreign-string (entry (if metal "main0" "main"))
        (with-record (info shader-info size (length bytes) code p entry entry stage stage
                           format (if metal +msl+ +spirv+) uniforms (if uniform 1 0) samplers (texture-count sampled))
          (checked (new-shader (device-ptr d) info)))))))
(defstruct pipeline handle vertex-size instance-size uniform fragment-uniform sampled)
(defun stride (widths)
  (assert (every (lambda (w) (typep w '(integer 1 4))) widths))
  (reduce #'+ widths :initial-value 0))
(defun set-words (p start &rest values)
  (loop for x in values for i from start do (setf (mem-aref p :uint32 i) x)))
(defun build-pipeline (d vertex fragment layout &key instances uniform fragment-uniform cull blend sampled (depth-test t) (depth-write depth-test))
  "Compile a new pipeline before releasing the previous live revision.
Supply GLSL 450 strings or precompiled stage octets for the active driver."
  (let ((vs nil) (fs nil) (dev (device-ptr d))
        (n (+ (length layout) (length instances)))
        (streams (if instances (list layout instances) (list layout))))
    (assert (<= 1 n 16))
    (unwind-protect
         (progn
           (setf vs (shader d vertex 0 uniform) fs (shader d fragment 1 fragment-uniform sampled))
           (with-foreign-objects ((attrs :uint32 (* n 4)) (buffers :uint32 8))
             (loop with i = 0 for widths in streams for slot from 0 do
               (set-words buffers (* slot 4) slot (* 4 (stride widths)) slot 0)
               (loop with offset = 0 for width in widths do
                 (set-words attrs (* i 4) i slot (+ 8 width) offset)
                 (incf offset (* 4 width)) (incf i)))
             (with-record (color color-info format +bgra+)
               (when blend
                 (set-words (sub color color-info blend) 0 (if (eq blend :premultiplied) 2 7) 8 1 2 8 1)
                 (setf (slot color color-info enable) 1))
               (with-record (spec pipeline-info vs vs fs fs)
                 (let ((input (sub spec pipeline-info input)) (targets (sub spec pipeline-info targets))
                       (depth (sub spec pipeline-info depth)))
                   (setf (slot input input-state streams) buffers (slot input input-state count) (length streams)
                         (slot input input-state attrs) attrs (slot input input-state n) n
                         (slot targets targets colors) color (slot targets targets n) 1
                         (slot targets targets has-depth) 1 (slot targets targets depth) +depth+
                         (slot depth depth-state compare) 4 (slot depth depth-state test) (if depth-test 1 0)
                         (slot depth depth-state write-depth) (if depth-write 1 0)
                         (slot (sub spec pipeline-info raster) raster clip) 1
                         (slot (sub spec pipeline-info raster) raster cull) (if cull 2 0)))
                 (make-pipeline :handle (checked (new-pipeline dev spec))
                                :vertex-size (stride layout) :instance-size (stride instances)
                                :uniform uniform :fragment-uniform fragment-uniform :sampled sampled)))))
      (when vs (release-shader dev vs))
      (when fs (release-shader dev fs)))))
(defun release-pipeline (d p)
  (when (pipeline-handle p) (free-pipeline (device-ptr d) (shiftf (pipeline-handle p) nil))))

(defstruct mesh vertex index instances count copies pipeline parameters)
(defun buffer (d cmd values type usage)
  (let* ((data (coerce values `(simple-array ,type (*))))
         (dev (device-ptr d)) (size (* 4 (length data))) (buf (staging d size)))
    (unwind-protect
         (with-record (info buffer-info usage usage size size)
           (with-pointer-to-vector-data (p data) (stage d buf p size))
           (let ((gpu (checked (new-buffer dev info))))
             (handler-case
                 (with-record (src location buffer buf)
                   (with-record (dst binding buffer gpu size size)
                     (with-pass (pass cmd) (upload-buffer pass src dst nil)))
                   gpu)
               (error (e) (free-buffer dev gpu) (error e)))))
      (free-transfer dev buf))))
(defun release-mesh (d mesh)
  (dolist (p (list (shiftf (mesh-vertex mesh) nil) (shiftf (mesh-index mesh) nil)
                   (shiftf (mesh-instances mesh) nil)))
    (when p (free-buffer (device-ptr d) p))))
(defun mesh (d cmd pipeline vertices indices &optional instances)
  (let* ((stride (pipeline-vertex-size pipeline)) (step (pipeline-instance-size pipeline))
         (verts (/ (length vertices) stride)) (copies (if (plusp step) (/ (length instances) step) 1))
         (m (make-mesh :count (length indices) :copies copies :pipeline pipeline)))
    (assert (and (integerp verts) (integerp copies) (plusp copies) (plusp (length indices))
                 (or (plusp step) (null instances))
                 (every (lambda (i) (and (integerp i) (<= 0 i) (< i verts))) indices)))
    (handler-case
        (progn
          (setf (mesh-vertex m) (buffer d cmd vertices 'single-float 1)
                (mesh-index m) (buffer d cmd indices '(unsigned-byte 32) 2))
          (when instances (setf (mesh-instances m) (buffer d cmd instances 'single-float 1)))
          m)
      (error (e) (release-mesh d m) (error e)))))
(bindings
 (make-sampler "SDL_CreateGPUSampler" :pointer :pointer :pointer)
 (drop-sampler "SDL_ReleaseGPUSampler" :void :pointer :pointer)
 (bind-texture "SDL_BindGPUFragmentSamplers" :void :pointer :uint32 :pointer :uint32))
(defcstruct sampler-info (options :uint32 :count 13))
(defun sampler (d)
  (with-record (info sampler-info) (checked (make-sampler (device-ptr d) info))))
(defun free-sampler (d sampler) (drop-sampler (device-ptr d) sampler))
(defun draw (d cmd meshes rect &optional matrix textures sampler (output (device-output d)) (depth (device-depth d))
                                 (width (device-w d)) (height (device-h d)))
  "Draw indexed meshes into a framebuffer-pixel viewport, retaining the surrounding UI.
TEXTURES is one texture or a list, bound in order. Give OUTPUT, DEPTH and their size to clear and draw a texture."
  (destructuring-bind (x y w h) rect
    (assert (and (<= 0 x) (<= 0 y) (plusp w) (plusp h)
                 (<= (+ x w) width) (<= (+ y h) height)))
    (with-record (color color-target texture output load (if (eq output (device-output d)) 0 1))
      (dotimes (i 4) (setf (mem-aref (sub color color-target clear) :float i) 1f0))
      (with-record (z depth-target texture depth clear 1f0 load 1 store 1
                      stencil-load 2 stencil-store 1)
        (let ((pass (checked (begin-render cmd color 1 z))))
          (unwind-protect
               (with-foreign-objects ((vp :float 6) (box :int 4) (v '(:struct binding) 2))
                 (loop for value in (list x y w h 0 1) for i from 0 do
                   (when (< i 4) (setf (mem-aref box :int i) value))
                   (setf (mem-aref vp :float i) (float value 1f0)))
                 (viewport pass vp) (scissor pass box)
                 (dolist (mesh meshes)
                   (let ((pipe (mesh-pipeline mesh)))
                     (multiple-value-bind (vertex fragment)
                         (if (mesh-parameters mesh) (funcall (mesh-parameters mesh) matrix) matrix)
                       (when (pipeline-uniform pipe)
                         (check-type vertex (simple-array single-float (*)))
                         (with-pointer-to-vector-data (p vertex) (push-vertex cmd 0 p (* 4 (length vertex)))))
                       (when (pipeline-fragment-uniform pipe)
                         (check-type fragment (simple-array single-float (*)))
                         (with-pointer-to-vector-data (p fragment) (push-fragment cmd 0 p (* 4 (length fragment))))))
                     (bind-pipeline pass (pipeline-handle pipe))
                     (let ((n (texture-count (pipeline-sampled pipe)))
                           (textures (if (listp textures) textures (list textures))))
                       (when (and textures (plusp n))
                         (with-foreign-object (pairs :pointer (* 2 n))
                           (loop for i below n
                                 do (setf (mem-aref pairs :pointer (* 2 i)) (or (nth i textures) (error "A pipeline needs ~D textures" n))
                                          (mem-aref pairs :pointer (1+ (* 2 i))) sampler))
                           (bind-texture pass 0 pairs n))))
                     (loop for buf in (list (mesh-vertex mesh) (mesh-instances mesh))
                           for i from 0 when buf do
                             (let ((entry (mem-aptr v '(:struct binding) i)))
                               (setf (slot entry binding buffer) buf (slot entry binding offset) 0)))
                     (bind-vertices pass 0 v (if (mesh-instances mesh) 2 1))
                     (with-record (idx binding buffer (mesh-index mesh)) (bind-indices pass idx 1))
                     (draw-indexed pass (mesh-count mesh) (mesh-copies mesh) 0 0 0))))
            (end-render pass)))))))

(defparameter *quad-vertex* "#version 450
layout(location=0) in vec2 point;
layout(location=0) out vec2 uv;
void main(){uv=vec2(.5)+point*vec2(.5,-.5);gl_Position=vec4(point,0,1);}")
(defparameter *quad-fragment* "#version 450
layout(set=2,binding=0) uniform sampler2D layer;
layout(location=0) in vec2 uv;
layout(location=0) out vec4 frag;
void main(){frag=texture(layer,uv);}")
(defun cache-overlay-shaders (&key metal)
  "Compile both compositor stages into the image before distributing an application."
  (loop for source in (list *quad-vertex* *quad-fragment*) for stage from 0
        do (setf (gethash (list source stage metal) *builtins*)
                 (compile-stage source stage metal))))

(defstruct layers pipeline sampler quad)
(defun release-layers (d)
  (let ((layers (shiftf (device-layers d) nil)))
    (when layers
      (when (layers-quad layers) (release-mesh d (layers-quad layers)))
      (when (layers-sampler layers) (free-sampler d (layers-sampler layers)))
      (when (layers-pipeline layers) (release-pipeline d (layers-pipeline layers))))))
(defun create-layers (d cmd)
  (let ((layers (make-layers)))
    (setf (device-layers d) layers)
    (handler-case
        (progn
          (setf (layers-sampler layers) (sampler d)
                (layers-pipeline layers)
                (build-pipeline d *quad-vertex* *quad-fragment* '(2) :sampled t :depth-test nil :blend :premultiplied)
                (layers-quad layers)
                (mesh d cmd (layers-pipeline layers) #(-1.0 -1.0 1.0 -1.0 1.0 1.0 -1.0 1.0) #(0 1 2 0 2 3)))
          layers)
      (error (e) (release-layers d) (error e)))))
(defun composite (d cmd pixels)
  "Composite a premultiplied BGRA layer over the current render target."
  (let* ((w (device-w d)) (h (device-h d))
         (layers (or (device-layers d) (create-layers d cmd)))
         (tex (or (device-overlay d) (setf (device-overlay d) (texture d w h)))))
    (upload d cmd tex pixels w h (device-staging d))
    (draw d cmd (list (layers-quad layers)) (list 0 0 w h) nil tex (layers-sampler layers))))
