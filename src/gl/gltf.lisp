(defpackage #:lisp-graphics/gl/gltf
  (:use #:cl)
  (:documentation "Read binary glTF files. Use READ-GLB for a character with one
skin and READ-SCENE for the original node hierarchy, cameras and materials.
The two readers use different index spaces for animation tracks.")
  (:local-nicknames (#:jzon #:com.inuoe.jzon) (#:sample #:lisp-graphics/gl/sample)
                    (#:png #:lisp-graphics/gl/png))
  (:export #:read-glb #:model #:model-joints #:model-parents #:model-inverses
           #:model-rests #:model-prims #:model-anims #:joint-of
           #:prim #:prim-material #:prim-positions #:prim-normals #:prim-uvs
           #:prim-joints #:prim-weights #:prim-indices #:prim-count
           #:anim #:anim-name #:anim-duration #:anim-tracks #:anim-named
           #:track-translate #:track-rotate #:track-scale
           #:read-scene #:scene #:scene-nodes #:scene-meshes #:scene-materials
           #:scene-images #:scene-cameras #:scene-anims
           #:node #:node-name #:node-parent #:node-mesh #:node-camera #:node-extras
           #:node-local #:node-world #:node-named
           #:material #:material-name #:material-colour #:material-texture
           #:material-emissive #:material-emissive-texture
           #:image-rgba #:world-point #:world-direction))

(in-package #:lisp-graphics/gl/gltf)

(defstruct model joints parents inverses rests prims anims)
(defstruct prim material positions normals uvs joints weights indices count)
(defstruct anim name duration tracks)
(defstruct track translate rotate scale)
(setf (documentation 'model-joints 'function) "Vector of joint names in parent-first order."
      (documentation 'model-parents 'function) "Parent joint indices, with -1 for each root."
      (documentation 'model-inverses 'function) "Vector of inverse bind matrices, each 16 column-major elements."
      (documentation 'model-rests 'function) "Local poses by joint, each a list of XYZ translation, XYZW quaternion and XYZ scale."
      (documentation 'model-prims 'function) "Indexed primitives flattened across meshes in file order."
      (documentation 'model-anims 'function) "List of clips in file order. Use ANIM-NAMED for lookup."
      (documentation 'prim-material 'function) "Material name in a MODEL or material index in a SCENE."
      (documentation 'prim-positions 'function) "Packed local XYZ coordinates, three floats per vertex."
      (documentation 'prim-normals 'function) "Packed XYZ normals, or NIL if absent."
      (documentation 'prim-uvs 'function) "Packed UV pairs from TEXCOORD_0, or NIL if absent."
      (documentation 'prim-joints 'function) "Four joint indices per vertex, remapped by READ-GLB. NIL if absent."
      (documentation 'prim-weights 'function) "Four weights per vertex in PRIM-JOINTS order, or NIL if absent."
      (documentation 'prim-indices 'function) "Vertex indices in draw order. Use their length for an indexed draw."
      (documentation 'prim-count 'function) "Number of vertices in the position attribute, including unused vertices."
      (documentation 'anim-name 'function) "Source clip name, or NIL if unnamed."
      (documentation 'anim-duration 'function) "Last imported key time in seconds, minimum 0.001. Playback speed is separate."
      (documentation 'anim-tracks 'function) "Tracks by joint in a MODEL or node in a SCENE. Missing channels hold rest values. Cubic spline tangents are discarded."
      (documentation 'track-translate 'function) "Local XYZ translation channel with key times in seconds."
      (documentation 'track-rotate 'function) "Local XYZW quaternion channel with key times in seconds."
      (documentation 'track-scale 'function) "Local XYZ scale channel with key times in seconds.")

(defun %u32 (b at)
  (logior (aref b at) (ash (aref b (+ at 1)) 8) (ash (aref b (+ at 2)) 16) (ash (aref b (+ at 3)) 24)))

(defun %u16 (b at) (logior (aref b at) (ash (aref b (+ at 1)) 8)))

(defun %f32 (b at)
  (let ((u (%u32 b at)))
    (lisp-graphics/implementation:make-single-float (if (>= u #x80000000) (- u #x100000000) u))))

(defun %slurp (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((b (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence b s)
      b)))

(defun %chunks (b)
  (unless (and (> (length b) 20) (= (%u32 b 0) #x46546C67))
    (error "not a GLB file: no glTF magic"))
  (let* ((jlen (%u32 b 12))
         (json (jzon:parse (babel:octets-to-string b :start 20 :end (+ 20 jlen) :encoding :utf-8)))
         (bin-at (+ 20 jlen)))
    (values json (if (< bin-at (length b)) (+ bin-at 8) nil))))

(defun %get (h &rest keys)
  (let ((x h))
    (dolist (k keys x)
      (setf x (etypecase k
                (string (and x (gethash k x)))
                (integer (and x (aref x k))))))))

(defparameter +width+ '(("SCALAR" . 1) ("VEC2" . 2) ("VEC3" . 3) ("VEC4" . 4) ("MAT4" . 16)))

(defun %component (b at type normalised)
  (case type
    (5126 (%f32 b at))
    (5121 (if normalised (/ (aref b at) 255.0) (aref b at)))
    (5123 (if normalised (/ (%u16 b at) 65535.0) (%u16 b at)))
    (5125 (%u32 b at))
    (t (error "accessor component type ~d is not read" type))))

(defun %size (type) (case type (5126 4) (5125 4) (5123 2) (5121 1)))

(defun %accessor (json b bin index)
  (let* ((a (%get json "accessors" index))
         (view (%get json "bufferViews" (gethash "bufferView" a)))
         (type (gethash "componentType" a))
         (width (cdr (assoc (gethash "type" a) +width+ :test #'string=)))
         (count (gethash "count" a))
         (norm (gethash "normalized" a))
         (size (%size type))
         (stride (or (gethash "byteStride" view) (* size width)))
         (start (+ bin (or (gethash "byteOffset" view) 0) (or (gethash "byteOffset" a) 0)))
         (out (make-array (* count width))))
    (dotimes (i count (values out width count))
      (dotimes (c width)
        (setf (svref out (+ (* i width) c))
              (%component b (+ start (* i stride) (* c size)) type norm))))))

(defun %floats (v)
  (map '(simple-array single-float (*)) (lambda (x) (float x 1.0)) v))

(defun %parent-table (json)
  (let ((parent (make-hash-table)))
    (loop :for n :across (%get json "nodes")
          :for i :from 0
          :do (loop :for c :across (or (gethash "children" n) #()) :do (setf (gethash c parent) i)))
    parent))

(defun %order (nodes parent)
  (let ((done '()) (left (coerce nodes 'list)))
    (loop :while left
          :do (let ((ready (find-if (lambda (n)
                                      (let ((p (gethash n parent)))
                                        (loop :while (and p (not (find p nodes))) :do (setf p (gethash p parent)))
                                        (or (null p) (member p done))))
                                    left)))
                (unless ready (error "the skin's joints form no tree"))
                (setf done (append done (list ready)) left (remove ready left))))
    done))

(defun %joint-parent (n nodes parent)
  (let ((p (gethash n parent)))
    (loop :while (and p (not (find p nodes))) :do (setf p (gethash p parent)))
    p))

(defun %rest (node)
  (list (coerce (or (gethash "translation" node) #(0 0 0)) 'list)
        (coerce (or (gethash "rotation" node) #(0 0 0 1)) 'list)
        (coerce (or (gethash "scale" node) #(1 1 1)) 'list)))

(defun %mesh-prims (json b bin mesh remap)
  (loop :for p :across (gethash "primitives" mesh)
        :for at := (gethash "attributes" p)
        :collect (flet ((acc (k) (let ((i (gethash k at))) (and i (%accessor json b bin i)))))
                   (let ((joints (acc "JOINTS_0")))
                     (when (and joints remap)
                       (setf joints (map 'vector (lambda (j) (svref remap j)) joints)))
                     (make-prim :material (if remap
                                              (%get json "materials" (gethash "material" p) "name")
                                              (gethash "material" p))
                                :positions (%floats (acc "POSITION"))
                                :normals (let ((n (acc "NORMAL"))) (and n (%floats n)))
                                :uvs (let ((u (acc "TEXCOORD_0"))) (and u (%floats u)))
                                :joints joints
                                :weights (let ((w (acc "WEIGHTS_0"))) (and w (%floats w)))
                                :indices (%accessor json b bin (gethash "indices" p))
                                :count (gethash "count" (%get json "accessors" (gethash "POSITION" at))))))))

(defun %prims (json b bin remap)
  (loop :for mesh :across (%get json "meshes")
        :append (%mesh-prims json b bin mesh remap)))

(defun %channel (times values width)
  (sample:channel (%floats times) (%floats values) width))

(defun %held (values width)
  (sample:channel (make-array 1 :element-type 'single-float :initial-element 0.0)
                  (%floats (coerce values 'vector)) width))

(defun %anims (json b bin index-of rests)
  (loop :for a :across (or (%get json "animations") #())
        :collect
        (let ((tracks (make-array (length rests) :initial-element nil))
              (duration 0.0))
          (dotimes (j (length rests))
            (setf (svref tracks j) (make-track)))
          (loop :for ch :across (gethash "channels" a)
                :for target := (gethash "target" ch)
                :for j := (gethash (gethash "node" target) index-of)
                :for s := (%get a "samplers" (gethash "sampler" ch))
                :when j
                  :do (let* ((path (gethash "path" target))
                             (width (if (string= path "rotation") 4 3))
                             (times (%accessor json b bin (gethash "input" s)))
                             (values (%accessor json b bin (gethash "output" s))))
                        (when (string= (gethash "interpolation" s) "CUBICSPLINE")
                          (setf values (coerce (loop :for i :from 0 :below (length times)
                                                     :append (coerce (subseq values (* (1+ (* 3 i)) width) (* (+ 2 (* 3 i)) width)) 'list))
                                               'vector)))
                        (setf duration (max duration (reduce #'max times)))
                        (let ((c (%channel times values width)) (tr (svref tracks j)))
                          (cond ((string= path "translation") (setf (track-translate tr) c))
                                ((string= path "rotation") (setf (track-rotate tr) c))
                                ((string= path "scale") (setf (track-scale tr) c))))))
          (dotimes (j (length rests))
            (destructuring-bind (tr ro sc) (svref rests j)
              (let ((k (svref tracks j)))
                (unless (track-translate k) (setf (track-translate k) (%held tr 3)))
                (unless (track-rotate k) (setf (track-rotate k) (%held ro 4)))
                (unless (track-scale k) (setf (track-scale k) (%held sc 3))))))
          (make-anim :name (gethash "name" a) :duration (max duration 1.0e-3) :tracks tracks))))

(defun read-glb (path)
  "Read a binary glTF character from PATH into a MODEL. Use the first
skin, order joints parent first and remap the mesh and animation to match.
Use JOINT-OF to find a joint after import. READ-SCENE preserves node indices."
  (let ((b (%slurp path)))
    (multiple-value-bind (json bin) (%chunks b)
      (let* ((skin (%get json "skins" 0))
             (nodes (coerce (gethash "joints" skin) 'list))
             (parent (%parent-table json))
             (order (%order nodes parent))
             (index-of (make-hash-table))
             (remap (make-array (length nodes))))
        (loop :for n :in order :for i :from 0 :do (setf (gethash n index-of) i))
        (loop :for n :in nodes :for old :from 0 :do (setf (svref remap old) (gethash n index-of)))
        (let* ((ibm (%accessor json b bin (gethash "inverseBindMatrices" skin)))
               (inverses (make-array (length nodes)))
               (rests (make-array (length nodes))))
          (loop :for n :in nodes :for old :from 0
                :do (setf (svref inverses (svref remap old)) (subseq ibm (* 16 old) (* 16 (1+ old)))))
          (loop :for n :in order :for i :from 0
                :do (setf (svref rests i) (%rest (%get json "nodes" n))))
          (make-model :joints (map 'vector (lambda (n) (%get json "nodes" n "name")) order)
                      :parents (map 'vector (lambda (n) (let ((p (%joint-parent n nodes parent)))
                                                          (if p (gethash p index-of) -1)))
                                    order)
                      :inverses inverses
                      :rests rests
                      :prims (%prims json b bin remap)
                      :anims (%anims json b bin index-of rests)))))))

(defun joint-of (model name)
  "Return the zero-based joint index for NAME in MODEL, or NIL. Case matters."
  (position name (model-joints model) :test #'string=))

(defun anim-named (model name)
  "Return the first ANIM in MODEL with the exact clip NAME, or NIL."
  (find name (model-anims model) :key #'anim-name :test #'string=))

(defstruct scene nodes meshes materials images cameras anims)
(defstruct node name parent mesh camera extras local world)
(defstruct material name colour texture emissive emissive-texture)
(setf (documentation 'scene-nodes 'function) "Vector of nodes in file order. Use NODE-NAMED for lookup."
      (documentation 'scene-meshes 'function) "Vector of primitive lists indexed by NODE-MESH. Nodes can share a mesh."
      (documentation 'scene-materials 'function) "Material vector indexed by PRIM-MATERIAL from READ-SCENE."
      (documentation 'scene-images 'function) "Vector of encoded embedded images. IMAGE-RGBA decodes a PNG by index."
      (documentation 'scene-cameras 'function) "Source camera records indexed by NODE-CAMERA."
      (documentation 'scene-anims 'function) "List of clips with one track per scene node."
      (documentation 'node-name 'function) "Source node name, or NIL if unnamed. Names need not be unique."
      (documentation 'node-parent 'function) "Index in SCENE-NODES, or NIL for a root."
      (documentation 'node-mesh 'function) "Index in SCENE-MESHES, or NIL if the node has no geometry."
      (documentation 'node-camera 'function) "Index in SCENE-CAMERAS, or NIL if no camera is attached."
      (documentation 'node-extras 'function) "Source glTF extras value, or NIL if absent."
      (documentation 'node-local 'function) "Local column-major 4 by 4 transform relative to the parent at import."
      (documentation 'node-world 'function) "Accumulated column-major 4 by 4 transform at import. Use WORLD-POINT to include translation."
      (documentation 'material-name 'function) "Source material name, or NIL if unnamed."
      (documentation 'material-colour 'function) "Base colour factor as an RGBA list. Defaults to opaque white."
      (documentation 'material-texture 'function) "Base colour image index in SCENE-IMAGES, or NIL."
      (documentation 'material-emissive 'function) "Emissive RGB factor as a list. Defaults to black."
      (documentation 'material-emissive-texture 'function) "Emissive image index in SCENE-IMAGES, or NIL.")

(defun %local (node)
  (let ((m (gethash "matrix" node))
        (out (make-array 16 :element-type 'single-float)))
    (if m
        (dotimes (i 16 out) (setf (aref out i) (float (aref m i) 1.0)))
        (destructuring-bind (tr ro sc) (%rest node)
          (let ((s (%floats (coerce (append tr ro sc) 'vector))))
            (sample:compose s out 0)
            out)))))

(defun %worlds (nodes)
  (labels ((world (i)
             (let ((n (svref nodes i)))
               (or (node-world n)
                   (setf (node-world n)
                         (if (node-parent n)
                             (let ((out (make-array 16 :element-type 'single-float)))
                               (sample:mul16 (world (node-parent n)) 0 (node-local n) 0 out 0)
                               out)
                             (node-local n)))))))
    (dotimes (i (length nodes) nodes) (world i))))

(defun %texture-image (json texture)
  (and texture (%get json "textures" (gethash "index" texture) "source")))

(defun %materials (json)
  (map 'vector
       (lambda (m)
         (let ((pbr (gethash "pbrMetallicRoughness" m)))
           (make-material
            :name (gethash "name" m)
            :colour (coerce (or (and pbr (gethash "baseColorFactor" pbr)) #(1 1 1 1)) 'list)
            :texture (%texture-image json (and pbr (gethash "baseColorTexture" pbr)))
            :emissive (coerce (or (gethash "emissiveFactor" m) #(0 0 0)) 'list)
            :emissive-texture (%texture-image json (gethash "emissiveTexture" m)))))
       (or (%get json "materials") #())))

(defun %images (json b bin)
  (map 'vector
       (lambda (image)
         (let* ((view (%get json "bufferViews" (gethash "bufferView" image)))
                (start (+ bin (or (gethash "byteOffset" view) 0))))
           (subseq b start (+ start (gethash "byteLength" view)))))
       (or (%get json "images") #())))

(defun read-scene (path)
  "Read all nodes of the binary glTF at PATH into a SCENE. Meshes,
materials, cameras and embedded images retain their source indices.
Look up a node with NODE-NAMED and index SCENE-NODES to get its transform."
  (let ((b (%slurp path)))
    (multiple-value-bind (json bin) (%chunks b)
      (let* ((raw (or (%get json "nodes") #()))
             (parent (%parent-table json))
             (index-of (make-hash-table))
             (nodes (make-array (length raw))))
        (dotimes (i (length raw))
          (let ((n (aref raw i)))
            (setf (gethash i index-of) i
                  (svref nodes i) (make-node :name (gethash "name" n)
                                             :parent (gethash i parent)
                                             :mesh (gethash "mesh" n)
                                             :camera (gethash "camera" n)
                                             :extras (gethash "extras" n)
                                             :local (%local n)))))
        (%worlds nodes)
        (make-scene :nodes nodes
                    :meshes (map 'vector (lambda (m) (%mesh-prims json b bin m nil))
                                 (or (%get json "meshes") #()))
                    :materials (%materials json)
                    :images (%images json b bin)
                    :cameras (or (%get json "cameras") #())
                    :anims (%anims json b bin index-of
                                   (map 'vector (lambda (n) (%rest n)) raw)))))))

(defun node-named (scene name)
  "Return the first node index with the exact NAME in SCENE, or NIL."
  (position name (scene-nodes scene) :key #'node-name :test #'equal))

(defun image-rgba (scene index)
  "Decode embedded PNG image INDEX in SCENE. Return RGBA bytes, width and height as three values."
  (png:png-octets-of (svref (scene-images scene) index)))

(defun world-point (m x y z)
  "Transform a point by column-major matrix M, including translation. Return world X, Y and Z as three values."
  (values (+ (* (aref m 0) x) (* (aref m 4) y) (* (aref m 8) z) (aref m 12))
          (+ (* (aref m 1) x) (* (aref m 5) y) (* (aref m 9) z) (aref m 13))
          (+ (* (aref m 2) x) (* (aref m 6) y) (* (aref m 10) z) (aref m 14))))

(defun world-direction (m x y z)
  "Apply M without translation and normalize. Return X, Y and Z as three values, falling back to positive Y for zero length."
  (let* ((wx (+ (* (aref m 0) x) (* (aref m 4) y) (* (aref m 8) z)))
         (wy (+ (* (aref m 1) x) (* (aref m 5) y) (* (aref m 9) z)))
         (wz (+ (* (aref m 2) x) (* (aref m 6) y) (* (aref m 10) z)))
         (len (sqrt (+ (* wx wx) (* wy wy) (* wz wz)))))
    (if (> len 0) (values (/ wx len) (/ wy len) (/ wz len)) (values 0.0 1.0 0.0))))
