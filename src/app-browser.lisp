(defpackage #:lisp-graphics/app-browser
  (:use #:cl)
  (:local-nicknames (#:app #:lisp-graphics/app) (#:rt #:lisp-graphics/app/runtime)
                    (#:core #:lisp-graphics/core) (#:ui #:lisp-graphics/ui/runtime)
                    (#:draw #:lisp-graphics/ui/draw) (#:r #:lisp-graphics/render)
                    (#:font #:lisp-graphics/gl/font) (#:pose #:lisp-graphics/wire/pose)
                    (#:tex #:lisp-graphics/gl/texture)
                    (#:skin #:lisp-graphics/gl/skin) (#:audio #:lisp-graphics/audio)
                    (#:sound #:lisp-graphics/audio/sound) (#:mix #:lisp-graphics/audio/mix)
                    (#:media #:lisp-graphics/wire/sound) (#:view #:lisp-graphics/wire/view)
                    (#:wire #:lisp-graphics/wire/scene) (#:asset #:lisp-graphics/serve/asset)
                    (#:sock #:lisp-graphics/serve/socket) (#:bt #:bordeaux-threads)
                    (#:build #:lisp-graphics/build/client) (#:u #:lisp-graphics/wire/uniforms)))
(in-package #:lisp-graphics/app-browser)

(defun prepare-controls (host)
  "Use the existing widget layout, atlas and text rows for a browser UI root."
  (font:built-in)
  (draw:declare-ui)
  (r:target "screen" :width (app:width host) :height (app:height host))
  (dolist (text '(nil t))
    (let ((name (if text "ui-text" "ui-panel")))
      (r:program name :uniforms (if text '("u_resolution" "u_font") '("u_resolution"))
        :vertex (format nil "layout(location=0) in vec2 corner;
layout(location=1) in vec4 rect;
~A
uniform vec2 u_resolution;
out vec4 color;
void main(){
  vec2 xy=(rect.xy+corner*rect.zw)/u_resolution;
  gl_Position=vec4(xy*vec2(2.,-2.)+vec2(-1.,1.),0.,1.);
  color=tint; ~A
}"
                        (if text "layout(location=2) in vec4 uv; layout(location=3) in vec4 tint; out vec2 st;"
                            "layout(location=2) in vec4 tint;")
                        (if text "st=mix(uv.xy,uv.zw,corner);" ""))
        :fragment (if text
                      "in vec4 color; in vec2 st; uniform sampler2D u_font; out vec4 frag;
void main(){frag=vec4(color.rgb,color.a*texture(u_font,st).r);}"
                      "in vec4 color; out vec4 frag; void main(){frag=color;}"))
      (r:pass name :target "screen" :program name :priority (if text 2 1)
              :depth-write nil :blend :alpha :clear (unless text '(.063 .078 .114 1))
              :clear-mask (unless text '(:colour))
              :textures (when text (list (cons font:+built-in-texture+ "u_font"))))))
  (setf (ui:app-backend host) (draw:make-atlas-backend :font (font:named font:+built-in+))))

(defstruct viewer id local keys emitters assets images rigs)
(defun viewer-controls (viewer) (rt:controls (viewer-local viewer)))
(defun make-controls (host)
  "Keep focus, overlays, composition and scrolling local to one viewer."
  (when (typep host 'ui:application)
    (ui:make-app :scene (app:root host) :width (app:width host) :height (app:height host)
                 :theme (ui:app-theme host)
                 :backend (draw:make-atlas-backend :font (font:named font:+built-in+)))))

(defun control-frames (controls &optional viewer)
  (when controls
    (let ((rt:*viewer* viewer))
      (core:render (ui:app-scene controls) controls))
    (loop for frame in (draw:frames-of (draw:atlas-backend-batch (ui:app-backend controls)))
          for key = (concatenate 'string "controls/" (gethash "pass" frame))
          do (setf (gethash "drawId" frame) key)
          collect (cons key frame))))

(defstruct driver
  (lock (bt:make-lock "browser input")) queue viewers joins thread stopping mix
  (root build:*root*) (join sock:*on-join*) (leave sock:*on-leave*)
  (act (lisp-graphics/data:at (sock:handlers) "act")) (changed t) failure)
(defun enqueue (driver id event)
  (bt:with-lock-held ((driver-lock driver))
    (push (cons id event) (driver-queue driver))))
(defun input (frame)
  (let ((name (wire:act-name frame)) (down (wire:act-down frame))
        (x (wire:act-x frame)) (y (wire:act-y frame)))
    (when (stringp name)
      (cond ((and (equal name "size") (realp x) (realp y)
                  (<= 1 x 32768) (<= 1 y 32768)) (list :resize (round x) (round y)))
            ((equal name "unlock") '(:blur))
            ((member name '("text" "composition") :test #'equal)
             (let ((text (wire:act-action frame)))
               (when (and (stringp text) (< (length text) 65536))
                 (list (if (equal name "text") :text :composition) text))))
            ((and (equal name "pointer") (realp x) (realp y))
             (list (if down :down :up) x y
                   (cond ((equal (wire:act-action frame) "right") 3)
                         ((equal (wire:act-action frame) "middle") 2) (t 1))))
            ((and (equal name "scroll") (realp x) (realp y) (member (wire:act-seq frame) '(-1 1)))
             (list :wheel x y (wire:act-seq frame)))
            ((and (equal name "hover") (realp x) (realp y)) (list :move x y))
            (t (let ((code (app:key-code name)))
                 (when code (list (if down :key :key-up) code 0))))))))
(defun drain (host d)
  (let ((queue (bt:with-lock-held ((driver-lock d)) (nreverse (shiftf (driver-queue d) nil))))
        (events nil))
    (loop for (id . event) in queue
          for viewer = (find id (driver-viewers d) :key #'viewer-id :test #'equal) do
      (cond ((eq event :join)
             (unless viewer
               (push id (driver-joins d))
               (let ((local (rt:new-viewer host (app:width host) (app:height host) (make-controls host))))
                 (push (rt:viewer-change local :join) events)
                 (push (make-viewer :id id :local local) (driver-viewers d)))))
            (viewer
             (let ((leave (eq event :leave)))
               (push (if leave (rt:viewer-change (viewer-local viewer) :leave)
                         (rt:from-viewer (viewer-local viewer) event))
                     events)
               (when leave
                 (setf (driver-viewers d) (delete viewer (driver-viewers d))
                       (driver-joins d) (remove id (driver-joins d) :test #'equal)))))))
    (nreverse events)))

(defun encode (node item)
  (typecase item
    (audio::emitter
     (let ((id (audio::emitter-id item)))
       (destructuring-bind (&optional x y z) (coerce (audio:cue-position item) 'list)
         (cons (media:emit-key id)
               (media:emit :id id :name (audio:cue-name item) :clip (audio:cue-clip item)
                           :offset (audio::emitter-offset item) :x x :y y :z z
                           :gain (audio:cue-gain item) :ref (audio::emitter-ref item)
                           :rolloff (audio::emitter-rolloff item))))))
    (r::camera
     (cons view:+view-key+ (view:view :projection (r::camera-projection item)
                                     :camera (r::camera-view item) :eye (r::camera-eye item))))
    (r::pose
     (let* ((name (r::joint-skeleton item)) (count (r::joint-count item)))
       (cons (concatenate 'string "pose/" name)
             (pose:pose :skeleton name :clip "source" :joints count
                        :palette (r::packed-palette item)))))
    (r:draw
     (let ((frame (view:draws :pass (r:draw-pass item) :mesh (r:draw-mesh item)
                              :layout (r:draw-layout item) :instances (r:draw-instances item)
                              :data (r:draw-data item)))
           (key (format nil "draw/~D/~A" node (r:draw-name item))))
       (setf (gethash "drawId" frame) key)
       (cons key frame)))))
(defun encode-output (output)
  (loop for (node . item) in output
        if (r::parameters-p item)
          append (let ((passes (list (r::parameters-pass item))))
                   (multiple-value-bind (values rows)
                       (lisp-graphics/gl/uniform:packed-frames
                        passes (r::parameters-uniforms item) (r::parameters-floats item)
                        (r::parameters-ints item) (r::parameters-rates item))
                     (list (cons (u:rows-key passes) rows) (cons (u:uniforms-key passes) values))))
        else unless (typep item 'tex:texture) collect (encode node item)))

(defun send-images (viewer output refresh)
  "Send changed overrides only. Never publish private pixels in the shared asset store."
  (let ((images (loop for (node . item) in output when (typep item 'tex:texture) collect item))
        (old (viewer-images viewer)))
    (flet ((publish (image)
             (sock:send-to (viewer-id viewer) (tex:payload image)
                           :key (lisp-graphics/wire/texture:texture-key (tex:name image)))))
      (unless refresh
        (dolist (image old)
          (unless (find (tex:name image) images :test #'equal :key #'tex:name)
            (let ((base (tex:named (tex:name image)))) (when base (publish base))))))
      (let ((lisp-graphics/gl/bulk:*ship* nil))
        (dolist (image images)
          (when (or refresh (not (member image old))) (publish image)))))
    (setf (viewer-images viewer) images)))

(defun send-declarations (viewer declarations)
  "Retire omitted resources under their original keys so re-adding identical bytes works."
  (let ((id (viewer-id viewer))
        (assets (loop for (key . frame) in declarations
                      when (member (gethash "type" frame) '("mesh" "texture") :test #'equal)
                        collect key)))
    (dolist (key (set-difference (viewer-assets viewer) assets :test #'equal))
      (sock:send-to id (if (uiop:string-prefix-p "mesh/" key)
                           (lisp-graphics/gl/mesh:unmesh-frame (subseq key 5))
                           (lisp-graphics/gl/texture:untexture-frame (subseq key 8)))
                    :key key))
    (setf (viewer-assets viewer) assets)
    (dolist (pair declarations) (sock:send-to id (cdr pair) :key (car pair)))))

(defun send-scene (host viewer declarations frames output)
  (let* ((id (viewer-id viewer)) (controls (viewer-controls viewer)) (local (viewer-local viewer))
         (keys (loop for (key . frame) in frames when (gethash "drawId" frame) collect key))
         (emitters (loop for (node . item) in output when (audio::emitter-p item)
                         collect (audio::emitter-id item)))
         (removed (set-difference (viewer-keys viewer) keys :test #'equal)))
    (dolist (name (set-difference (viewer-emitters viewer) emitters :test #'equal))
      (sock:send-to id (media:emit :id name :stop t) :key (media:emit-key name)))
    (setf (viewer-keys viewer) keys (viewer-emitters viewer) emitters)
    (when declarations
      (send-declarations viewer declarations)
      (sock:send-to id (view:grab :lock nil)))
    (send-images viewer output declarations)
    (setf (viewer-rigs viewer)
          (loop for (node . item) in output when (r::pose-p item) collect
            (let* ((name (r::joint-skeleton item)) (rig (skin:skeleton-named name))
                   (revision (or rig (r::joint-count item))))
              (unless (eql revision (cdr (assoc name (viewer-rigs viewer) :test #'equal)))
                (sock:send-to id (if rig (skin:skeleton-frame rig)
                                     (pose:skeleton :name name :joints revision))
                              :key (concatenate 'string "skeleton/" name)))
              (cons name revision))))
    (dolist (key removed)
      (let ((frame (view:draws :pass "" :mesh "" :instances 0)))
        (setf (gethash "drawId" frame) key (gethash "removed" frame) t)
        (sock:send-to id frame :key key)))
    (dolist (pair frames)
      (sock:send-to id (cdr pair) :key (car pair)
                    :force (and declarations (uiop:string-prefix-p "emit:" (car pair)))))
    (when controls
      (let ((frame (lisp-graphics/wire/frame:new-frame "editing")))
        (setf (gethash "active" frame) (eq :field (ui:role (ui:target controls (ui:app-focus controls)))))
        (sock:send-to id frame :key "editing")))
    (dolist (cue (rt:viewer-events host local))
      (when (and (typep cue 'audio:cue) (audio::available-p cue))
        (destructuring-bind (&optional x y z) (coerce (audio:cue-position cue) 'list)
          (sock:send-to id (sound:play-frame (audio:cue-name cue) :gain (audio:cue-gain cue)
                                              :source (audio:cue-source cue) :clip (audio:cue-clip cue)
                                              :x x :y y :z z)))))))

(defmethod rt:present ((backend (eql :browser)) host)
  "Bound each viewer's combined cache of declarations, draws and poses during presentation."
  (let ((d (rt:driver host))
        (lisp-graphics/serve/echo:*bound* (max 1024 lisp-graphics/serve/echo:*bound*)))
    (when (driver-viewers d)
      (let* ((levels (cons (mix:master) (mix:levels)))
             (changed (unless (equal levels (driver-mix d)) (mix:frames)))
             (shared nil)
             (declarations (when (or (driver-changed d) (driver-joins d))
                            (lisp-graphics/game/declare:declarations :screens nil))))
        (dolist (viewer (driver-viewers d))
          (let* ((id (viewer-id viewer)) (controls (viewer-controls viewer))
                 (local (viewer-local viewer))
                 (output (remove-if (lambda (row)
                                      (let ((item (cdr row)))
                                        (and (audio::emitter-p item) (not (audio::available-p item)))))
                                    (r::output-for host local)))
                 (frames (append (control-frames controls local)
                                 (if (rt:private-output local) (encode-output output)
                                     (or shared (setf shared (encode-output output)))))))
            (send-scene host viewer (when (or (driver-changed d) (member id (driver-joins d) :test #'equal))
                                      declarations)
                        (append changed frames) output)))
        (setf (driver-mix d) levels (driver-joins d) nil (driver-changed d) nil)))))

(defun pump (host d)
  (handler-case
      (loop with last = (rt:now host)
            until (driver-stopping d)
            for now = (rt:now host)
            for interval = (app:with-session (host) (core:wait-time (app:root host)))
            for due = (and interval (>= (- now last) interval))
            for events = (app:with-session (host) (drain host d))
            do (when (or events due (rt:pending-p host) (driver-joins d) (and (driver-changed d) (driver-viewers d)))
                 (app:drive host :events events :seconds (and due (- now last))))
               (when (or due (null interval)) (setf last now))
               (sleep (if (and interval (not due))
                          (min 1/60 (max 1/1000 (- interval (- now last))))
                          (min 1/60 (max 1/1000 (or interval 1/60))))))
    (error (cause)
      (setf (driver-failure d) cause)
      (warn "Browser application paused at tick ~D. ~A" (app:tick host) cause))))

(defmethod rt:start ((backend (eql :browser)) host options)
  (when sock:*server* (error "A browser server is already running in this image"))
  (let ((d (setf (rt:driver host) (make-driver))))
    (lisp-graphics/browser-scene:ensure-client)
    (when (typep host 'ui:application) (prepare-controls host))
    (app:drive host)
    (lisp-graphics/gl/registry:watch "portable-application"
      (lambda (kind name) (declare (ignore kind name)) (setf (driver-changed d) t)))
    (setf sock:*on-join* (lambda (id) (enqueue d id :join))
          sock:*on-leave* (lambda (id) (enqueue d id :leave)))
    (sock:on "act" (lambda (id frame)
                     (let ((event (input frame))) (when event (enqueue d id event)))))
    (asset:serve)
    (sock:start :port (getf options :port 8391) :address "127.0.0.1")))

(defmethod rt:activate ((backend (eql :browser)) host)
  (let ((d (rt:driver host)))
    (setf (driver-thread d) (bt:make-thread (lambda () (pump host d)) :name "Lisp Graphics presentation"))))

(defmethod rt:quiesce ((backend (eql :browser)) host)
  (let ((d (rt:driver host)))
    (when d
      (setf (driver-stopping d) t)
      (when (and (driver-thread d) (not (eq (bt:current-thread) (driver-thread d))))
        (bt:join-thread (driver-thread d))))))
(defmethod rt:close-host ((backend (eql :browser)) host)
  (let ((d (rt:driver host)))
    (when d
      (unwind-protect (sock:stop)
        (asset:unserve)
        (if (driver-act d) (sock:on "act" (driver-act d)) (sock:forget "act"))
        (setf sock:*on-join* (driver-join d) sock:*on-leave* (driver-leave d)
              build:*root* (driver-root d))))))
