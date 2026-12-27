(in-package #:lisp-graphics/studio/native)

(defclass particles-editor (resource-editor)
  ((seconds :initform 2d0 :accessor emitter-time)
   (running :initform t :accessor emitter-running)
   (horizon :initform 10 :accessor emitter-horizon)
   (location :initform nil :accessor emitter-location)
   (light :initform nil :accessor emitter-light))
  (:documentation "An emitter at any point in its run. Time and preview placement stay in the editor."))

(defmethod starts ((kind (eql :particles)))
  (mapcar #'string-capitalize (canvas:particle-presets)))
(defmethod start-form ((kind (eql :particles)) start)
  (let ((preset (find start (canvas:particle-presets) :test #'string-equal)))
    (unless preset (error "No particle preset ~S" start))
    (canvas:particles-form (canvas:make-particles :preset preset))))
(defmethod read-contents ((editor particles-editor) file) (canvas:read-particles file))
(defmethod contents-form ((editor particles-editor) source) (canvas:particles-form source))

(defun preview-particles (source seconds light location)
  (multiple-value-bind (w h) (ui:drawing-size)
    (let* ((preset (getf (canvas:particles-form source) :preset))
           (x (* w (if location (car location) .5)))
           (y (* h (if location (cdr location) (case preset (:rain 0) (:sparks .68) (t .8)))))
           (scale (min (/ w 820) (/ h 510))))
      (canvas:with-clip (0 0 w h)
        (canvas:box 0 0 w h (if light #xe4e9ef #x111722))
        (canvas:particles source x y seconds scale)))))

(defun particles-picture (resource)
  (let ((source (resource:value (resource:name resource))))
    (ui:surface (lambda () (preview-particles source 2 nil nil)) :width :grow :height :grow
                :accessible-name "Particle preview")))

(defmethod core:advance ((editor particles-editor) seconds)
  (when (emitter-running editor)
    (incf (emitter-time editor) seconds)
    (when (> (emitter-time editor) (emitter-horizon editor))
      (setf (emitter-horizon editor) (* 10 (ceiling (emitter-time editor) 10))))
    (core:invalidate editor)))

(defmethod tools-view ((editor particles-editor))
  (ui:row
   (list (ui:button (if (emitter-running editor) "Pause" "Play") :id "particles-play" :on-activate :particle-control :value :play
                    :style :primary :width 74)
         (ui:button "Restart" :id "particles-restart" :on-activate :particle-control :value :restart :width 76)
         (ui:button "Center" :id "particles-center" :on-activate :particle-control :value :center :width 70)
         (ui:button (if (emitter-light editor) "Dark" "Light") :id "particles-background" :on-activate :particle-control
                    :value :background :width 70))
   :height 34 :gap 6))

(defmethod page-view ((editor particles-editor))
  (let ((source (contents editor)))
    (ui:column
     (list (ui:surface (lambda () (preview-particles source (emitter-time editor)
                                                        (emitter-light editor) (emitter-location editor)))
                       :id "particles-view" :accessible-name "Drag to move the emitter in the preview"
                       :on-pointer :particle-position :width :grow :height :grow)
           (db-row (studio-text (title "~,2F s" (emitter-time editor)) "body" 88)
                   (ui:slider :id "particles-time" :value (/ (emitter-time editor) (emitter-horizon editor))
                              :on-change :particle-seek :width :grow)
                   (studio-text "Drag the emitter to move it" "body subtle" 194)))
     :height :grow :width :grow :gap 6)))

(defun emitter-setting (key options defaults)
  (destructuring-bind (name label lo hi step unit) (assoc key (canvas:particle-fields))
    (db-row (studio-text label "body subtle" 84)
            (ui:number-field (getf options name) :id (title "particles-~(~A~)" name) :subject name
                             :on-change :particle-setting :default (getf defaults name) :step step :low lo :high hi
                             :unit unit :width :grow))))

(defmethod parts-view ((editor particles-editor))
  (let* ((options (canvas:particles-form (contents editor))) (preset (getf options :preset))
         (defaults (canvas:particles-form (canvas:make-particles :preset preset))))
    (flet ((setting (key) (emitter-setting key options defaults))
           (color (key label)
             (ui:property-row (title "particles-~(~A~)" key) (list :name key :label label :type '(:color))
                              (title "#~6,'0X" (getf options key)) :on-change :particle-setting :subject key :label-width 84)))
      (studio-scroll
       "particle-settings"
       (append
        (list (studio-section "Preset"))
        (loop for (first second) on (starts :particles) by #'cddr
              collect (apply #'db-row
                             (loop for name in (remove nil (list first second))
                                   collect (ui:button name :id (title "particles-~(~A~)" name) :on-activate :particle-preset
                                                      :value name :width :grow :style (if (string-equal preset name) :selected :button)))))
        (list (studio-section "Emission") (setting :rate) (setting :life) (setting :width) (setting :seed)
              (studio-section "Motion") (setting :speed) (setting :angle) (setting :spread) (setting :wind) (setting :gravity)
              (studio-section "Appearance") (setting :size) (color :start "Start") (color :end "End")))))))

(defmethod ui:handle-action ((editor particles-editor) (verb (eql :particle-control)) event)
  (ecase (ui:event-value event)
    (:play (setf (emitter-running editor) (not (emitter-running editor))))
    (:restart (setf (emitter-horizon editor) 10 (emitter-time editor) 0d0 (emitter-running editor) t))
    (:center (setf (emitter-location editor) nil))
    (:background (setf (emitter-light editor) (not (emitter-light editor))))))

(defmethod ui:handle-action ((editor particles-editor) (verb (eql :particle-position)) event)
  (destructuring-bind (kind x y &rest ignored) (ui:event-value event)
    (declare (ignore ignored))
    (when (member kind '(:down :move :up))
      (destructuring-bind (l top w h) (ui:bounds editor "particles-view")
        (declare (ignore l top))
        (setf (emitter-location editor) (cons (max 0 (min 1 (/ x w))) (max 0 (min 1 (/ y h)))))))))

(defmethod ui:handle-action ((editor particles-editor) (verb (eql :particle-seek)) event)
  (setf (emitter-running editor) nil (emitter-time editor) (* (emitter-horizon editor) (ui:event-value event))))

(defun set-emitter (editor form)
  (setf (editor-shown editor) (apply #'canvas:make-particles form))
  (keep-contents editor))

(defmethod ui:handle-action ((editor particles-editor) (verb (eql :particle-preset)) event)
  (set-emitter editor (start-form :particles (ui:event-value event)))
  (setf (emitter-location editor) nil))

(defmethod ui:handle-action ((editor particles-editor) (verb (eql :particle-setting)) event)
  (let* ((options (canvas:particles-form (contents editor))) (key (ui:event-subject event)) (value (ui:event-value event)))
    (setf (getf options key)
          (if (member key '(:start :end))
              (progn
                (unless (and (= 7 (length value)) (char= #\# (char value 0))
                             (every (lambda (c) (digit-char-p c 16)) (subseq value 1)))
                  (error "Use a six-digit color such as #FF9741"))
                (parse-integer value :start 1 :radix 16))
              (num value)))
    (set-emitter editor options)))
