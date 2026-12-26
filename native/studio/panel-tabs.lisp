(in-package #:lisp-graphics/studio/native)

(defclass panel-tab (dock-tab) ((panel :initarg :panel :reader tab-panel)))
(defmethod tab-title ((tab panel-tab)) (studio:panel-title (tab-panel tab)))
(defmethod tab-rows ((tab panel-tab) designer) (declare (ignore designer)) nil)
(defmethod tab-view ((tab panel-tab) designer) (list (ui:embed (panel-component designer (tab-panel tab)))))

(defun panel-component (designer panel)
  (or (cdr (assoc panel (designer-panels designer)))
      (let ((component (funcall (studio:panel-factory panel))))
        (core:attach designer component)
        (push (cons panel component) (designer-panels designer))
        component)))
(defun shown-panels (designer dock)
  (studio:panels dock (if (designer-project designer) (studio:selection (designer-project designer)) (first (current-choice designer)))))
(defun panel-views (designer dock)
  (loop for panel in (shown-panels designer dock)
        collect (db-heading (string-upcase (studio:panel-title panel)))
        collect (ui:embed (panel-component designer panel) :h 220)))
(defgeneric with-panels (items views)
  (:method ((items list) views) (append items views))
  (:method (items views) (if views (ui:column (list items (ui:column views :width :grow :gap 4)) :width :grow :height :grow :gap 6) items)))

(defmethod designer-tabs :around ((designer designer))
  (append (call-next-method)
          (loop for panel in (shown-panels designer :bottom)
                collect (or (find panel (designer-panel-tabs designer) :key #'tab-panel)
                            (first (push (make-instance 'panel-tab :panel panel) (designer-panel-tabs designer)))))))
(defmethod designer-tab :around ((designer designer))
  (let ((tab (call-next-method)) (tabs (designer-tabs designer))) (if (member tab tabs) tab (first tabs))))

(defun scene-designer (desk dock)
  (when (studio:panels dock (scene-reference)) (designer desk)))
(defun scene-panels (desk dock)
  "The registered panels beside the scene at DOCK."
  (let* ((designer (scene-designer desk dock)) (views (when designer (panel-views designer dock))))
    (when views
      (ui:box views :id (title "scene-panels-~(~A~)" dock) :width :grow :height (min 300 (* 130 (length views)))
                          :style '(:overflow "scroll" :gap "4px" :flex-direction "column")))))
(defun with-scene-dock (view desk)
  "VIEW with the panels registered for the bottom under it."
  (let* ((designer (scene-designer desk :bottom)) (panels (when designer (shown-panels designer :bottom))))
    (if (null panels) view
        (ui:dock "scene-dock" view
                 (loop for panel in panels
                       collect (let ((panel panel)) (list (string-downcase (studio:panel-title panel)) (studio:panel-title panel) (lambda () (ui:column (list (ui:embed (panel-component designer panel))) :class "panel" :padding 6 :width :grow :height :grow)))))
                 :size 180 :minimum 72))))
