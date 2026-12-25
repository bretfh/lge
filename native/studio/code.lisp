(in-package #:lisp-graphics/studio/native)

(defclass lisp-page (design-page) ((jump :initform nil :accessor page-jump)))

(defmethod page-title ((page lisp-page)) "Lisp")
(defmethod hint ((page lisp-page)) "Ctrl+S saves and compiles what changed   •   Ctrl+F finds   •   Run loads the system")

(defun show-source (designer path &optional (at 0))
  (show-page designer 'lisp-page)
  (setf (designer-file designer) path (page-jump (designer-page designer)) at))

(defun show-line (designer path line)
  (let ((buffer (ed:make-buffer (or (file-text designer path) ""))))
    (show-source designer path (ed:line-start buffer (max 0 (min (1- (or line 1)) (1- (ed:line-count buffer))))))))

(defmethod middle ((page lisp-page))
  (let* ((designer (page-designer page)) (path (designer-file designer)))
    (if (null path) (window-prompt designer)
        (let* ((text (or (file-text designer path) ""))
               (code (open-code (a:app-value (page-app page)) (list designer path) text
                                (lambda (new old) (write-file designer path new old)))))
          (when (page-jump page)
            (let ((at (min (shiftf (page-jump page) nil) (length text))))
              (ed:select-range (code-page-buffer code) at at)
              (setf (code-page-top code) (max 0 (- (ed:line-index (code-page-buffer code) at) 4)))
              (reveal-caret code)))
          (editor-view code)))))

(defun selected-file (designer)
  (let ((system (find (designer-system designer) (designer-systems designer) :key #'studio:system-name :test #'equal)))
    (when system
      (find (designer-file designer) (studio:system-files system) :key #'studio:source-file-path :test #'uiop:pathname-equal))))

(defmethod rail ((page lisp-page))
  (let* ((designer (page-designer page)) (project (designer-project designer)))
    (if (null project) (list (db-heading "NO PROJECT"))
        (handler-case (append (system-fields designer) (window-list designer))
          (error (e) (cons (db-heading "CANNOT READ THE .ASD") (lines-of (princ-to-string e))))))))

(defun system-fields (designer)
  (let* ((project (designer-project designer)) (systems (designer-systems designer)) (root (studio:project-directory project))
         (system (find (designer-system designer) systems :key #'studio:system-name :test #'equal)) (chosen (selected-file designer)))
    (append
     (list (db-heading (if (cdr systems) (studio:system-name system) "FILES")))
     (loop for path in (cons (studio:project-file project)
                             (remove-duplicates (mapcar #'studio:source-file-path (studio:system-files system))
                                                :test #'uiop:pathname-equal :from-end t))
           for i from 0
           collect (db-button (title "file-~D" i) (enough-namestring path root) :file path
                              (if (uiop:pathname-equal path (designer-file designer)) :selected :item)
                              :grow (not (uiop:file-exists-p path))))
     (list (db-field "new-file" "New file" :project "" 'studio:add-file) (db-field "new-window" "New window" :project "" 'window))
     (when chosen
       (list (db-field "rename" "Rename" :project (studio:source-file-name chosen) 'studio:rename-file)
             (db-button "remove-file" (title "Remove ~A" (studio:source-file-name chosen)) :remove (studio:source-file-name chosen))))
     (list (db-heading "USES"))
     (loop for name in (studio:system-depends-on system) for i from 0
           collect (db-row (a:caption name :w :grow :style :small) (db-button (title "unuse-~D" i) "×" :unuse name :quiet 30)))
     (list (db-field "use" "Add" :project "" 'studio:add-dependency)
           (db-heading "ENTRY POINT")
           (db-field "entry" "Start" :project (or (studio:system-entry-point system) "") 'studio:set-entry-point)
           (db-field "add-system" "New system" :project "" 'studio:add-system))
     (when (cdr systems)
       (cons (db-heading "SYSTEMS")
             (loop for s in systems for i from 0 for name = (studio:system-name s)
                   collect (db-button (title "system-~D" i) name :system name (if (eq s system) :selected :item))))))))

(defgeneric propose (kind designer text)
  (:method (kind designer text)
    (make-instance kind :project (designer-project designer) :system (designer-system designer) :name text))
  (:method ((kind (eql 'window)) designer text)
    (make-instance 'studio:add-file :project (designer-project designer) :system (designer-system designer)
                                    :name text :template :window))
  (:method ((kind (eql 'studio:add-system)) designer text)
    (make-instance kind :project (designer-project designer) :name text :template :window))
  (:method ((kind (eql 'studio:set-entry-point)) designer text)
    (make-instance kind :project (designer-project designer) :system (designer-system designer) :function text))
  (:method ((kind (eql 'studio:rename-file)) designer text)
    (make-instance kind :project (designer-project designer) :system (designer-system designer)
                        :name (studio:source-file-name (selected-file designer)) :new text)))

(defmethod perform ((designer designer) (verb (eql :project)) edit)
  (destructuring-bind (kind text) edit
    (unless (equal "" text) (change-panel (core:context designer) (propose kind designer text)))))
(defmethod perform ((designer designer) (verb (eql :remove)) name)
  (change-panel (core:context designer) (propose 'studio:remove-file designer name)))
(defmethod perform ((designer designer) (verb (eql :unuse)) name)
  (change-panel (core:context designer) (propose 'studio:remove-dependency designer name)))
(defmethod perform ((designer designer) (verb (eql :system)) name) (setf (designer-system designer) name))

(defun change-lines (before after)
  (let* ((old (uiop:split-string (or before "") :separator '(#\Newline)))
         (new (uiop:split-string (or after "") :separator '(#\Newline)))
         (head (or (mismatch old new :test #'equal) (length old)))
         (tail (min (- (length old) head) (- (length new) head)
                    (- (length old) (or (mismatch old new :test #'equal :from-end t) 0)))))
    (append (loop for line in (subseq old head (- (length old) tail)) collect (cons "-" line))
            (loop for line in (subseq new head (- (length new) tail)) collect (cons "+" line)))))

(defun change-captions (before after)
  (loop for (sign . line) in (change-lines before after)
        collect (a:caption (title "~A ~A" sign line) :style :code :w :grow :fg (if (equal sign "+") :accent :warn))))

(defun change-panel (app change)
  (a:dialog app "change"
            (lambda (a)
              (declare (ignore a))
              (a:column
               (list (a:caption (studio:change-label change) :style :heading :h 34)
                     (a:scroll "change-lines"
                               (loop for (path before after) in (studio:change-files change)
                                     append (cons (a:caption (title "~A~A" (file-namestring path)
                                                                    (cond ((null before) "   new") ((null after) "   removed") (t "")))
                                                             :fg :accent :w :grow)
                                                  (when (and before after) (change-captions before after))))
                               24)
                     (a:row (list (a:gap) (a:button "keep" "Cancel" '(:panel :cancel) :w 96)
                                  (a:button "confirm" "Apply" '(:design :apply) :arg change :w 96 :style :primary))
                            :h 36 :gap 8))
               :w :grow :h :grow :pad 18 :gap 10 :bg :bar))
            640 330))

;;; Review

(defclass review-page (design-page)
  ((proposal :initform nil :accessor page-proposal)
   (base :initform nil :accessor proposal-base)))

(defmethod page-title ((page review-page)) "Review")
(defmethod hint ((page review-page)) "Accepting is one change, so Undo takes it back.")

(defun proposal-path (designer) (merge-pathnames "proposal.lisp" (studio:window-path (designer-window designer))))

(defmethod rail ((page review-page))
  (list* (db-heading "REVIEW") (db-button "stage" "Inspect proposal" :stage)
         (db-button "accept" "Accept" :accept nil :primary :grow (null (page-proposal page)))
         (db-button "dismiss" "Dismiss" :dismiss)
         (window-list (page-designer page))))

(defmethod middle ((page review-page))
  (let ((designer (page-designer page)))
    (cond ((null (page-design page)) (window-prompt designer))
          ((page-proposal page)
           (a:column (list (db-heading "PROPOSED CHANGES")
                           (a:scroll "review-lines" (or (change-captions (proposal-base page) (page-proposal page))
                                                        (list (a:caption "No difference."))) 24))
                     :w :grow :h :grow :bg :panel :pad 10 :gap 4))
          (t (message-pane (db-heading "COMPARE A TEAMMATE'S WINDOW")
                           (a:caption (title "Place their ~A at ~A." (file-namestring (studio:window-path (designer-window designer)))
                                             (proposal-path designer)) :w :grow))))))

(defmethod perform ((page review-page) (verb (eql :stage)) arg)
  (declare (ignore arg))
  (let* ((designer (page-designer page)) (text (or (disk-text (proposal-path designer)) (error "There is no proposal.lisp beside this window"))))
    (b:read-design text (studio:window-class (designer-window designer)))
    (setf (page-proposal page) text (proposal-base page) (window-text designer))))
(defmethod perform ((page review-page) (verb (eql :dismiss)) arg) (declare (ignore arg)) (setf (page-proposal page) nil))
(defmethod perform ((page review-page) (verb (eql :accept)) arg)
  (declare (ignore arg))
  (unless (equal (proposal-base page) (window-text (page-designer page))) (error "This window changed. Inspect the proposal again."))
  (edit-window (page-designer page) (shiftf (page-proposal page) nil)))
