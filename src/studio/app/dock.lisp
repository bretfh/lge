(in-package #:lisp-graphics/studio/app)

(defclass dock-tab () ())

(defgeneric tab-title (tab))
(defgeneric tab-prompt (tab designer) (:method ((tab dock-tab) designer) (declare (ignore designer)) nil))
(defgeneric tab-rows (tab designer))
(defgeneric enter (tab designer text))
(defgeneric advance-tab (tab designer seconds) (:method ((tab dock-tab) designer seconds) (declare (ignore designer seconds)) nil))

(defun tab-key (tab) (string-downcase (tab-title tab)))
(defun tab-of (designer class) (find-if (lambda (tab) (typep tab class)) (designer-tabs designer)))

(defun tab-prompt-row (tab designer)
  (let ((prompt (tab-prompt tab designer)))
    (when prompt
      (list (ui:row (list (ui:label prompt :height 34 :style :small) (ui:text-field "" :id "design-repl" :on-commit :enter :width :grow)) :height 34 :width :grow)))))
(defgeneric tab-view (tab designer)
  (:method (tab designer)
    (append (tab-prompt-row tab designer)
            (list (rows (title "design-dock-~A" (tab-key tab)) (tab-rows tab designer) 26)))))

(defun show-end (designer tab)
  (ui:scroll-to designer (title "design-dock-~(~A~)" (tab-title tab)) :end))

(defmethod perform ((designer designer) (verb (eql :tab)) key)
  (setf (drawer-open-p designer) t (designer-tab designer) (find key (designer-tabs designer) :key #'tab-key :test #'equal)))
(defmethod perform ((designer designer) (verb (eql :collapse)) arg)
  (declare (ignore arg))
  (setf (designer-tab designer) (tab-of designer 'console-tab) (drawer-open-p designer) nil))
(defmethod perform ((designer designer) (verb (eql :enter)) text)
  (setf (drawer-open-p designer) t)
  (enter (designer-tab designer) designer text))

(defun dock-button (id label op &optional arg (style :button) (width :grow) disabled)
  (db-button id label op arg style width disabled 26))
(defun value-button (id value) (dock-button id (studio:value-text value) :inspect value :item))
(defun text-rows (text) (loop for line in (uiop:split-string (string-right-trim '(#\Newline) text) :separator '(#\Newline))
                              collect (ui:label line :style :code :width :grow)))


(defclass history-tab (dock-tab) ())
(defmethod tab-title ((tab history-tab)) "History")
(defmethod tab-rows ((tab history-tab) designer)
  (let ((project (designer-project designer)))
    (flet ((row (change id verb count style)
             (db-row (dock-button id (studio:change-label change) verb count style)
                     (ui:label (title "~{~A~^, ~}" (mapcar #'file-namestring (remove nil (studio:change-paths change)))) :class "subtle" :width 260))))
      (append (loop for change in (reverse (studio:project-future project)) for n downfrom (length (studio:project-future project))
                    collect (row change (title "again-~D" n) :forward-to n :quiet))
              (loop for change in (studio:project-past project) for n from 0
                    collect (row change (title "past-~D" n) :back-to n (if (zerop n) :selected :item)))
              (unless (or (studio:project-past project) (studio:project-future project)) (list (ui:label "Nothing has changed yet.")))))))
(defmethod perform ((designer designer) (verb (eql :back-to)) count) (loop repeat count do (step-history designer t)))
(defmethod perform ((designer designer) (verb (eql :forward-to)) count) (loop repeat count do (step-history designer nil)))


(defclass console-tab (dock-tab)
  ((package :initform nil :accessor console-package)
   (entries :initform nil :accessor console-entries)
   (seen :initform nil :accessor console-seen)))

(defmethod tab-title ((tab console-tab)) "Console")
(defmethod tab-prompt ((tab console-tab) designer) (title "~(~A~)>" (current-package tab designer)))

(defun studio-package () (package-name (find-package :lisp-graphics/studio/app)))

(defun current-package (tab designer)
  (let ((path (designer-file designer)))
    (or (console-package tab)
        (when (and path (equal "lisp" (pathname-type path)) (uiop:file-exists-p path))
          (let ((package (studio:package-at (file-text designer path) (length (file-text designer path)))))
            (when package (package-name package))))
        (studio-package))))

(defun evaluate (designer text &key object)
  (let* ((tab (tab-of designer 'console-tab)) (package (current-package tab designer)) (project (designer-project designer))
         (program (designer-program designer)) (image (when (and (typep program 'studio:process-run) (studio:image-running-p (studio:run-image program))) (studio:run-image program)))
         (run (apply #'make-instance (if image (studio:process-class 'studio:evaluation) 'studio:evaluation) :project project :system (designer-system designer) :debug t
                                                :text text :package package :object object (when image (list :image image)))))
    (setf (drawer-open-p designer) t (console-entries tab) (append (last (console-entries tab) 40) (list (list package run))))
    (if (and (null image) (or (null project) (equal package (studio-package))))
        (evaluate-here run)
        (studio:start-program run))
    run))

(defun evaluate-here (run)
  (setf (studio:program-status run)
        (handler-case (progn (studio:with-program (run) (studio:execute run)) :finished)
          (error (e) (studio:with-program (run) (format t "~&~A~%" e)) :failed))))

(defmethod enter ((tab console-tab) designer text)
  (evaluate designer text)
  (keep-package tab)
  (show-end designer tab))

(defun keep-package (tab)
  (destructuring-bind (&optional before run) (car (last (console-entries tab)))
    (when (and run (not (equal before (studio:evaluation-package run))))
      (setf (console-package tab) (studio:evaluation-package run)))))

(defun evaluation-rows (run package n)
  (append (list (ui:label (title "~(~A~)> ~A" package (studio:evaluation-text run)) :style :code :class "subtle" :width :grow))
          (unless (equal "" (studio:program-output run)) (text-rows (studio:program-output run)))
          (loop for value in (studio:evaluation-values run) for i from 0 collect (value-button (title "value-~D-~D" n i) value))
          (debugger-rows run)
          (when (member (studio:program-status run) '(:running :paused)) (list (dock-button (title "stop-~D" n) "Stop" :stop-run run :quiet 60)))))

(defmethod perform ((designer designer) (verb (eql :stop-run)) run) (declare (ignorable designer)) (studio:stop run))

(defmethod tab-rows ((tab console-tab) designer)
  (let ((program (designer-program designer)))
    (append
     (when program
       (let* ((text (studio:program-output program)) (at (max 0 (- (length text) 12000))))
         (append (unless (equal "" text) (text-rows (subseq text at)))
                 (unless (eq :running (studio:program-status program))
                   (list (ui:label (title "~A ~(~A~)" (studio:program-label program) (studio:program-status program)) :style :small :width :grow))))))
     (loop for (package run) in (console-entries tab) for n from 0 append (evaluation-rows run package n)))))

(defun paused-evaluation (tab)
  (loop for (nil run) in (reverse (console-entries tab))
        when (eq (studio:program-status run) :paused) return run))

(defmethod tab-view ((tab console-tab) designer)
  (let ((run (paused-evaluation tab)))
    (if run
        (list (ui:row (list (studio-icon :dot :warn 16)
                            (studio-text "Debugger paused" "strong warn" 158)
                            (studio-text (title "~D frame~:P    /    ~D restart~:P" (length (studio:program-frames run))
                                                (length (available-restarts run))) "tiny subtle")
                            (dock-button "stop-evaluation" "Stop" :stop-run run :button 74))
                      :gap 6 :align :center :height 30 :class "well")
              (rows "design-debugger" (debugger-rows run) 34))
        (call-next-method))))

(defmethod advance-tab ((tab console-tab) designer seconds)
  (declare (ignore seconds))
  (keep-package tab)
  (let ((seen (loop for program in (remove nil (cons (designer-program designer) (mapcar #'second (console-entries tab))))
                    collect (list (length (studio:program-output program)) (studio:program-status program)))))
    (unless (equal seen (console-seen tab))
      (setf (console-seen tab) seen)
      (if (paused-evaluation tab) (ui:scroll-to designer "design-debugger" 0) (show-end designer tab))
      t)))


(defclass inspector-tab (dock-tab)
  ((trail :initform nil :accessor inspector-trail) (runs :initform nil :accessor inspector-runs)))
(defun expired-p (tab designer)
  "Whether the object shown belongs to a run that is over or was replaced."
  (let ((run (first (inspector-runs tab)))) (and run (not (and (eq run (designer-program designer)) (running-p designer))))))

(defmethod tab-title ((tab inspector-tab)) "Inspector")
(defmethod tab-prompt ((tab inspector-tab) designer) (declare (ignore designer)) (when (inspector-trail tab) "* is this object"))

(defmethod perform ((designer designer) (verb (eql :inspect)) value)
  (let ((tab (tab-of designer 'inspector-tab)))
    (push value (inspector-trail tab)) (push nil (inspector-runs tab))
    (setf (designer-tab designer) tab)))
(defmethod perform ((designer designer) (verb (eql :inspect-back)) arg)
  (declare (ignore arg))
  (let ((tab (tab-of designer 'inspector-tab))) (pop (inspector-runs tab)) (pop (inspector-trail tab))))
(defmethod perform ((designer designer) (verb (eql :inspect-live)) value)
  (perform designer :inspect value)
  (setf (first (inspector-runs (tab-of designer 'inspector-tab))) (designer-program designer)))

(defmethod enter ((tab inspector-tab) designer text)
  (when (expired-p tab designer) (error "This object is from a run that is over. Pick it again in the running program."))
  (evaluate designer text :object (first (inspector-trail tab)))
  (refresh-running designer))

(defmethod tab-rows ((tab inspector-tab) designer)
  (declare (ignore designer))
  (list (ui:label "Choose a value in the console, a paused frame or a picked control." :style :small :width :grow)))
(defmethod tab-view ((tab inspector-tab) designer)
  (if (null (inspector-trail tab)) (call-next-method)
      (let ((value (first (inspector-trail tab))))
        (append (tab-prompt-row tab designer)
                (list (ui:row (list (dock-button "inspect-back" "Back" :inspect-back nil :quiet 60 (null (cdr (inspector-trail tab))))
                                   (ui:label (studio:value-type value) :class "accent" :width 260)
                                   (ui:label (studio:value-text value) :style :code :width :grow)
                                   (when (expired-p tab designer) (ui:label "From a run that is over" :class "warn" :width 190))) :height 26 :gap 8 :width :grow)
                      (ui:table :id "design-parts" :items (loop for (name . part) in (studio:parts value) for i from 0 collect (list i name part)) :key-of #'first
                                :columns `((:name "Name" :width 180 :value ,#'second) (:type "Type" :width 160 :value ,(lambda (row) (studio:value-type (third row))))
                                           (:value "Value" :value ,(lambda (row) (studio:value-text (third row)))))
                                :on-select :inspect-part :width :grow :height :grow))))))
(defmethod perform ((designer designer) (verb (eql :inspect-part)) n)
  (let* ((tab (tab-of designer 'inspector-tab)) (run (first (inspector-runs tab))))
    (perform designer :inspect (cdr (nth n (studio:parts (first (inspector-trail tab))))))
    (setf (first (inspector-runs tab)) run)))


(defclass watch-tab (dock-tab)
  ((forms :initform nil :accessor watch-forms)
   (elapsed :initform 0 :accessor watch-elapsed)))

(defmethod tab-title ((tab watch-tab)) "Watch")
(defmethod tab-prompt ((tab watch-tab) designer) (declare (ignore designer)) "Watch a form")

(defun read-watch (watch designer)
  (destructuring-bind (text package value owner) watch
    (declare (ignore value))
    (let ((run (designer-program designer)))
      (cond ((and owner (or (not (eq owner run)) (not (running-p designer)))) "Run ended")
            ((and (null owner) (running-p designer) (typep run 'studio:process-run)) "Shared image")
            (t (handler-case (studio:watch-value owner package text) (error (e) (princ-to-string e))))))))

(defmethod enter ((tab watch-tab) designer text)
  (let* ((package (current-package (tab-of designer 'console-tab) designer))
         (watch (list text package nil (when (running-p designer) (designer-program designer)))))
    (setf (third watch) (read-watch watch designer)
          (watch-forms tab) (append (watch-forms tab) (list watch)))))

(defmethod tab-rows ((tab watch-tab) designer)
  (declare (ignore designer))
  (loop for watch in (watch-forms tab) for (text nil value owner) = watch for i from 0
        collect (ui:row (list (dock-button (title "unwatch-~D" i) "×" :unwatch watch :quiet 30) (ui:label text :style :code :width 340)
                             (dock-button (title "watch-~D" i) (studio:value-text value) (if owner :inspect-live :inspect) value :item)) :height 26 :width :grow)))

(defmethod perform ((designer designer) (verb (eql :unwatch)) watch)
  (let ((tab (tab-of designer 'watch-tab))) (setf (watch-forms tab) (remove watch (watch-forms tab)))))

(defmethod advance-tab ((tab watch-tab) designer seconds)
  (when (< 1/2 (incf (watch-elapsed tab) seconds))
    (setf (watch-elapsed tab) 0)
    (loop for watch in (watch-forms tab) for value = (read-watch watch designer)
          do (setf (third watch) value))
    (and (watch-forms tab) t)))


(defclass thread-tab (dock-tab) ((shown :initform nil :accessor shown-stack) (elapsed :initform 0 :accessor thread-elapsed)))

(defmethod tab-title ((tab thread-tab)) "Threads")

(defun stack-of (thread)
  (if (eq thread lisp-graphics/implementation:*current-thread*)
      (with-output-to-string (out) (uiop:print-backtrace :stream out :count 40))
      (let ((text nil) (done (lisp-graphics/implementation:make-semaphore)))
        (lisp-graphics/implementation:interrupt-thread thread (lambda ()
                                             (setf text (with-output-to-string (out) (uiop:print-backtrace :stream out :count 40)))
                                             (lisp-graphics/implementation:signal-semaphore done)))
        (lisp-graphics/implementation:wait-on-semaphore done :timeout 1/2)
        (or text "This thread is not answering"))))

(defmethod perform ((designer designer) (verb (eql :stack)) name)
  (let ((thread (find name (lisp-graphics/implementation:list-all-threads) :key #'thread-name :test #'equal)))
    (when thread (setf (shown-stack (tab-of designer 'thread-tab)) (cons thread (stack-of thread))))))

(defmethod tab-rows ((tab thread-tab) designer) (declare (ignore designer)) (when (shown-stack tab) (text-rows (cdr (shown-stack tab)))))
(defmethod tab-view ((tab thread-tab) designer)
  (declare (ignore designer))
  (list (ui:split :id "design-threads-split" :start 480 :width :grow :height :grow
                  :sides (list (ui:table :id "design-threads" :items (lisp-graphics/implementation:list-all-threads) :key-of #'thread-name
                                         :columns `((:name "Thread" :value ,#'thread-name)
                                                    (:state "State" :width 90 :value ,(lambda (thread) (if (lisp-graphics/implementation:thread-alive-p thread) "running" "finished"))))
                                         :selected (when (shown-stack tab) (thread-name (car (shown-stack tab)))) :on-select :stack :width :grow :height :grow)
                               (call-next-method)))))
(defun thread-name (thread) (title "~A~@[ ~A~]" (or (lisp-graphics/implementation:thread-name thread) "Thread")
                                   (let ((same (remove (lisp-graphics/implementation:thread-name thread) (lisp-graphics/implementation:list-all-threads) :key #'lisp-graphics/implementation:thread-name :test-not #'equal)))
                                     (when (cdr same) (position thread same)))))

(defmethod advance-tab ((tab thread-tab) designer seconds)
  (declare (ignore designer))
  (when (< 1 (incf (thread-elapsed tab) seconds)) (setf (thread-elapsed tab) 0) t))


(defclass profile-tab (dock-tab) ((owner :initform nil :accessor profile-owner) (active :initform nil :accessor profiling-p) (report :initform nil :accessor profile-report)))

(defmethod tab-title ((tab profile-tab)) "Profile")

(defmethod perform ((designer designer) (verb (eql :profile)) arg)
  (declare (ignore arg))
  (let ((tab (tab-of designer 'profile-tab)))
    (if (profiling-p tab)
        (unwind-protect
             (setf (profile-report tab) (studio:profile-program (profile-owner tab) nil))
          (setf (profiling-p tab) nil (profile-owner tab) nil))
        (let ((owner (when (running-p designer) (designer-program designer))))
          (studio:profile-program owner t)
          (setf (profile-owner tab) owner (profiling-p tab) t (profile-report tab) nil)))))

(defmethod tab-rows ((tab profile-tab) designer)
  (declare (ignore designer))
  (cons (ui:row (list (dock-button "profile" (if (profiling-p tab) "Stop and report" "Start") :profile nil :button 140) (ui:gap)) :height 26)
        (when (profile-report tab) (text-rows (profile-report tab)))))


(defclass package-tab (dock-tab) ((name :initform nil :accessor browsed-package)))

(defmethod tab-title ((tab package-tab)) "Packages")
(defmethod tab-prompt ((tab package-tab) designer) (declare (ignore designer)) "Package")
(defmethod enter ((tab package-tab) designer text)
  (declare (ignore designer))
  (unless (find-package (string-upcase text)) (error "No package named ~A is loaded" text))
  (setf (browsed-package tab) (string-upcase text)))
(defmethod perform ((designer designer) (verb (eql :package)) name) (setf (browsed-package (tab-of designer 'package-tab)) name))

(defun symbol-kinds (symbol)
  (append (when (find-class symbol nil) '("class"))
          (cond ((not (fboundp symbol)) nil) ((macro-function symbol) '("macro"))
                ((typep (fdefinition symbol) 'generic-function) '("generic function")) (t '("function")))
          (when (boundp symbol) '("variable"))))

(defun project-packages (designer)
  (remove-duplicates
   (loop for file in (studio:project-files (designer-project designer)) for path = (studio:source-file-path file)
         for package = (when (and (uiop:file-exists-p path) (equal "lisp" (pathname-type path)))
                         (let ((text (file-text designer path))) (studio:package-at text (length text))))
         when package collect (package-name package))
   :test #'equal))

(defmethod tab-view ((tab package-tab) designer)
  (let* ((package (and (browsed-package tab) (find-package (browsed-package tab)))) (own nil))
    (append
     (tab-prompt-row tab designer)
     (if package
         (progn
           (do-external-symbols (symbol package) (push symbol own))
           (list (ui:row (list (dock-button "packages" "All" :package nil :quiet 50) (ui:label (string-downcase (package-name package)) :class "accent")) :height 26)
                 (ui:table :id "design-symbols" :items (sort own #'string<) :key-of #'identity :on-select :definition :width :grow :height :grow
                           :columns `((:name "Name" :width 280 :value ,#'string-downcase)
                                      (:kind "Kind" :width 160 :value ,(lambda (symbol) (title "~{~A~^, ~}" (symbol-kinds symbol))))
                                      (:call "Call" :value ,(lambda (symbol) (if (fboundp symbol) (studio:call-text symbol) "")))))))
         (list (ui:finder :id "design-packages" :prompt "Find a package" :label-of #'string-downcase :on-choose :package :width :grow :height :grow
                          :items (remove-duplicates (append (when (designer-project designer) (project-packages designer))
                                                            (sort (mapcar #'package-name (list-all-packages)) #'string<))
                                                    :test #'equal :from-end t)))))))

(defmethod perform ((designer designer) (verb (eql :definition)) symbol)
  (let ((matches (studio:find-definitions (designer-project designer) (symbol-name symbol) (symbol-package symbol))))
    (if matches (show-match designer (first matches)) (error "The source of ~(~A~) is not on this machine" symbol))))


(defclass help-tab (dock-tab) ((entries :initform nil :accessor help-entries)))

(defmethod tab-title ((tab help-tab)) "Help")
(defmethod tab-prompt ((tab help-tab) designer) (declare (ignore designer)) "What do you want to do?")
(defmethod enter ((tab help-tab) designer text)
  (search-help text (designer-project designer))
  (setf (help-entries tab) (coerce *help* 'list)))
(defmethod perform ((designer designer) (verb (eql :help)) text)
  (let ((tab (tab-of designer 'help-tab))) (enter tab designer text) (setf (designer-tab designer) tab)))

(defmethod tab-rows ((tab help-tab) designer)
  (if (help-entries tab)
      (loop for entry in (help-entries tab)
            append (list* (ui:label (title "~A   ~A ~A" (field entry "name") (field entry "type") (field entry "signature")) :class "accent" :width :grow)
                          (text-rows (field entry "doc"))))
      (loop with catalog = (and (designer-project designer) (studio:extension-help (designer-project designer)))
            for (task) in (append (when catalog (lisp-graphics/help:tasks :catalog catalog)) (lisp-graphics/help:tasks))
            for i from 0 collect (dock-button (title "task-~D" i) task :help task :item))))
