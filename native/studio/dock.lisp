(in-package #:lisp-graphics/studio/native)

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
      (list (a:row (list (a:caption prompt :h 34 :style :small) (a:field "design-repl" "" '(:design :enter) :w :grow)) :h 34 :w :grow)))))
(defgeneric tab-view (tab designer)
  (:method (tab designer)
    (append (tab-prompt-row tab designer)
            (list (a:scroll (title "design-dock-~A" (tab-key tab)) (tab-rows tab designer) 26)))))

(defun show-end (designer tab)
  (setf (gethash (title "design-dock-~(~A~)" (tab-title tab)) (a::app-scrolls (a:viewer-context designer))) 1000000))

(defmethod perform ((designer designer) (verb (eql :tab)) key)
  (setf (designer-tab designer) (find key (designer-tabs designer) :key #'tab-key :test #'equal)))
(defmethod perform ((designer designer) (verb (eql :enter)) text) (enter (designer-tab designer) designer text))

(defun short-text (value)
  (let ((*print-length* 6) (*print-level* 2) (*print-circle* t))
    (substitute #\Space #\Newline (handler-case (prin1-to-string value) (error () "Cannot be printed")))))
(defun dock-button (id label op &optional arg (style :button) (width :grow) disabled)
  (db-button id label op arg style width disabled 26))
(defun value-button (id value) (dock-button id (short-text value) :inspect value :item))
(defun text-rows (text) (loop for line in (uiop:split-string (string-right-trim '(#\Newline) text) :separator '(#\Newline))
                              collect (a:caption line :style :code :w :grow)))

;;; History

(defclass history-tab (dock-tab) ())
(defmethod tab-title ((tab history-tab)) "History")
(defmethod tab-rows ((tab history-tab) designer)
  (let ((project (designer-project designer)))
    (flet ((row (change id verb count style)
             (db-row (dock-button id (studio:change-label change) verb count style)
                     (a:caption (title "~{~A~^, ~}" (mapcar #'file-namestring (remove nil (studio:change-paths change)))) :fg :subtle :w 260))))
      (append (loop for change in (reverse (studio:project-future project)) for n downfrom (length (studio:project-future project))
                    collect (row change (title "again-~D" n) :forward-to n :quiet))
              (loop for change in (studio:project-past project) for n from 0
                    collect (row change (title "past-~D" n) :back-to n (if (zerop n) :selected :item)))
              (unless (or (studio:project-past project) (studio:project-future project)) (list (a:caption "Nothing has changed yet.")))))))
(defmethod perform ((designer designer) (verb (eql :back-to)) count) (loop repeat count do (step-history designer t)))
(defmethod perform ((designer designer) (verb (eql :forward-to)) count) (loop repeat count do (step-history designer nil)))

;;; Console

(defclass console-tab (dock-tab)
  ((package :initform nil :accessor console-package)
   (entries :initform nil :accessor console-entries)
   (seen :initform nil :accessor console-seen)))

(defmethod tab-title ((tab console-tab)) "Console")
(defmethod tab-prompt ((tab console-tab) designer) (title "~(~A~)>" (current-package tab designer)))

(defun studio-package () (package-name (find-package :lisp-graphics/studio/native)))

(defun current-package (tab designer)
  (let ((path (designer-file designer)))
    (or (console-package tab)
        (when (and path (equal "lisp" (pathname-type path)) (uiop:file-exists-p path))
          (let ((package (studio:package-at (file-text designer path) (length (file-text designer path)))))
            (when package (package-name package))))
        (studio-package))))

(defun evaluate (designer text &key object)
  (let* ((tab (tab-of designer 'console-tab)) (package (current-package tab designer)) (project (designer-project designer))
         (run (make-instance 'studio:evaluation :project project :system (designer-system designer) :debug t
                                                :text text :package package :object object)))
    (setf (console-entries tab) (append (last (console-entries tab) 40) (list (list package run))))
    (if (or (null project) (equal package (studio-package)))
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
  (append (list (a:caption (title "~(~A~)> ~A" package (studio:evaluation-text run)) :style :code :fg :subtle :w :grow))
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
                   (list (a:caption (title "~A ~(~A~)" (studio:program-label program) (studio:program-status program))
                                    :style :small :w :grow))))))
     (loop for (package run) in (console-entries tab) for n from 0 append (evaluation-rows run package n)))))

(defmethod advance-tab ((tab console-tab) designer seconds)
  (declare (ignore seconds))
  (keep-package tab)
  (let ((seen (loop for program in (remove nil (cons (designer-program designer) (mapcar #'second (console-entries tab))))
                    collect (list (length (studio:program-output program)) (studio:program-status program)))))
    (unless (equal seen (console-seen tab))
      (setf (console-seen tab) seen)
      (show-end designer tab)
      t)))

;;; Inspector

(defclass inspector-tab (dock-tab) ((trail :initform nil :accessor inspector-trail)))

(defmethod tab-title ((tab inspector-tab)) "Inspector")
(defmethod tab-prompt ((tab inspector-tab) designer) (declare (ignore designer)) (when (inspector-trail tab) "* is this object"))

(defmethod perform ((designer designer) (verb (eql :inspect)) value)
  (let ((tab (tab-of designer 'inspector-tab)))
    (push value (inspector-trail tab))
    (setf (designer-tab designer) tab)))
(defmethod perform ((designer designer) (verb (eql :inspect-back)) arg)
  (declare (ignore arg))
  (pop (inspector-trail (tab-of designer 'inspector-tab))))

(defmethod enter ((tab inspector-tab) designer text)
  (evaluate designer text :object (first (inspector-trail tab)))
  (refresh-running designer))

(defun slots-of (value)
  (loop for slot in (sb-mop:class-slots (class-of value)) for name = (sb-mop:slot-definition-name slot)
        when (slot-boundp value name) collect (cons (string-downcase name) (slot-value value name))))

(defgeneric parts (value)
  (:method (value) (declare (ignore value)) nil)
  (:method ((value cons))
    (append (loop for rest = value then (cdr rest) for i below 100 while (consp rest) collect (cons (princ-to-string i) (car rest)))
            (let ((end (last value))) (when (cdr end) (list (cons "rest" (cdr end)))))))
  (:method ((value vector)) (loop for item across value for i below 100 collect (cons (princ-to-string i) item)))
  (:method ((value string)) nil)
  (:method ((value hash-table)) (loop for key being the hash-keys of value using (hash-value item) repeat 100
                                      collect (cons (short-text key) item)))
  (:method ((value symbol))
    (append (when (boundp value) (list (cons "value" (symbol-value value))))
            (when (fboundp value) (list (cons "function" (fdefinition value))))
            (when (find-class value nil) (list (cons "class" (find-class value))))
            (list (cons "package" (symbol-package value)))))
  (:method ((value structure-object)) (slots-of value))
  (:method ((value standard-object)) (slots-of value)))

(defmethod tab-rows ((tab inspector-tab) designer)
  (declare (ignore designer))
  (list (a:caption "Choose a value in the console, a paused frame or a picked control." :style :small :w :grow)))
(defmethod tab-view ((tab inspector-tab) designer)
  (if (null (inspector-trail tab)) (call-next-method)
      (let ((value (first (inspector-trail tab))))
        (append (tab-prompt-row tab designer)
                (list (a:row (list (dock-button "inspect-back" "Back" :inspect-back nil :quiet 60 (null (cdr (inspector-trail tab))))
                                   (a:caption (short-text (type-of value)) :fg :accent :w 260)
                                   (a:caption (short-text value) :style :code :w :grow)) :h 26 :gap 8 :w :grow)
                      (ui:table :id "design-parts" :items (loop for (name . part) in (parts value) for i from 0 collect (list i name part)) :key-of #'first
                                :columns `((:name "Name" :width 180 :value ,#'second) (:type "Type" :width 160 :value ,(lambda (row) (short-text (type-of (third row)))))
                                           (:value "Value" :value ,(lambda (row) (short-text (third row)))))
                                :on-select '(:design :inspect-part) :width :grow :height :grow))))))
(defmethod perform ((designer designer) (verb (eql :inspect-part)) n)
  (perform designer :inspect (cdr (nth n (parts (first (inspector-trail (tab-of designer 'inspector-tab))))))))

;;; Watches

(defclass watch-tab (dock-tab)
  ((forms :initform nil :accessor watch-forms)
   (elapsed :initform 0 :accessor watch-elapsed)))

(defmethod tab-title ((tab watch-tab)) "Watch")
(defmethod tab-prompt ((tab watch-tab) designer) (declare (ignore designer)) "Watch a form")

(defun watched-value (form)
  (handler-case (sb-ext:with-timeout 1/20 (eval form))
    (sb-ext:timeout () "Took too long")
    (error (e) (princ-to-string e))))

(defmethod enter ((tab watch-tab) designer text)
  (let* ((*package* (or (find-package (current-package (tab-of designer 'console-tab) designer)) *package*)) (*read-eval* nil)
         (form (read-from-string text)))
    (setf (watch-forms tab) (append (watch-forms tab) (list (list text form (watched-value form)))))))

(defmethod tab-rows ((tab watch-tab) designer)
  (declare (ignore designer))
  (loop for watch in (watch-forms tab) for (text nil value) = watch for i from 0
        collect (a:row (list (dock-button (title "unwatch-~D" i) "×" :unwatch watch :quiet 30) (a:caption text :style :code :w 340)
                             (value-button (title "watch-~D" i) value)) :h 26 :w :grow)))

(defmethod perform ((designer designer) (verb (eql :unwatch)) watch)
  (let ((tab (tab-of designer 'watch-tab))) (setf (watch-forms tab) (remove watch (watch-forms tab)))))

(defmethod advance-tab ((tab watch-tab) designer seconds)
  (declare (ignore designer))
  (when (< 1/2 (incf (watch-elapsed tab) seconds))
    (setf (watch-elapsed tab) 0)
    (loop for watch in (watch-forms tab) for value = (watched-value (second watch))
          do (setf (third watch) value))
    (and (watch-forms tab) t)))

;;; Threads

(defclass thread-tab (dock-tab) ((shown :initform nil :accessor shown-stack) (elapsed :initform 0 :accessor thread-elapsed)))

(defmethod tab-title ((tab thread-tab)) "Threads")

(defun stack-of (thread)
  (if (eq thread sb-thread:*current-thread*)
      (with-output-to-string (out) (sb-debug:print-backtrace :stream out :count 40))
      (let ((text nil) (done (sb-thread:make-semaphore)))
        (sb-thread:interrupt-thread thread (lambda ()
                                             (setf text (with-output-to-string (out) (sb-debug:print-backtrace :stream out :count 40)))
                                             (sb-thread:signal-semaphore done)))
        (sb-thread:wait-on-semaphore done :timeout 1/2)
        (or text "This thread is not answering"))))

(defmethod perform ((designer designer) (verb (eql :stack)) name)
  (let ((thread (find name (sb-thread:list-all-threads) :key #'thread-name :test #'equal)))
    (when thread (setf (shown-stack (tab-of designer 'thread-tab)) (cons thread (stack-of thread))))))

(defmethod tab-rows ((tab thread-tab) designer) (declare (ignore designer)) (when (shown-stack tab) (text-rows (cdr (shown-stack tab)))))
(defmethod tab-view ((tab thread-tab) designer)
  (declare (ignore designer))
  (list (ui:split :id "design-threads-split" :start 480 :width :grow :height :grow
                  :sides (list (ui:table :id "design-threads" :items (sb-thread:list-all-threads) :key-of #'thread-name
                                         :columns `((:name "Thread" :value ,#'thread-name)
                                                    (:state "State" :width 90 :value ,(lambda (thread) (if (sb-thread:thread-alive-p thread) "running" "finished"))))
                                         :selected (when (shown-stack tab) (thread-name (car (shown-stack tab)))) :on-select '(:design :stack) :width :grow :height :grow)
                               (call-next-method)))))
(defun thread-name (thread) (title "~A~@[ ~A~]" (or (sb-thread:thread-name thread) "Thread")
                                   (let ((same (remove (sb-thread:thread-name thread) (sb-thread:list-all-threads) :key #'sb-thread:thread-name :test-not #'equal)))
                                     (when (cdr same) (position thread same)))))

(defmethod advance-tab ((tab thread-tab) designer seconds)
  (declare (ignore designer))
  (when (< 1 (incf (thread-elapsed tab) seconds)) (setf (thread-elapsed tab) 0) t))

;;; Profiler

(defclass profile-tab (dock-tab) ((active :initform nil :accessor profiling-p) (report :initform nil :accessor profile-report)))

(defmethod tab-title ((tab profile-tab)) "Profile")

(defmethod perform ((designer designer) (verb (eql :profile)) arg)
  (declare (ignore arg))
  (let ((tab (tab-of designer 'profile-tab)))
    (if (profiling-p tab)
        (progn (sb-sprof:stop-profiling)
               (setf (profile-report tab) (with-output-to-string (out) (sb-sprof:report :type :flat :max 40 :stream out))))
        (progn (sb-sprof:reset)
               (sb-sprof:start-profiling :mode :cpu :threads :all :sample-interval 1/200)))
    (setf (profiling-p tab) (not (profiling-p tab)))))

(defmethod tab-rows ((tab profile-tab) designer)
  (declare (ignore designer))
  (cons (a:row (list (dock-button "profile" (if (profiling-p tab) "Stop and report" "Start") :profile nil :button 140) (a:gap)) :h 26)
        (when (profile-report tab) (text-rows (profile-report tab)))))

;;; Packages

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
           (list (a:row (list (dock-button "packages" "All" :package nil :quiet 50) (a:caption (string-downcase (package-name package)) :fg :accent)) :h 26)
                 (ui:table :id "design-symbols" :items (sort own #'string<) :key-of #'identity :on-select '(:design :definition) :width :grow :height :grow
                           :columns `((:name "Name" :width 280 :value ,#'string-downcase)
                                      (:kind "Kind" :width 160 :value ,(lambda (symbol) (title "~{~A~^, ~}" (symbol-kinds symbol))))
                                      (:call "Call" :value ,(lambda (symbol) (if (fboundp symbol) (studio:call-text symbol) "")))))))
         (list (ui:finder :id "design-packages" :prompt "Find a package" :label-of #'string-downcase :on-choose '(:design :package) :width :grow :height :grow
                          :items (remove-duplicates (append (when (designer-project designer) (project-packages designer))
                                                            (sort (mapcar #'package-name (list-all-packages)) #'string<))
                                                    :test #'equal :from-end t)))))))

(defmethod perform ((designer designer) (verb (eql :definition)) symbol)
  (let ((matches (studio:find-definitions (designer-project designer) (symbol-name symbol) (symbol-package symbol))))
    (if matches (show-match designer (first matches)) (error "The source of ~(~A~) is not on this machine" symbol))))

;;; Help

(defclass help-tab (dock-tab) ((entries :initform nil :accessor help-entries)))

(defmethod tab-title ((tab help-tab)) "Help")
(defmethod tab-prompt ((tab help-tab) designer) (declare (ignore designer)) "What do you want to do?")
(defmethod enter ((tab help-tab) designer text)
  (declare (ignore designer))
  (search-help text)
  (setf (help-entries tab) (coerce *help* 'list)))
(defmethod perform ((designer designer) (verb (eql :help)) text)
  (let ((tab (tab-of designer 'help-tab))) (enter tab designer text) (setf (designer-tab designer) tab)))

(defmethod tab-rows ((tab help-tab) designer)
  (declare (ignore designer))
  (if (help-entries tab)
      (loop for entry in (help-entries tab)
            append (list* (a:caption (title "~A   ~A ~A" (field entry "name") (field entry "type") (field entry "signature")) :fg :accent :w :grow)
                          (text-rows (field entry "doc"))))
      (loop for (task) in (lisp-graphics/help:tasks) for i from 0 collect (dock-button (title "task-~D" i) task :help task :item))))
