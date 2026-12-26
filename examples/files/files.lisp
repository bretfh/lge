(defpackage #:files
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui) (#:app #:lisp-graphics/app))
  (:export #:start))
(in-package #:files)

(defclass item ()
  ((name :initarg :name :reader name)
   (path :initarg :path :reader path)
   (folderp :initarg :folderp :reader folderp)
   (size :initarg :size :reader size)
   (date :initarg :date :reader date)))

(defclass main (ui:component)
  ((folder :accessor folder)
   (items :accessor items)
   (chosen :initform nil :accessor chosen)
   (lines :initform #() :accessor lines)
   (message :initform "" :accessor message)))

(defun item (pathname)
  (let* ((path (string-right-trim "/" (uiop:native-namestring pathname)))
         (stat (ignore-errors (sb-posix:stat path))))
    (make-instance 'item :path path :name (subseq path (1+ (position #\/ path :from-end t)))
                         :folderp (uiop:directory-pathname-p pathname)
                         :size (if stat (sb-posix:stat-size stat) 0)
                         :date (if stat (+ (sb-posix:stat-mtime stat) (encode-universal-time 0 0 0 1 1 1970 0)) 0))))

(defun size-text (item)
  (let ((size (size item)))
    (cond ((folderp item) "")
          ((< size 1000) (format nil "~D B" size))
          ((< size 1000000) (format nil "~,1F KB" (/ size 1000)))
          (t (format nil "~,1F MB" (/ size 1000000))))))

(defun date-text (item)
  (multiple-value-bind (second minute hour day month year) (decode-universal-time (date item))
    (declare (ignore second))
    (format nil "~D-~2,'0D-~2,'0D ~2,'0D:~2,'0D" year month day hour minute)))

(defun native (path) (sb-ext:parse-native-namestring path))

(defun text-lines (path)
  (with-open-file (in (native path) :external-format '(:utf-8 :replacement #\?))
    (coerce (loop for line = (read-line in nil) while line repeat 500
                  when (find (code-char 0) line) do (error "~A is neither text nor a PNG picture." path)
                  collect (remove-if-not #'graphic-char-p (subseq line 0 (min 300 (length line)))))
            'vector)))

(defun choose (self item)
  (setf (chosen self) item (lines self) #())
  (ui:scroll-to self "text" 0)
  (when (and item (not (folderp item)))
    (setf (message self) (path item)
          (lines self) (if (picturep item) :picture (text-lines (path item))))))

(defun picturep (item) (string-equal "png" (pathname-type (native (path item)))))

(defun visit (self path &optional chosen)
  (let ((folder (uiop:ensure-directory-pathname (native path))))
    (unless (probe-file folder) (error "There is no folder ~A" path))
    (setf (items self) (mapcar #'item (append (uiop:subdirectories folder) (uiop:directory-files folder)))
          (folder self) (uiop:native-namestring folder)
          (message self) (format nil "~D items" (length (items self))))
    (choose self (find chosen (items self) :key #'path :test #'equal))
    (ui:scroll-to self "list/rows" 0)))

(defmethod initialize-instance :after ((self main) &key)
  (setf (folder self) (uiop:native-namestring (user-homedir-pathname)) (items self) nil))

(defmacro trying ((self) &body body)
  `(handler-case (progn ,@body) (error (problem) (setf (message ,self) (princ-to-string problem)))))

(defmethod lisp-graphics/core:enter ((self main) host)
  (call-next-method)
  (trying (self) (visit self (folder self))))

(defun up (self)
  (let ((path (string-right-trim "/" (folder self))))
    (unless (equal "" path) (visit self (subseq path 0 (1+ (position #\/ path :from-end t))) path))))

(defun preview (self)
  (let ((item (chosen self)))
    (cond ((null item) (ui:label "Choose a file to see it here." :width :grow))
          ((folderp item) (ui:label "Press Enter to open this folder." :width :grow))
          ((eq :picture (lines self)) (ui:image (path item) :width :grow :height :grow))
          (t (ui:list-view "text" (length (lines self)) 18
                           (lambda (n) (ui:label (aref (lines self) n) :class "line" :width :grow :height 18)))))))

(defparameter *styles*
  (ui:stylesheet '(".cell" :padding "0 6px" :white-space "nowrap" :text-overflow "ellipsis")
                 '(".line" :font-family "Monospace" :font-size 12 :white-space "nowrap" :text-overflow "ellipsis")
                 '(".danger" :background-color "#b23a2b" :color "#ffffff")))

(defmethod ui:view ((self main))
  (ui:column
   (list (ui:row (list (ui:button "Up" :id "up" :on-activate :up :width 60)
                       (ui:text-field (folder self) :id "path" :on-commit :go :width :grow)
                       (ui:button "New folder" :id "new" :on-activate :ask-new :width 110)
                       (ui:button "Rename" :id "rename" :on-activate :ask-rename :disabled (null (chosen self)) :width 90)
                       (ui:button "Delete" :id "delete" :on-activate :ask-delete :disabled (null (chosen self)) :width 80))
                 :gap 8)
         (ui:split :id "panes" :sized :second :start 340 :width :grow :height :grow
                   :sides (list (ui:table :id "list" :items (items self) :key-of #'path :selected (when (chosen self) (path (chosen self)))
                                          :on-select :choose :on-open :open :width :grow :height :grow
                                          :columns (list (list :name "Name" :value #'name :view (lambda (item) (cell (format nil "~A~:[~;/~]" (name item) (folderp item)))))
                                                         (list :size "Size" :width 90 :value #'size :view (lambda (item) (cell (size-text item))))
                                                         (list :date "Changed" :width 150 :value #'date :view (lambda (item) (cell (date-text item))))))
                                (ui:column (list (preview self)) :padding 12 :width :grow :height :grow)))
         (ui:label (message self) :width :grow))
   :stylesheet *styles* :gap 10 :padding 12 :width :grow :height :grow))

(defun cell (text) (ui:label text :class "cell" :width :grow :height 28))

(defun ask (self title text button verb)
  (ui:dialog self (lambda ()
                    (ui:column (list (ui:label title :width :grow :style :heading :height 30)
                                     (if text (ui:text-field text :id "name" :on-commit verb :width :grow)
                                         (ui:label "It cannot be brought back." :width :grow :height 34))
                                     (ui:row (list (ui:gap)
                                                   (ui:button "Cancel" :id "cancel" :on-activate :cancel :width 90)
                                                   (ui:button button :id "confirm" :on-activate verb :class (unless text "danger") :width 120))
                                             :gap 8))
                               :gap 12 :padding 18 :background :panel :width :grow :height :grow))
             :width 460 :height 170)
  (app:post (ui:host self) (lambda () (ui:focus self (if text "name" "cancel")))))

(defun rename-to (self old name)
  (let ((new (concatenate 'string (folder self) name)))
    (when (or (equal "" name) (find #\/ name)) (error "That is not a name."))
    (when (ignore-errors (sb-posix:lstat new)) (error "There is already something called ~A." name))
    (if old (sb-posix:rename old new) (sb-posix:mkdir new #o777))
    (visit self (folder self) new)))

(defun destroy (path)
  (if (and (uiop:directory-exists-p (native path)) (not (ignore-errors (sb-posix:readlink path))))
      (sb-ext:delete-directory (uiop:ensure-directory-pathname (native path)) :recursive t)
      (sb-posix:unlink path)))

(defun act (self verb event)
  (let ((item (chosen self)))
    (ecase verb
      (:up (up self))
      (:go (visit self (ui:event-value event)))
      (:choose (choose self (find (ui:event-value event) (items self) :key #'path :test #'equal)))
      (:open (when (and item (folderp item)) (visit self (path item))))
      (:cancel (ui:close-dialog self))
      (:ask-new (ask self "New folder" "" "Make folder" :make))
      (:ask-rename (ask self (format nil "Rename ~A" (name item)) (name item) "Rename" :rename))
      (:ask-delete (ask self (format nil "Delete ~A?" (name item)) nil "Delete" :delete))
      (:make (ui:close-dialog self) (rename-to self nil (ui:editing self)))
      (:rename (ui:close-dialog self) (rename-to self (path item) (ui:editing self)))
      (:delete (ui:close-dialog self) (destroy (path item)) (visit self (folder self))))))

(defmethod ui:handle-action ((self main) verb event)
  (trying (self) (act self verb event)))

(defmethod ui:shortcut ((self main) event)
  (let ((key (when (eq :key (first event)) (app:key-name (second event)))))
    (flet ((is (name) (equal name key)))
      (trying (self)
        (cond ((is "Backspace") (up self))
              ((and (is "Delete") (chosen self)) (act self :ask-delete nil))))
      (ui:invalidate self)
      key)))

(defun start ()
  (app:run (lambda () (make-instance 'main)) :backend :sdl :title "Files" :width 1040 :height 660))
