(in-package #:lisp-graphics/studio)

;;; One buffer for each file

(defgeneric buffer (project path)
  (:method ((project project) path)
    (let* ((path (merge-pathnames path (project-directory project))) (key (namestring path)) (buffers (project-buffers project)))
      (or (gethash key buffers)
          (setf (gethash key buffers)
                (ed:make-buffer (or (read-text path) (error "~A is missing" path))
                                :writer (lambda (new old)
                                          (apply-change project (make-instance 'save-file :project project :path path
                                                                                          :text new :before old)))))))))

(defun unsaved-files (project)
  (loop for key being the hash-keys of (project-buffers project) using (hash-value buffer)
        when (ed:modified-p buffer) collect (uiop:parse-native-namestring key)))

(defun close-buffer (project path) (remhash (namestring path) (project-buffers project)))

(defgeneric update-buffer (project path text)
  (:method ((project project) path text)
    (let ((buffer (gethash (namestring path) (project-buffers project))))
      (cond ((null buffer))
            (text (ed:revise buffer text))
            (t (close-buffer project path))))))

(defun reload-files (project &aux changed)
  (loop for key being the hash-keys of (project-buffers project) using (hash-value buffer)
        for path = (uiop:parse-native-namestring key) for text = (read-text path)
        do (cond ((null text) (unless (ed:modified-p buffer) (close-buffer project path)))
                 ((equal text (ed::original buffer)))
                 ((ed:modified-p buffer))
                 (t (push path changed) (ed:revise buffer text)))
        when (and text (ed:modified-p buffer) (not (equal text (ed::original buffer)))) collect path into conflicts
        finally (return (values conflicts changed))))

(defun merge-text (base mine theirs)
  (flet ((edit (text)
           (let* ((head (or (mismatch base text) (length base)))
                  (tail (min (- (min (length base) (length text)) head)
                             (- (length base) (or (mismatch base text :from-end t) 0)))))
             (list head (- (length base) tail) (subseq text head (- (length text) tail))))))
    (destructuring-bind (first second) (sort (list (edit mine) (edit theirs)) #'< :key #'first)
      (cond ((equal first second) mine)
            ((<= (second first) (first second))
             (source:splice (source:splice base (first second) (second second) (third second))
                            (first first) (second first) (third first)))))))

;;; Reading code as it is typed

(defun name-char-p (char) (not (find char '(#\Space #\Newline #\Tab #\Return #\( #\) #\" #\' #\` #\, #\;))))

(defun name-at (text position)
  (let ((start (1+ (or (position-if-not #'name-char-p text :end position :from-end t) -1)))
        (end (or (position-if-not #'name-char-p text :start position) (length text))))
    (when (and (< start end) (eql 0 (search "#:" text :start2 start :end2 end))) (incf start 2))
    (values (subseq text start end) start end)))

(defun open-lists (text position)
  (let ((at (or (loop for from = position then line
                      for line = (search (format nil "~%(") text :end2 from :from-end t)
                      while line return (1+ line))
                0))
        (stack nil))
    (loop while (< at position) do
      (case (char text at)
        (#\\ (incf at))
        (#\; (setf at (or (position #\Newline text :start at) position)))
        ((#\" #\|)
         (let ((close (char text at)) (start at))
           (loop do (incf at)
                    (when (>= at position) (return-from open-lists (values stack start)))
                    (case (char text at) (#\\ (incf at)))
                 until (and (char= close (char text at)) (char/= #\\ (char text (1- at)))))))
        (#\( (push at stack))
        (#\) (pop stack)))
      (incf at))
    (values stack nil)))

(defun find-name (text package)
  (let* ((text (string-upcase text)) (colon (position #\: text)) (*package* (or package (find-package :cl-user)))
         (home (cond ((null colon) *package*) ((zerop colon) (find-package :keyword)) (t (find-package (subseq text 0 colon))))))
    (when (and home (plusp (length text)))
      (find-symbol (string-left-trim ":" (subseq text (or colon 0))) home))))

(defun package-at (text position) (ignore-errors (source:package-before text position)))

(defun lambda-list (symbol)
  #+sbcl (and symbol (fboundp symbol) (sb-introspect:function-lambda-list symbol)))

(defparameter *bodies*
  '(("let" . 1) ("let*" . 1) ("flet" . 1) ("labels" . 1) ("macrolet" . 1) ("symbol-macrolet" . 1) ("lambda" . 1) ("block" . 1)
    ("catch" . 1) ("eval-when" . 1) ("unwind-protect" . 1) ("progn" . 0) ("progv" . 2) ("locally" . 0) ("multiple-value-call" . 1)
    ("multiple-value-prog1" . 1) ("handler-case" . 1) ("restart-case" . 1) ("case" . 1) ("ecase" . 1) ("typecase" . 1)
    ("etypecase" . 1) ("destructuring-bind" . 2) ("multiple-value-bind" . 2)))

(defun body-position (name package)
  (let ((symbol (find-name name package)) (plain (string-downcase (subseq name (1+ (or (position #\: name :from-end t) -1))))))
    (cond ((cdr (assoc plain *bodies* :test #'equal)))
          ((uiop:string-prefix-p "def" plain) 0)
          ((and symbol (macro-function symbol)) (position '&body (remove '&optional (lambda-list symbol))))
          ((uiop:string-prefix-p "with-" plain) 1))))

(defun next-item (text from limit)
  (let ((at (position-if-not (lambda (c) (find c '(#\Space #\Tab))) text :start from :end limit)))
    (when (and at (not (find (char text at) '(#\Newline #\;)))) at)))

(defun items-between (text from limit)
  (loop for form in (ignore-errors (source:read-tree (subseq text from limit) :partial t))
        count (< (+ from (source:form-end form)) limit)))

(defun operator-of (text list)
  (multiple-value-bind (name start end) (name-at text (1+ list))
    (when (and (= start (1+ list)) (plusp (length name))) (values name end))))

(defun indentation (text position &key (package (package-at text position)))
  (multiple-value-bind (lists string) (open-lists text position)
    (let ((list (first lists)))
      (cond (string nil)
            ((null list) 0)
            (t (let ((column (source:column-of text list)))
                 (multiple-value-bind (name end) (operator-of text list)
                   (let ((body (and name (body-position name package)))
                         (outer (and (second lists) (operator-of text (second lists))))
                         (third (and (third lists) (operator-of text (third lists)))))
                     (cond ((and (plusp list) (find (char text (1- list)) "'`")) (1+ column))
                           ((null name) (1+ column))
                           ((and (null outer) (member third '("flet" "labels" "macrolet") :test #'equal)) (+ 2 column))
                           ((member outer '("handler-case" "restart-case") :test #'equal) (+ 2 column))
                           ((and (null outer) (member third '("let" "let*" "do" "do*") :test #'equal)) (1+ column))
                           (body (if (< (items-between text end position) body) (+ 4 column) (+ 2 column)))
                           (t (let ((first (next-item text end (min position (or (position #\Newline text :start end) (length text))))))
                                (if first (source:column-of text first) (1+ column)))))))))))))

(defun indent-lines (buffer from to)
  (loop for row from from to to
        for start = (ed:line-start buffer row)
        for end = (or (position-if-not (lambda (c) (find c '(#\Space #\Tab))) (ed:text buffer) :start start :end (ed:line-end buffer row))
                      (ed:line-end buffer row))
        for column = (indentation (ed:text buffer) start)
        when (and column (/= column (- end start)) (or (= from to) (< end (ed:line-end buffer row))))
          do (let ((caret (ed:caret buffer)))
               (ed:replace-range buffer start end (make-string column :initial-element #\Space))
               (let ((point (if (<= caret end) (if (< caret start) caret (+ start column)) (+ caret (- column (- end start))))))
                 (ed:select-range buffer point point)))))

;;; Names across the project

(defclass match ()
  ((path :initarg :path :reader match-path)
   (start :initarg :start :reader match-start)
   (end :initarg :end :reader match-end)
   (line :initarg :line :reader match-line)
   (text :initarg :text :reader match-text)))

(defmethod print-object ((match match) stream)
  (print-unreadable-object (match stream :type t) (format stream "~A:~D" (file-namestring (match-path match)) (match-line match))))

(defun matches-in (path text ranges)
  (let ((buffer (ed:make-buffer text)))
    (loop for (start . end) in ranges for row = (ed:line-index buffer start)
          collect (make-instance 'match :path path :start start :end end :line (1+ row)
                                        :text (string-trim " " (subseq text (ed:line-start buffer row) (ed:line-end buffer row)))))))

(defun current-texts (project)
  (loop for (path . text) in (project-texts project) for buffer = (gethash (namestring path) (project-buffers project))
        collect (cons path (if buffer (ed:text buffer) text))))

(defun bare-name (name)
  (cond ((uiop:string-prefix-p "#:" name) (subseq name 2))
        ((uiop:string-prefix-p ":" name) nil)
        (t (subseq name (1+ (or (position #\: name :from-end t) -1))))))

(defun name-ranges (text name)
  (let ((ranges nil))
    (labels ((visit (form)
               (if (and (typep form 'source:atom-form) (null (source:form-items form)))
                   (let* ((word (source:form-text text form)) (bare (bare-name word)))
                     (when (and bare (string-equal bare name))
                       (push (cons (- (source:form-end form) (length bare)) (source:form-end form)) ranges)))
                   (mapc #'visit (source:form-items form)))))
      (mapc #'visit (source:read-tree text :partial t)))
    (nreverse ranges)))

(defgeneric uses (project name)
  (:method ((project project) name)
    (loop for (path . text) in (current-texts project) append (matches-in path text (name-ranges text (bare-name name))))))

(defgeneric search-project (project text)
  (:method ((project project) wanted)
    (unless (equal "" wanted)
      (loop for (path . text) in (current-texts project)
            append (matches-in path text (loop for at = (search wanted text :test #'char-equal)
                                                 then (search wanted text :start2 (+ at (length wanted)) :test #'char-equal)
                                               while at collect (cons at (+ at (length wanted)))))))))

(defgeneric find-definitions (project name &optional package)
  (:method ((project project) name &optional package)
    (or (loop for (path . text) in (current-texts project)
              append (matches-in path text (loop for definition in (source:definitions text)
                                                 when (string-equal (bare-name name) (princ-to-string (source:definition-name definition)))
                                                   collect (cons (source:definition-start definition) (source:definition-end definition)))))
        (image-definitions (find-name name package)))))

(defun image-definitions (symbol)
  #+sbcl
  (when symbol
    (remove-duplicates
     (loop for kind in '(:function :macro :generic-function :method :class :structure :condition :variable :constant)
           append (loop for source in (ignore-errors (sb-introspect:find-definition-sources-by-name symbol kind))
                        for path = (ignore-errors (probe-file (sb-introspect:definition-source-pathname source)))
                        for text = (and path (read-text path))
                        for form = (and text (nth (or (first (sb-introspect:definition-source-form-path source)) 0)
                                                  (source:read-tree text :partial t)))
                        when form append (matches-in path text (list (cons (source:form-start form) (source:form-end form))))))
     :key (lambda (match) (cons (match-path match) (match-start match))) :test #'equal :from-end t)))

(defgeneric completions (project text position)
  (:method (project text position)
    (multiple-value-bind (prefix start) (name-at text position)
      (let* ((prefix (string-downcase (subseq prefix 0 (min (length prefix) (- position start)))))
             (package (package-at text position)) (colon (position #\: prefix :from-end t))
             (home (if (and colon (plusp colon))
                       (let ((*package* (or package *package*))) (find-package (string-upcase (string-right-trim ":" (subseq prefix 0 colon)))))
                       package))
             (names nil))
        (flet ((add (name) (when (and (< (length prefix) (length name)) (uiop:string-prefix-p prefix name)) (pushnew name names :test #'equal))))
          (unless (equal "" prefix)
            (cond ((eql 0 colon)
                   (let ((operator (first (open-lists text position))))
                     (when operator
                       (dolist (item (member '&key (lambda-list (find-name (or (operator-of text operator) "") package))))
                         (unless (member item lambda-list-keywords)
                           (let ((name (if (consp item) (first item) item)))
                             (add (format nil ":~(~A~)" (if (consp name) (first name) name)))))))))
                  (colon (when home
                           (do-external-symbols (symbol home)
                             (add (format nil "~A~(~A~)" (subseq prefix 0 (1+ colon)) symbol)))))
                  (t (when home (do-symbols (symbol home) (add (string-downcase symbol))))
                     (when project
                       (loop for (nil . text) in (current-texts project)
                             do (dolist (definition (source:definitions text))
                                  (add (string-downcase (princ-to-string (source:definition-name definition)))))))))))
        (values (sort names (lambda (a b) (if (= (length a) (length b)) (string< a b) (< (length a) (length b)))))
                start)))))

(defun siblings-at (text position)
  (labels ((inside (forms)
             (let ((form (find-if (lambda (f) (and (source:form-items f) (< (source:form-start f) position (source:form-end f)))) forms)))
               (if form (inside (source:form-items form)) forms))))
    (inside (source:read-tree text :partial t))))
(defun form-after (text position)
  (find-if (lambda (form) (> (source:form-end form) position)) (siblings-at text position)))
(defun form-before (text position)
  (find-if (lambda (form) (< (source:form-start form) position)) (siblings-at text position) :from-end t))
(defun selected-definition (text position)
  (find-if (lambda (definition) (<= (source:definition-start definition) position (source:definition-end definition)))
           (source:definitions text)))

(defun operator-at (text position)
  (loop for list in (open-lists text position) for name = (operator-of text list)
        for symbol = (and name (find-name name (package-at text position)))
        when (and symbol (fboundp symbol)) return symbol))

(defun call-text (symbol)
  (labels ((show (item)
             (typecase item
               (cons (format nil "(~{~A~^ ~})" (loop for rest = item then (cdr rest) while (consp rest) collect (show (car rest)))))
               (keyword (format nil ":~(~A~)" item))
               (symbol (string-downcase item))
               (t (prin1-to-string item)))))
    (show (cons symbol (lambda-list symbol)))))

(defclass rename-definition (change)
  ((old :initarg :old) (new :initarg :new)))

(defmethod change-label ((change rename-definition))
  (format nil "Rename ~A to ~A" (slot-value change 'old) (slot-value change 'new)))

(defmethod changes ((change rename-definition))
  (with-slots (project old new) change
    (unless (and (plusp (length new)) (every #'name-char-p new) (not (find #\: new))) (error "~S cannot name a definition" new))
    (when (loop for (nil . text) in (project-texts project)
                thereis (find new (source:definitions text) :test #'string-equal
                                                           :key (lambda (d) (princ-to-string (source:definition-name d)))))
      (error "~A is already defined" new))
    (loop for (path . text) in (project-texts project)
          collect (list path text
                        (loop with result = text for (start . end) in (reverse (name-ranges text (bare-name old)))
                              do (setf result (source:splice result start end new))
                              finally (return result))))))
