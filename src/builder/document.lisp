(defpackage #:lisp-graphics/builder
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui) (#:source #:lisp-graphics/source))
  (:documentation "Design data and source generation. Applications load only their generated UI.")
  (:import-from #:lisp-graphics/ui #:composite)
  (:export #:read-view #:update-view #:new-design #:validate-design #:read-design #:write-design #:find-control
           #:edit-design #:edit-rule #:make-layer #:composite #:view-source #:view-classes #:view-forms #:legacy-package
           #:design-view #:register-control #:control-kinds #:walk-controls #:layer-kinds))
(in-package #:lisp-graphics/builder)

(defvar *controls* nil)

(defun register-control (kind renderer &key (label ""))
  "Register a trusted design-time function of (NODE DESIGN) returning a Lisp
form for an ordinary UI widget. Supply its runtime dependencies in the app.
The designer uses LABEL as the initial text. No constructor is needed at run time."
  (check-type kind keyword)
  (check-type renderer function)
  (when (member kind '(:column :row :picture :button :label :field))
    (error "Built-in control ~S" kind))
  (setf (getf *controls* kind) (cons renderer label))
  kind)

(defun control-kinds ()
  "The current palette, including controls installed by project tools."
  (append '(:button :label :field :row :column :picture)
          (loop for tail on *controls* by #'cddr collect (car tail))))

(defun layer-kinds ()
  "Kinds accepted by MAKE-LAYER."
  '(:rectangle :ellipse :brush :path))

(defun make-layer (kind name &key (x 0) (y 0) (width 48) (height 32) (color #x70dcca))
  "Create a positioned art layer. Paths and brush marks use local coordinates."
  (list :kind kind :id name :x x :y y :width width :height height :color color
        :visible t :locked nil :opacity 100 :blend :normal :marks nil :clip nil))

(defun new-design (&key (name "Example") (template :application))
  "Create a design with a working action. :ART includes a linked illustration."
  (let ((art (member template '(:art :illustration))))
    (list :version 1 :name name :width 320 :height 180
          :layers (if art (sunset-layers)
                      (unless (eq template :window)
                        (list (make-layer :rectangle "Paper" :width 320 :height 180 :color #xfff3de))))
          :bindings nil
          :styles '(("#main" :color "#30304c" :background-color "#fff3de"
                     :text-align "center")
                    ("#title" :font-family "Serif" :font-size "32px" :font-weight "bold")
                    (".primary" :background-color "#373961" :color "#fffaf0"
                     :border-radius "20px" :font-size "15px" :font-weight "bold")
                    (".primary:hover" :background-color "#555887")
                    (".primary:active" :background-color "#252743"))
          :root (list :kind :column :id "main" :align :center :justify :center :gap 10 :padding 18 :width :grow :height :grow
                      :children (append (when art (list '(:kind :picture :id "art" :height 200 :width :grow)))
                                        (list (list :kind :label :id "title" :text name :width :grow :height 50)
                                              '(:kind :button :id "start" :text "Start" :action "start"
                                                :class "primary" :width 182 :height 42)))))))

(defun sunset-layers ()
  "Starter artwork. Each part can be moved or repainted independently."
  (flet ((ink (name marks)
           (let ((layer (make-layer :path name)))
             (setf (getf layer :marks) marks)
             layer)))
    (list (make-layer :rectangle "Dusk" :width 320 :height 180 :color #x343763)
          (ink "Stars" '((#xffe5bd 1 44 25) (#xffe5bd 1 54 49) (#xfffff1 2 89 17)
                         (#xffecde 1 120 37) (#xfffff1 1 290 28) (#xffecde 1 152 13)))
          (make-layer :ellipse "Sun" :x 177 :y 24 :width 100 :height 100 :color #xffbd80)
          (ink "Clouds" '((#xcf8893 5 115 68 179 68) (#xf29c8e 3 148 74 208 74)
                          (#xed9183 3 244 54 298 54) (#xffb98b 1 268 59 319 59)))
          (ink "Ridge" '((#x535284 49 -12 81 34 99 87 80 135 112 156 119 196 132)
                         (#x202d50 55 -8 61 38 88 79 103 115 126)
                         (#x202d50 43 258 126 303 99 328 85)))
          (make-layer :rectangle "Water" :y 108 :width 320 :height 72 :color #x27546b)
          (ink "Reflection" '((#xe09176 3 184 111 265 111) (#xffcc8b 3 193 118 244 118)
                              (#xec9980 1 206 124 255 124) (#xffcc8b 3 210 131 234 131)
                              (#xec9980 1 221 139 242 139) (#xe09176 1 211 149 226 149)
                              (#x427182 1 24 120 112 120) (#x427182 1 75 134 138 134)
                              (#x427182 1 267 155 314 155) (#x427182 1 51 161 120 161))))))

(defun walk-controls (design function)
  "Visit each control with its parent and depth, in layout order."
  (labels ((visit (node parent depth)
             (funcall function node parent depth)
             (dolist (child (getf node :children)) (visit child node (1+ depth)))))
    (visit (getf design :root) nil 0)))

(defun find-control (design id)
  "Return a node and its containing layout. Signal an error on stale selection."
  (walk-controls design (lambda (node parent depth)
                          (declare (ignore depth))
                          (when (equal (getf node :id) id)
                            (return-from find-control (values node parent)))))
  (error "Unknown control ~S" id))

(defun control-id-p (s)
  (and (stringp s) (<= 1 (length s) 64)
       (every (lambda (c) (or (char<= #\a c #\z) (digit-char-p c) (find c "-_"))) s)))

(defun check-properties (data keys)
  (unless (and (listp data) (evenp (length data))
               (loop for (key value . tail) on data by #'cddr
                     always (and (member key keys) (not (loop for pair on tail by #'cddr
                                                               thereis (eq key (car pair)))))))
    (error "Unexpected or duplicate design property")))

(defun validate-design (design)
  "Check references, types and size limits before rendering an external design."
  (check-properties design '(:version :name :width :height :root :layers :styles :bindings))
  (assert (typep (getf design :bindings) 'boolean))
  (let ((styles (getf design :styles)))
    (assert (<= (length styles) 512))
    (dolist (rule styles)
      (assert (and (consp rule) (stringp (first rule)) (<= 1 (length (first rule)) 256)
                   (<= 3 (length rule) 65))))
    (apply #'ui:stylesheet styles))
  (assert (and (eql (getf design :version) 1) (stringp (getf design :name))
               (typep (getf design :width) '(integer 1 4096))
               (typep (getf design :height) '(integer 1 4096))
               (listp (getf design :layers)) (<= (length (getf design :layers)) 128)))
  (let ((seen (make-hash-table :test #'equal)))
    (walk-controls
     design
     (lambda (n parent depth)
       (let ((kind (getf n :kind)) (id (getf n :id)))
         (check-properties n '(:kind :id :text :action :height :width :gap :padding :children :align :justify :class))
         (let ((class (getf n :class "")))
           (assert (and (stringp class) (<= (length class) 256)
                        (loop for word in (uiop:split-string class)
                              always (or (equal word "") (control-id-p word))))))
         (assert (and (<= depth 32) (< (hash-table-count seen) 1024)
                      (control-id-p id) (not (gethash id seen))) () "Bad or duplicate control ID ~S" id)
         (setf (gethash id seen) t)
         (assert (member kind (control-kinds)) () "Missing control adapter for ~S" kind)
         (unless (member kind '(:column :row)) (assert (and parent (null (getf n :children)))))
         (when (member kind '(:field :button)) (assert (control-id-p (getf n :action))))
         (assert (and (stringp (getf n :text "")) (<= (length (getf n :text "")) 4096)))
         (dolist (k '(:height :width))
           (assert (typep (getf n k) '(or (eql :grow) (integer 1 8192)))))
         (dolist (k '(:padding :gap)) (assert (typep (getf n k 0) '(integer 0 512))))
         (assert (member (getf n :align :stretch) '(:start :center :end :stretch)))
         (assert (member (getf n :justify :start) '(:start :center :end))))))
    (clrhash seen)
    (loop for l in (getf design :layers) for name = (getf l :id) do
      (check-properties l '(:id :kind :x :y :width :height :color :visible :locked :opacity :blend :marks :clip))
      (assert (and (stringp name) (<= 1 (length name) 80) (not (gethash name seen))))
      (setf (gethash name seen) t)
      (assert (and (member (getf l :kind) (layer-kinds))
                   (member (getf l :blend) '(:normal :multiply :screen))
                   (typep (getf l :opacity) '(integer 0 100))
                   (typep (getf l :color) '(unsigned-byte 24))))
      (dolist (key '(:visible :locked :clip)) (assert (typep (getf l key) 'boolean)))
      (dolist (key '(:x :y)) (assert (typep (getf l key) '(integer -8192 8192))))
      (dolist (key '(:width :height)) (assert (typep (getf l key) '(integer 1 8192))))
      (loop for (color size . points) in (getf l :marks) do
        (assert (and (typep color '(or null (unsigned-byte 24))) (typep size '(integer 1 128))
                     points (evenp (length points)) (every (lambda (v) (typep v '(integer -16384 16384))) points))))))
  design)

(defun fresh-id (base occupied)
  (loop for i from 1 for id = (format nil "~A-~D" base i) unless (member id occupied :test #'equal) return id))

(defun insert-at (item items before)
  (let ((at (or (position before items :key (lambda (n) (getf n :id)) :test #'equal) (length items))))
    (append (subseq items 0 at) (list item) (nthcdr at items))))

(defun edit-rule (source selector key value)
  "Edit the last occurrence of SELECTOR on a copy. Clear a value to remove it."
  (let* ((doc (copy-tree source)) (rules (getf doc :styles))
         (rule (find selector rules :key #'car :test #'equal :from-end t)))
    (cond ((equal value "")
           (when rule
             (remf (cdr rule) key)
             (unless (cdr rule) (setf (getf doc :styles) (remove rule rules)))))
          (rule (setf (getf (cdr rule) key) value))
          (t (setf (getf doc :styles) (append rules (list (list selector key value))))))
    (validate-design doc)))

(defun rename-style-id (selector old new)
  (with-output-to-string (out)
    (loop with i = 0 while (< i (length selector)) do
      (let ((c (char selector i)))
        (write-char c out)
        (incf i)
        (when (char= c #\#)
          (let* ((end (or (position-if (lambda (ch) (find ch ".:#, ")) selector :start i)
                          (length selector)))
                 (name (subseq selector i end)))
            (write-string (if (equal name old) new name) out)
            (setf i end)))))))

(defun edit-design (source operation id &rest args)
  "Return a validated copy and the resulting selection. :ADD and :MOVE take
a kind or source ID and optional sibling ID. ID is their destination layout.
:SET takes a property and value. :DELETE removes a subtree."
  (let ((doc (copy-tree source)) (selected id))
    (multiple-value-bind (n parent) (find-control doc id)
      (ecase operation
        (:set (when (member (first args) '(:children :kind)) (error "Use structural operations"))
              (unless (loop for (k) on n by #'cddr thereis (eq k (first args)))
                (nconc n (list (first args) nil)))
              (when (eq (first args) :id)
                (dolist (rule (getf doc :styles))
                  (setf (first rule) (rename-style-id (first rule) id (second args)))))
              (setf (getf n (first args)) (second args) selected (getf n :id)))
        (:delete (unless parent (error "The root is required"))
                 (setf (getf parent :children) (remove n (getf parent :children)) selected (getf parent :id)))
        ((:add :move)
         (unless (member (getf n :kind) '(:column :row)) (error "Choose a row or column"))
         (unless (get-properties n '(:children)) (nconc n (list :children nil)))
         (let ((key (first args)) (before (second args)))
           (flet ((place (child)
                    (setf (getf n :children) (insert-at child (getf n :children) before)
                          selected (getf child :id))))
             (if (eq operation :move)
                 (multiple-value-bind (child owner) (find-control doc key)
                   (unless owner (error "Cannot move the root"))
                   (setf (getf owner :children) (remove child (getf owner :children)))
                   (find-control doc id)
                   (place child))
                 (let* ((ids nil)
                        (label (or (cdr (getf *controls* key)) (string-capitalize key)))
                        (container (member key '(:column :row))))
                   (walk-controls doc (lambda (c p d) (declare (ignore p d)) (push (getf c :id) ids)))
                   (let ((new (fresh-id (string-downcase key) ids)))
                     (place (append (list :kind key :id new :width :grow
                                          :height (cond (container 104) ((eq key :picture) 132) (t 34)))
                                    (if container (list :gap 6 :padding 6 :children nil)
                                        (list :text label :action new))))))))))))
    (values (validate-design doc) selected)))

(defun write-design (design)
  "Serialize a designer document as ordinary, readable Common Lisp data."
  (with-standard-io-syntax
    (let ((*print-pretty* t) (*print-right-margin* 88) (*print-readably* nil))
      (write-to-string (validate-design design)))))

(defun read-forms (text &optional symbols spans (from 0) (to (length text)))
  "Read bounded data and a closed vocabulary of view forms without evaluation.
When requested, index source ranges for preserving hand edits."
  (assert (<= (length text) 16777216))
  (let ((at from) (size to) (count 0))
    (labels ((ch () (when (< at size) (char text at)))
             (spacep () (member (ch) '(#\Space #\Tab #\Return #\Newline)))
             (skip () (loop while (ch) do
                      (cond ((spacep) (incf at))
                            ((and symbols (eql (ch) #\;))
                             (setf at (or (position #\Newline text :start at) size)))
                            (t (return)))))
             (read-item (depth)
               (skip)
               (assert (and (ch) (< depth 256) (< (incf count) 2000000)))
               (let* ((start at) (value (parse-item depth)))
                 (when (and spans (or (consp value) (stringp value)))
                   (setf (gethash value spans) (cons start at)))
                 value))
             (parse-item (depth)
               (case (ch)
                 (#\' (assert symbols) (incf at) (list 'quote (read-item (1+ depth))))
                 (#\( (incf at)
                      (prog1 (loop do (skip) until (eql (ch) #\)) collect (read-item (1+ depth))) (incf at)))
                 (#\" (incf at)
                      (with-output-to-string (out)
                        (loop for c = (ch) do (assert c) (incf at)
                              until (char= c #\") do
                                (when (char= c #\\) (setf c (ch)) (incf at))
                                (write-char c out))))
                 (otherwise
                  (let* ((start at)
                         (word (progn (loop while (and (ch) (not (spacep)) (not (eql (ch) #\)))) do (incf at))
                                      (subseq text start at)))
                         (token (string-upcase word)))
                    (cond ((assoc token symbols :test #'equal) (cdr (assoc token symbols :test #'equal)))
                          ((equal token "NIL") nil) ((equal token "T") t)
                          ((and (plusp (length token)) (char= (char token 0) #\:))
                           (let ((name (subseq token 1)))
                             (or (find-symbol name :keyword)
                                 (and symbols (< count 50000) (control-id-p (string-downcase name))
                                      (intern name :keyword))
                                 (error "Unknown keyword ~A" token))))
                          ((<= 1 (length token) 12) (parse-integer token))
                          (t (error "Invalid token"))))))))
      (loop do (skip) while (ch) collect (read-item 0)))))

(defun read-design (text)
  "Read a legacy design without evaluating Lisp."
  (destructuring-bind (doc) (read-forms text) (validate-design doc)))
