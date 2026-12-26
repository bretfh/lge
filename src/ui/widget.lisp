(defpackage #:lisp-graphics/ui/widget
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data) (#:p #:lisp-graphics/ui/property)
                    (#:registry #:lisp-graphics/gl/registry))
  (:documentation "Declare widgets. One list of properties gives a widget its
constructor, its readers, its entry in the registry and its fields in the
inspector.

DEFWIDGET takes a bare name or (NAME :TYPE :DEFAULT :UNIT :CHOICES :HELP) for
each property. The constructor accepts those, the shared properties below and
:CHILDREN, and refuses any other. A widget that names a message with ON can be
pressed. :POINTER :NONE lets a press through to what is behind.

DIR, GAP, PAD, W, H, ALIGN, JUSTIFY, BG and FG are the short forms of the style
properties of the same meaning. A stylesheet rule overrides them.")
  (:export #:defwidget #:widgets #:props-of #:own-props-of #:reader-of #:property-of
           #:declaredp #:sharedp #:+props+
           #:node #:nodep #:node-tag #:node-props #:node-children #:node-appearance #:node-origin #:prop
           #:dress #:node-values #:node-text #:prop-values
           #:widget-id #:widget-dir #:widget-gap #:widget-pad #:widget-w
           #:widget-h #:widget-align #:widget-justify #:widget-bg #:widget-fg
           #:widget-on #:widget-arg #:widget-pointer
           #:box #:label #:image
           #:label-text #:label-size #:label-wrap
           #:image-pass #:image-region))
(in-package #:lisp-graphics/ui/widget)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *shared*
    (mapcar #'p:make-property
            '((id :type (or null string) :help "Identifies the control between frames.")
              (dir :type (member nil :row :column) :help "The direction children are laid in.")
              (gap :type (or null (real 0)) :unit :px :help "Space between children.")
              (pad :type (or null (real 0)) :unit :px :help "Space inside the edges.")
              (w :type t :unit :px :help "Width, or :GROW to share the space left over.")
              (h :type t :unit :px :help "Height, or :GROW to share the space left over.")
              (align :type (member nil :start :center :end :stretch) :help "Placement across the direction.")
              (justify :type (member nil :start :center :end :space-between :space-around :space-evenly) :help "Placement along the direction.")
              (bg :type t :unit :color :help "Background color.")
              (fg :type t :unit :color :help "Text color.")
              (on :type t :help "The message sent on activation.")
              (arg :type t :help "The value sent with it.")
              (pointer :type (member nil :none :take) :help "Whether it can be pressed."))))
  (defparameter +props+ (mapcar #'p:property-name *shared*))
  (defun sharedp (prop) (and (find (symbol-name prop) +props+ :key #'symbol-name :test #'string=) t)))

(defvar *widgets* (d:table))

(defclass node ()
  ((tag :initarg :tag :reader node-tag)
   (props :initarg :props :reader node-props)
   (appearance :initarg :appearance :initform nil :reader node-appearance)
   (values :initarg :values :initform nil)
   (origin :initarg :origin :initform nil)
   (children :initarg :children :reader node-children))
  (:documentation "A widget in a view. Layout and paint read its resolved style."))

(defgeneric node-origin (node)
  (:method ((node node)) (or (slot-value node 'origin) node)))
(defgeneric node-text (node)
  (:documentation "The words a widget draws itself, or NIL.")
  (:method ((node node)) nil))

(defun nodep (x) (typep x 'node))
(defun prop (node name) (getf (node-props node) name))

(defmacro shared-readers ()
  `(progn
     ,@(loop for p in +props+
             collect `(defun ,(intern (format nil "WIDGET-~A" p)) (node) (prop node ',p)))))
(shared-readers)

(defgeneric prop-values (node values)
  (:documentation "Write the style a widget's own properties ask for into VALUES.")
  (:method ((node node) values)
    (macrolet ((put (reader &rest names)
                 `(let ((given (,reader node))) (when given (setf ,@(loop for name in names append `((p:value values ,name) given)))))))
      (put widget-dir :flex-direction)
      (put widget-gap :row-gap :column-gap)
      (put widget-pad :padding-top :padding-right :padding-bottom :padding-left)
      (put widget-w :width)
      (put widget-h :height)
      (put widget-align :align-items)
      (put widget-justify :justify-content)
      (put widget-bg :background-color)
      (put widget-fg :color))
    values))

(defvar *plain*
  (let ((values (map 'vector #'p:property-default (p:longhands))))
    (setf (p:value values :align-items) :start (p:value values :font-size) nil)
    values))
(defun node-values (node)
  "The style layout and paint use, from the resolver or from the widget's own properties."
  (or (slot-value node 'values)
      (setf (slot-value node 'values)
            (prop-values node (replace (p:make-values) *plain*)))))

(defun register (tag props)
  (d:keep! *widgets* tag props)
  (registry:changed :widget tag)
  tag)
(defun widgets () (sort (d:keys (d:all *widgets*)) #'string<))
(defun declaredp (tag) (and (d:at (d:all *widgets*) tag) t))
(defun declared (tag)
  (or (d:at (d:all *widgets*) tag)
      (error "no widget called ~a is declared; there are ~{~a~^ ~}" tag (widgets))))
(defun props-of (tag) (mapcar #'p:property-name (declared tag)))
(defun own-props-of (tag) (nthcdr (length +props+) (props-of tag)))
(defun property-of (tag name) (find name (declared tag) :key #'p:property-name :test #'string-equal))

(defun reader-of (tag prop)
  (if (sharedp prop)
      (intern (format nil "WIDGET-~A" prop) (find-package '#:lisp-graphics/ui/widget))
      (p:property-reader (property-of tag prop))))

(defmethod p:properties ((tag string)) (mapcar #'p:describe-property (declared tag)))
(defmethod p:properties ((node node)) (p:properties (node-tag node)))
(defmethod p:properties ((name symbol))
  (cond ((and (find-class name nil) (subtypep name 'node) (declaredp (string-downcase name))) (p:properties (string-downcase name)))
        ((find-class name nil) (p:properties (find-class name)))
        (t (error "~S names no widget or component" name))))

(defgeneric dress (node &key class stylesheet style)
  (:documentation "Give a new widget its classes, stylesheet and own declarations."))

(defmacro defwidget (name &rest own)
  "Declare NAME as a widget with OWN properties, each a name or (NAME :TYPE :DEFAULT :UNIT :CHOICES :HELP).
A string before them documents its constructor.
NAME may be (NAME PARENT) to add to the properties and behavior of another widget. Its constructor also takes
:WIDTH, :HEIGHT, :CLASS, :STYLESHEET, :STYLE and :CHILDREN."
  (destructuring-bind (name &optional (parent 'node)) (if (consp name) name (list name))
    (let* ((tag (string-downcase (symbol-name name))) (help (when (stringp (first own)) (pop own)))
           (typed (loop for form in own for (p . options) = (if (consp form) form (list form))
                        collect (list* p :reader (intern (format nil "~A-~A" name p)) options)))
           (names (mapcar #'first typed)) (all (append (get parent 'forms) typed))
           (style (or (first (find 'style all :key #'first :test #'string-equal)) 'style)))
      (dolist (p names)
        (when (sharedp p)
          (error "widget ~a declares ~a, which every widget already carries. ~
                  Drop it, or name it something this vocabulary has not got" tag p)))
      `(progn
         (eval-when (:compile-toplevel :load-toplevel :execute)
           (defclass ,name (,parent) ())
           (setf (get ',name 'forms) ',all))
         (register ,tag (append *shared* (list ,@(loop for form in all collect `(p:make-property ',form)))))
         (defun ,name (&key ,@+props+
                         ,@(loop for (p . options) in all
                                 collect (if (getf options :default) (list p `',(getf options :default)) p))
                         children width height class stylesheet ,@(unless (find style all :key #'first) (list style)))
           ,@(when help (list help))
           (when width (setf w width))
           (when height (setf h height))
           (let ((declarations (when (consp ,style) (shiftf ,style nil))))
             ,@(loop for (p . options) in all
                     when (getf options :type) collect `(p:check-property (property-of ,tag ',p) ',name ,p))
             (let ((node (make-instance ',name :tag ,tag :children children
                                               :props (list ,@(loop for p in (append +props+ (mapcar #'first all)) append (list `',p p))))))
               (if (or class stylesheet declarations) (dress node :class class :stylesheet stylesheet :style declarations) node))))
         ,@(loop for (p nil reader) in typed collect `(defun ,reader (node) (prop node ',p)))
         ',name))))

(defwidget box)
(defmethod prop-values :after ((node box) values)
  (unless (widget-align node) (setf (p:value values :align-items) :start)))
(defwidget label (text :help "What it says.") (size :unit :px :help "The height of a line.") (wrap :type boolean :help "Break lines to fit."))
(defwidget image (pass :help "The pass that draws it.") (region :help "The part of the texture to show, as U0 V0 U1 V1."))

(defmethod node-text ((node label)) (or (label-text node) ""))
(defmethod prop-values ((node label) values)
  (call-next-method)
  (when (label-size node) (setf (p:value values :font-size) (label-size node)))
  (when (label-wrap node) (setf (p:value values :white-space) :normal))
  values)
