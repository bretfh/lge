(defpackage #:lisp-graphics/ui/style
  (:use #:cl)
  (:local-nicknames (#:w #:lisp-graphics/ui/widget) (#:rt #:lisp-graphics/ui/runtime))
  (:export #:stylesheet #:styled #:resolve-tree #:values-of #:source-of #:name-of
           #:computed-style #:explain-style #:*preview* #:*inspect* #:properties))
(in-package #:lisp-graphics/ui/style)

;; Rules are data. Neither loading a design nor resolving its style runs Lisp.
(defstruct rule selector path weight declarations)
(defstruct sheet rules)
(defstruct appearance name classes sheet inline values origins ancestors rules states)
(defvar *preview* nil "Optional function mapping a node name to simulated states in the inspector.")
(defvar *inspect* nil "Optional callback receiving each resolved widget, including passive parts.")
(defparameter *inherited* '(:font-size :font-family :font-weight :font-style :color :text-align))
(defparameter *properties*
  '((:background-color . :color) (:color . :color) (:border-color . :color)
    (:border-radius . :px) (:border-width . :px) (:font-family . :family)
    (:font-size . :size) (:font-style "normal" "italic")
    (:font-weight "normal" "bold" "400" "700") (:text-align "left" "center" "right")
    (:width . :dimension) (:height . :dimension) (:gap . :px) (:padding . :px)
    (:align-items "stretch" "start" "center" "end" "flex-start" "flex-end")
    (:justify-content "start" "center" "end" "flex-start" "flex-end")
    (:display "flex") (:flex-direction "row" "column")))
(defun properties () (mapcar #'car *properties*))

(defun words (text &optional (sep #\Space))
  (remove "" (uiop:split-string text :separator (list sep)) :test #'equal))
(defun pixels (value)
  (let ((v (if (stringp value)
               (parse-integer value :end (if (uiop:string-suffix-p value "px")
                                             (- (length value) 2) (length value))) value)))
    (unless (typep v '(integer 0 32768)) (error "Expected a nonnegative pixel length"))
    v))
(defun parse-value (key value)
  (let ((kind (cdr (assoc key *properties*))))
    (case kind
      (:color
       (cond ((equal value "transparent") :transparent)
             ((typep value '(unsigned-byte 24)) value)
             ((and (stringp value) (= (length value) 7) (char= #\# (char value 0))
                   (every (lambda (c) (digit-char-p c 16)) (subseq value 1)))
              (parse-integer value :start 1 :radix 16))
             (t (error "Expected #RRGGBB or transparent"))))
      (:px (pixels value))
      (:size (the (integer 1 512) (pixels value)))
      (:dimension (if (equal value "grow") :grow (pixels value)))
      (:family (unless (and (stringp value) (<= 1 (length value) 160)) (error "Expected a font name")) value)
      (otherwise
       (unless (and kind (member value kind :test #'equal))
         (error "Unsupported ~A value ~S" key value))
       (cond ((equal value "flex-start") :start) ((equal value "flex-end") :end)
             (t (intern (string-upcase value) :keyword)))))))

(defun declarations (properties)
  (unless (and (listp properties) (evenp (length properties))) (error "Incomplete style declaration"))
  (loop for (key value) on properties by #'cddr
        collect (cons key (handler-case (parse-value key value)
                            (error (e) (error "~A ~S — ~A" key value e))))))

(defun parse-part (part)
  (loop with at = 0 while (< at (length part))
        for prefix = (when (find (char part at) ".#:") (prog1 (char part at) (incf at)))
        for end = (or (position-if (lambda (c) (find c ".#:")) part :start at) (length part))
        for key = (subseq part at end)
        do (unless (or (and (null prefix) (equal key "*"))
                       (and (plusp (length key))
                            (every (lambda (c) (or (alphanumericp c) (find c "-_"))) key)))
             (error "Invalid selector ~S" part))
           (when (and (eql prefix #\:)
                      (not (member key '("hover" "focus" "focus-visible" "active" "disabled" "selected")
                                   :test #'equal)))
             (error "Unsupported state ~A" key))
           (setf at end)
        collect (cons prefix key)))

(defun compile-rule (selector props)
  (let ((path (reverse (mapcar #'parse-part (words selector)))))
    (unless path (error "Empty selector"))
    (make-rule :selector selector :path path :declarations props
               :weight (loop for part in path sum
                         (loop for (type . name) in part sum
                           (case type (#\# 1000000) ((#\. #\:) 1000)
                             (otherwise (if (equal name "*") 0 1))))))))

(defun stylesheet (&rest forms)
  "Compile LASS rule lists into a reusable stylesheet. Select by role, class,
ID, descendant, state or comma-separated group. Unsupported values signal an error."
  (make-sheet
   :rules (stable-sort
           (loop for (selector . body) in forms
                 for props = (handler-case (declarations body)
                               (error (e) (error "Rule ~S — ~A" selector e)))
                 append (loop for s in (words selector #\,) collect (compile-rule (string-trim " " s) props)))
           #'< :key #'rule-weight)))

(defun derive (node props children appearance)
  (make-instance (class-of node) :tag (w:node-tag node) :props props
                 :children children :appearance appearance
                                 :origin (w:node-origin node)))

(defun styled (node &key name class stylesheet style)
  "Attach a style identity, classes, a scoped stylesheet or local declarations
to a widget without changing its control ID, event binding or children."
  (if (or name class stylesheet style)
      (derive node (w:node-props node) (w:node-children node)
              (make-appearance :name (or name (w:widget-id node))
                               :classes (when class (words class))
                               :sheet stylesheet :inline (declarations style)))
      node))

(defun values-of (node)
  (when (w:node-appearance node) (appearance-values (w:node-appearance node))))
(defun source-of (node key)
  (when (w:node-appearance node) (getf (appearance-origins (w:node-appearance node)) key)))
(defun name-of (node)
  (or (and (w:node-appearance node) (appearance-name (w:node-appearance node))) (w:widget-id node)))
(defun computed-style (host id)
  "Return the resolved declarations for visible control ID in HOST."
  (let ((item (rt:target host id)))
    (when item (copy-list (values-of (rt:entry-node item))))))
(defun explain-style (host id property)
  "Return the winning selector and resolved value for a visible property."
  (let ((item (rt:target host id)))
    (when item (let ((node (rt:entry-node item)))
                 (values (source-of node property) (getf (values-of node) property))))))

(defun fits (node part)
  (let ((a (w:node-appearance node)))
    (loop for (type . term) in part always
      (case type
        (#\# (equal term (appearance-name a)))
        (#\. (member term (appearance-classes a) :test #'equal))
        (#\: (member term (appearance-states a) :test #'equal))
        (otherwise (or (equal term "*") (string-equal term (rt:widget-role node))
                       (string-equal term (w:node-tag node))))))))
(defun matches (node path ancestors)
  (and (fits node (first path))
       (loop with rest = ancestors for part in (cdr path)
             do (loop while (and rest (not (fits (first rest) part))) do (pop rest))
             always (pop rest))))

(defun states (app node)
  (let ((id (w:widget-id node)))
    (or (and *preview* (funcall *preview* (name-of node)))
        (append (when (rt::control-disabled node) '("disabled"))
                (when (eq (rt::control-style node) :selected) '("selected"))
                (when (and id (equal id (rt:app-focus app))) '("focus" "focus-visible"))
                (when (and id (equal id (rt:app-hover app))) '("hover"))
                (when (and id (equal id (rt:app-active app))) '("active"))))))

(defun resolve-one (app node parent)
  (let* ((base (w:node-appearance node))
         (a (if base (copy-appearance base) (make-appearance :name (w:widget-id node))))
         (p (and parent (w:node-appearance parent)))
         (own (when (appearance-sheet a) (sheet-rules (appearance-sheet a))))
         (rules (cond ((not p) own) ((not own) (appearance-rules p))
                      (t (stable-sort (append (appearance-rules p) (copy-list own)) #'< :key #'rule-weight))))
         (ancestors (when p (cons parent (appearance-ancestors p))))
         (props (copy-list (w:node-props node)))
         (copy (derive node props nil a))
         (values nil) (origins nil))
    (setf (appearance-states a) (states app node)
          (appearance-ancestors a) ancestors (appearance-rules a) rules)
    (flet ((put (key value source)
             (setf (getf values key) value (getf origins key) source)))
      (when p
        (dolist (key *inherited*)
          (when (and (source-of parent key)
                     (not (and (eq key :color) (member (rt:widget-role node) '(:button :field)))))
            (put key (getf (values-of parent) key) (source-of parent key)))))
      (dolist (rule rules)
        (when (matches copy (rule-path rule) ancestors)
          (loop for (k . v) in (rule-declarations rule) do (put k v (rule-selector rule)))))
      (loop for (k . v) in (appearance-inline a) do (put k v :inline)))
    (setf (appearance-values a) values (appearance-origins a) origins)
    (loop for (key prop) in '((:width w::w) (:height w::h) (:gap w::gap) (:padding w::pad)
                              (:align-items w::align) (:justify-content w::justify)
                              (:flex-direction w::dir) (:color w::fg) (:background-color w::bg))
          for v = (getf values key) when v do
            (setf (getf props prop) (unless (eq v :transparent) v)))
    (when *inspect* (funcall *inspect* copy))
    copy))

(defun resolve-tree (app node &optional parent)
  "Resolve per host before layout. Preserve unstyled widget identity and
carry the same ancestor context into separately arranged virtual rows."
  (let* ((active (or (w:node-appearance node) (and parent (w:node-appearance parent))))
         (out (if active (resolve-one app node parent) node))
         (children (w:node-children node)))
    (when children
      (let ((kids (mapcar (lambda (c) (resolve-tree app c out)) children)))
        (cond (active (setf (slot-value out 'w::children) kids))
              ((not (every #'eq kids children))
               (setf out (derive node (w:node-props node) kids nil))))))
    out))
