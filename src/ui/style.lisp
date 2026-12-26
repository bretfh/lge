(defpackage #:lisp-graphics/ui/style
  (:use #:cl) (:shadow #:declaration)
  (:local-nicknames (#:w #:lisp-graphics/ui/widget) (#:rt #:lisp-graphics/ui/runtime) (#:p #:lisp-graphics/ui/property)
                    (#:motion #:lisp-graphics/ui/motion))
  (:documentation "Match LASS rules against widgets and work out what each one looks like.")
  (:export #:stylesheet #:styled #:resolve-tree #:values-of #:source-of #:name-of #:classes-of #:states-of
           #:computed-style #:explain-style #:*preview* #:*inspect* #:properties #:default-style
           #:sheet #:sheet-rules #:rule #:rule-selector #:rule-declarations #:rule-index #:rule-host #:rule-path
           #:declaration #:declaration-property #:declaration-text #:declaration-value #:declaration-rule
           #:declaration-shorthand #:declaration-important #:matched #:scoped-rules #:variables-of #:own-variables #:ancestors-of
           #:parse-declarations #:selector-parts #:extra-declarations #:+states+ #:unsupported))
(in-package #:lisp-graphics/ui/style)

(defstruct rule selector path (weight 0) declarations index host sheet)
(defstruct declaration property text value shorthand important rule)
(defstruct sheet rules name)
(defstruct appearance name classes sheet inline ancestors rules states variables matched)
(defvar *preview* nil "Optional function mapping a node name to simulated states in the inspector.")
(defvar *inspect* nil "Optional callback receiving each resolved widget, including passive parts.")
(defparameter +states+ '("hover" "active" "focus" "focus-visible" "disabled" "selected" "checked"))

(define-condition unsupported (error)
  ((rule :initarg :rule) (property :initarg :property) (value :initarg :value) (cause :initarg :cause))
  (:report (lambda (c out)
             (with-slots (rule property value cause) c
               (format out "~@[Rule ~S, ~]~A ~S: ~A" rule property value cause)))))

(defun properties () (mapcar #'p:property-name (p:style-properties)))

(defun variable-name-p (key) (and (symbolp key) (> (length (symbol-name key)) 2) (string= "--" (symbol-name key) :end2 2)))
(defun importance (value)
  (if (and (stringp value) (search "!important" value)) (values (string-right-trim " " (subseq value 0 (search "!important" value))) t) (values value nil)))

(defun longhand-declarations (key value important shorthand host)
  (let ((property (p:find-style-property key)))
    (cond ((variable-name-p key) (list (make-declaration :property key :text value :value value :important important)))
          ((and (null property) (eq host :browser)) (list (make-declaration :property key :text value :value value :important important)))
          ((null property) (error "LGE has no ~(~A~) property. Put the rule in (:browser ...) to use it on web pages" key))
          ((and (not host) (set-difference '(:sdl :browser) (p:property-hosts property)))
           (error "~(~A~) works on ~{~(~A~)~^ and ~} only. Put the rule in (~S ...)" key (p:property-hosts property) (first (p:property-hosts property))))
          ((p:shorthandp property)
           (loop for (name . part) in (p:expand key value) append (longhand-declarations name part important (or shorthand key) host)))
          (t (list (make-declaration :property key :text value :shorthand shorthand :important important
                                     :value (if (p:deferredp value) value (p:read-value property value))))))))

(defun parse-declarations (properties &key host rule)
  (unless (and (listp properties) (evenp (length properties))) (error "Incomplete style declaration"))
  (loop for (key value) on properties by #'cddr
        append (multiple-value-bind (value important) (importance value)
                 (handler-case (longhand-declarations key value important nil host)
                   (error (cause) (error 'unsupported :rule rule :property key :value value :cause cause))))))

(defun words (text &optional (sep #\Space)) (remove "" (uiop:split-string text :separator (list sep)) :test #'equal))

(defun parse-part (part)
  (loop with at = 0 while (< at (length part))
        for prefix = (when (find (char part at) ".#:") (prog1 (char part at) (incf at)))
        for end = (or (position-if (lambda (c) (find c ".#:")) part :start at) (length part))
        for key = (subseq part at end)
        do (unless (or (and (null prefix) (equal key "*"))
                       (and (plusp (length key)) (every (lambda (c) (or (alphanumericp c) (find c "-_"))) key)))
             (error "Invalid selector ~S" part))
           (when (and (eql prefix #\:) (not (member key +states+ :test #'equal))) (error "Unsupported state ~A" key))
           (setf at end)
        collect (cons prefix key)))

(defun selector-parts (selector)
  "The compound selectors of SELECTOR from the last to the first, each with how it relates to the one after it."
  (loop with path = nil with childp = nil
        for word in (words (format nil "~{~A~^ > ~}" (uiop:split-string selector :separator ">")))
        do (if (equal word ">") (setf childp t)
               (progn (when (and childp path) (setf (first (first path)) :child))
                      (push (list :within (parse-part word)) path) (setf childp nil)))
        finally (return (if (or (null path) childp) (error "Empty selector") path))))

(defun weight (path)
  (loop for (nil part) in path sum
    (loop for (type . name) in part sum
      (case type (#\# 1000000) ((#\. #\:) 1000) (otherwise (if (equal name "*") 0 1))))))

(defun selector-texts (form)
  "LASS selectors as strings. (:AND A B) joins, (:OR A B) lists and (A B) nests."
  (cond ((stringp form) (mapcar (lambda (text) (string-trim " " text)) (words form #\,)))
        ((keywordp form) (list (format nil ":~(~A~)" form)))
        ((symbolp form) (list (string-downcase form)))
        ((eq :or (first form)) (mapcan #'selector-texts (rest form)))
        (t (let ((joint (if (eq :and (first form)) "" " ")))
             (reduce (lambda (left right) (loop for a in left append (loop for b in right collect (concatenate 'string a joint b))))
                     (mapcar #'selector-texts (if (eq :and (first form)) (rest form) form)))))))
(defun nested-selector (outer inner)
  (cond ((null outer) inner)
        ((find #\& inner) (format nil (concatenate 'string "~{~A~^" outer "~}") (uiop:split-string inner :separator "&")))
        ((char= #\: (char inner 0)) (concatenate 'string outer inner))
        (t (concatenate 'string outer " " inner))))

(defun rules-of (form index &key outer host)
  (cond ((sheet-p form) (mapcar #'copy-rule (sheet-rules form)))
        ((member (first form) '(:browser :sdl)) (loop for rule in (rest form) append (rules-of rule index :outer outer :host (first form))))
        (t (destructuring-bind (selector . body) form
             (let* ((split (or (position-if #'consp body) (length body)))
                    (selectors (loop for a in (or outer '(nil)) append (loop for b in (selector-texts selector) collect (nested-selector a b))))
                    (declarations (parse-declarations (subseq body 0 split) :host host :rule (format nil "~{~A~^, ~}" selectors))))
               (append (when (plusp split)
                         (loop for text in selectors for path = (selector-parts text)
                               for rule = (make-rule :selector text :path path :weight (weight path) :index index :host host)
                               do (setf (rule-declarations rule)
                                        (loop for d in declarations for copy = (copy-declaration d)
                                              do (setf (declaration-rule copy) rule) collect copy))
                               collect rule))
                       (loop for nested in (subseq body split) append (rules-of nested index :outer selectors :host host))))))))

(defun stylesheet (&rest forms)
  "Compile LASS rule lists into a reusable stylesheet. A form is (SELECTOR :PROPERTY VALUE ... NESTED-RULE ...),
another stylesheet, or (:BROWSER RULE ...) for rules only web pages can show."
  (let ((sheet (make-sheet)))
    (setf (sheet-rules sheet) (loop for form in forms for index from 0 append (rules-of form index)))
    (dolist (rule (sheet-rules sheet)) (unless (rule-sheet rule) (setf (rule-sheet rule) sheet)))
    (setf (sheet-rules sheet) (stable-sort (sheet-rules sheet) #'< :key #'rule-weight))
    sheet))

(defun derive (node appearance &key values (children (w:node-children node)))
  (make-instance (class-of node) :tag (w:node-tag node) :props (w:node-props node) :values values
                                 :children children :appearance appearance :origin (w:node-origin node)))

(defun styled (node &key name class stylesheet style)
  "Attach a style identity, classes, a scoped stylesheet or local declarations
to a widget without changing its control ID, event binding or children."
  (if (or name class stylesheet style)
      (let ((old (w:node-appearance node)))
        (derive node (make-appearance :name (or name (and old (appearance-name old)) (w:widget-id node))
                                      :classes (append (when old (appearance-classes old)) (when class (words class)))
                                      :sheet (or stylesheet (and old (appearance-sheet old)))
                                      :inline (append (when old (appearance-inline old)) (parse-declarations style)))))
      node))

(defmethod w:dress (node &key class stylesheet style) (styled node :class class :stylesheet stylesheet :style style))

(defun values-of (node) (when (w:node-appearance node) (p:value-table (w:node-values node))))
(defun matched (node) (when (w:node-appearance node) (appearance-matched (w:node-appearance node))))
(defun winner (node key) (find key (matched node) :key #'declaration-property :from-end t))
(defun origin (declaration)
  (cond ((null declaration) nil) ((declaration-rule declaration) (rule-selector (declaration-rule declaration))) (t :inline)))
(defun source-of (node key) (origin (winner node key)))
(defun name-of (node) (or (and (w:node-appearance node) (appearance-name (w:node-appearance node))) (w:widget-id node)))
(defun classes-of (node) (when (w:node-appearance node) (appearance-classes (w:node-appearance node))))
(defun states-of (node) (when (w:node-appearance node) (appearance-states (w:node-appearance node))))
(defun scoped-rules (node) (when (w:node-appearance node) (appearance-rules (w:node-appearance node))))
(defun ancestors-of (node) (when (w:node-appearance node) (appearance-ancestors (w:node-appearance node))))
(defun own-variables (node)
  "The style variables NODE sets or changes, without those it only inherits."
  (let ((above (first (ancestors-of node)))) (ldiff (variables-of node) (and above (variables-of above)))))
(defun variables-of (node) (when (w:node-appearance node) (appearance-variables (w:node-appearance node))))

(defgeneric default-style (node)
  (:documentation "The stylesheet a kind of widget starts with. Any rule an author writes wins over it.")
  (:method (node) (declare (ignore node)) nil))
(defgeneric node-classes (node)
  (:method (node) (declare (ignore node)) nil)
  (:method ((node rt:control)) (let ((style (rt::control-style node))) (when (symbolp style) (list (string-downcase style))))))

(defun states (app node)
  (let ((id (w:widget-id node)))
    (or (and *preview* (funcall *preview* (name-of node)))
        (append (when (rt::control-disabled node) '("disabled"))
                (when (eq (rt::control-style node) :selected) '("selected"))
                (when (rt::control-checked node) '("checked"))
                (when (and id (equal id (rt:app-focus app))) (if (rt::app-pointed app) '("focus") '("focus" "focus-visible")))
                (when (and id (member id (rt::app-hovered app) :test #'equal)) '("hover"))
                (when (and id (equal id (rt:app-active app)) (equal id (rt:app-hover app))) '("active"))))))

(defun fits (node part)
  (let ((a (w:node-appearance node)))
    (loop for (type . term) in part always
      (case type
        (#\# (equal term (appearance-name a)))
        (#\. (member term (appearance-classes a) :test #'equal))
        (#\: (member term (appearance-states a) :test #'equal))
        (otherwise (or (equal term "*") (string-equal term (rt:widget-role node)) (string-equal term (w:node-tag node))))))))
(defun matches (node path ancestors)
  (and (fits node (second (first path)))
       (or (null (rest path))
           (if (eq :child (first (first path)))
               (and ancestors (matches (first ancestors) (rest path) (rest ancestors)))
               (loop for (above . rest) on ancestors thereis (matches above (rest path) rest))))))

(defun by-weight (rules) (stable-sort rules #'< :key #'rule-weight))

(defvar *host* :sdl)
(defun gather (node rules ancestors)
  (loop for rule in rules
        when (and (or (null (rule-host rule)) (eq *host* (rule-host rule))) (matches node (rule-path rule) ancestors)) append (rule-declarations rule)))

(defun variables (matched above)
  (let ((variables above))
    (dolist (d matched variables)
      (when (variable-name-p (declaration-property d))
        (setf variables (acons (string-downcase (declaration-property d)) (declaration-value d) variables))))))

(defun settle (d variables)
  "The value of a declaration once its variables are filled in, or :UNSET when they are not there."
  (let ((value (declaration-value d)))
    (if (and (stringp value) (search "var(" value))
        (let ((text (p:substitute-variables value (lambda (name) (cdr (assoc name variables :test #'equal))))))
          (or (and text (if (p:deferredp text) (intern (string-upcase text) :keyword)
                            (ignore-errors (p:read-value (p:find-style-property (declaration-property d)) text))))
              :unset))
        (if (and (stringp value) (p:deferredp value)) (intern (string-upcase value) :keyword) value))))

(defun extra-declarations (node)
  "Declarations only a web page can show, as property and value text."
  (loop for d in (matched node) for property = (declaration-property d)
        unless (or (variable-name-p property) (p:find-style-property property))
          collect (cons property (let ((value (princ-to-string (declaration-value d))))
                                   (or (p:substitute-variables value (lambda (name) (cdr (assoc name (variables-of node) :test #'equal)))) "unset")))))

(defvar *initial* nil)
(defun initial-values ()
  (if (and *initial* (= (length *initial*) (length (p:longhands)))) *initial*
      (setf *initial* (map 'simple-vector #'p:property-default (p:longhands)))))

(defun hints (node)
  (w:prop-values node (p:make-values)))

(defun compute (node matched hinted parent-values variables)
  "Lay defaults, the parent's inherited values, hints and matched declarations over each other."
  (let ((out (copy-seq (initial-values))) (longhands (p:longhands)))
    (when parent-values
      (loop for property across longhands for i from 0 when (p:property-inherit property) do (setf (svref out i) (svref parent-values i))))
    (flet ((put (property value)
             (let ((i (p:property-index property)) (parent (or parent-values (initial-values))))
               (setf (svref out i)
                     (case value (:inherit (svref parent i)) (:initial (p:property-default property))
                       (:unset (if (p:property-inherit property) (svref parent i) (p:property-default property)))
                       (t (p:computed property value)))))))
      (flet ((pass (test defaults)
               (when defaults (dolist (d defaults) (let ((property (p:find-style-property (declaration-property d)))) (when (and property (funcall test property)) (put property (settle d variables))))))))
        (destructuring-bind (defaults author) matched
          (let* ((size (p:find-style-property :font-size)) (index (p:property-index size)) (sizep (lambda (property) (eq property size))))
            (let ((p:*em* (or (svref out index) p:*rem*)))
              (pass sizep defaults) (when (svref hinted index) (put size (svref hinted index))) (pass sizep author)
              (when (and (consp (svref out index))) (setf (svref out index) (p:used-or (svref out index) p:*em* p:*em*))))
            (let ((p:*em* (or (svref out index) p:*rem*)) (otherp (lambda (property) (not (eq property size)))))
              (pass otherp defaults)
              (loop for value across hinted for property across longhands when (and value (not (eq property size))) do (put property value))
              (pass otherp author))))))
    (when (stringp (w:node-text node)) (setf (p:value out :display) (if (eq :none (p:value out :display)) :none :flex)))
    out))

(defun resolve-one (app node parent)
  (let* ((a (let ((base (w:node-appearance node))) (if base (copy-appearance base) (make-appearance :name (w:widget-id node)))))
         (p (and parent (w:node-appearance parent)))
         (own (when (appearance-sheet a) (sheet-rules (appearance-sheet a))))
         (above (when p (appearance-rules p)))
         (rules (cond ((null own) above) ((null above) own) (t (by-weight (append above (copy-list own))))))
         (ancestors (when p (cons parent (appearance-ancestors p)))) (default (default-style node))
         (copy (derive node a :children nil)) (*host* (rt:host-kind (rt:app-backend app))))
    (setf (appearance-classes a) (append (appearance-classes a) (node-classes node))
          (appearance-states a) (states app node)
          (appearance-ancestors a) ancestors (appearance-rules a) rules)
    (let* ((defaults (when default (gather copy (sheet-rules default) nil)))
           (author (append (gather copy rules ancestors) (appearance-inline a)))
           (author (if (some #'declaration-important author)
                       (append (remove-if #'declaration-important author) (remove-if-not #'declaration-important author)) author))
           (variables (variables author (when p (appearance-variables p)))))
      (setf (appearance-variables a) variables
            (appearance-matched a) (append defaults author)
            (slot-value copy 'w::values)
            (compute copy (list defaults author) (hints node) (when p (w:node-values parent)) variables)))
    (when *inspect* (funcall *inspect* copy))
    copy))

(defun resolve-tree (app node &optional parent key)
  "Give NODE and everything in it a resolved style. PARENT supplies inheritance and ancestors.
KEY names a node that has no ID of its own between frames."
  (let* ((p:*viewport* (list (rt:app-width app) (rt:app-height app)))
         (out (resolve-one app node parent))
         (key (or (w:widget-id node) (list key (when parent (w:widget-id parent))))))
    (let ((rt::*variables* (variables-of out))) (motion:move app key (w:node-values out)))
    (setf (slot-value out 'w::children)
          (loop for child in (rt:contents node app) for i from 0 when child collect (resolve-tree app child out (list i key))))
    out))

(defun simulated (host id state)
  (let ((entry (rt:target host id)))
    (when entry
      (let ((node (rt:entry-node entry)))
        (if state
            (let ((*preview* (lambda (name) (when (equal name id) (mapcar #'string-downcase state)))) (*inspect* nil))
              (resolve-one host node (first (appearance-ancestors (w:node-appearance node)))))
            node)))))

(defun computed-style (host id &key state)
  "Every resolved style property of visible control ID. STATE is a list such as (:HOVER) to ask about."
  (let ((node (simulated host id state))) (when node (values-of node))))
(defun explain-style (host id property &key state)
  "Return the winning selector, the resolved value, and one property list for each declaration that matched, winner first."
  (let ((node (simulated host id state)))
    (when node
      (let ((all (reverse (remove property (matched node) :key #'declaration-property :test-not #'eq))))
        (values (origin (first all)) (p:value (w:node-values node) property)
                (loop for d in all collect
                  (list :selector (origin d) :value (declaration-text d) :shorthand (declaration-shorthand d) :important (declaration-important d)
                        :rule (when (declaration-rule d) (rule-index (declaration-rule d))))))))))

(defparameter *control-style*
  (stylesheet
   '("label" :padding "0 3px" :flex-direction "row" :align-items "center")
   '("button" :padding "0 10px" :border-radius 7 :color :text :flex-direction "row" :align-items "center" :text-align "left" :cursor "pointer")
   '(".heading" :font-size 19 :font-weight "bold")
   '(".section" :font-size 11 :font-weight "bold" :color :subtle)
   '(".small" :font-size 12 :color :subtle)
   '(".code" :font-family "Monospace")
   '(".tab" :color :subtle)
   '("button.button, button.primary, button.tab, button.active, button.quiet" :text-align "center")
   '("button.button" :background-color :raised)
   '("button.item, button.quiet" :color "inherit")
   '("button:hover" :background-color :hover :color :text)
   '("button.primary" :background-color :accent :color :dark :font-weight "bold")
   '("button.primary:hover" :background-color :link)
   '("button.selected" :background-color :accent-bg :color :accent :font-weight "bold")
   '(".active" :color :accent :font-weight "bold")
   '("button.active" :border-bottom-width 2 :border-bottom-color :accent :border-radius 0)
   '("button:active" :background-color :press)
   '("button.primary:active" :color :text)
   '("button:disabled" :background-color :transparent :color :subtle :cursor "default")
   '("button.primary:disabled" :background-color :transparent :color :subtle)
   '("button:focus-visible" :outline-width 1 :outline-color :link :outline-offset -2)
   '("field" :padding "0 9px" :border-width 1 :border-color :edge :border-radius 6 :background-color :base :color :text
     :flex-direction "row" :align-items "center" :cursor "text")
   '("field:focus" :border-color :accent)))
(defmethod default-style ((node rt:control)) (if (rt::control-painter node) nil *control-style*))
