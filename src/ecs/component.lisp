(defpackage #:lisp-graphics/ecs/component
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:store #:lisp-graphics/ecs/store)
                    (#:world #:lisp-graphics/ecs/world))
  (:documentation "DEFCOMPONENT, in the registry shape the rest of the tree
uses: a class, a table, a function that registers, and a macro that is two
lines over it with an open options plist.

Two accessors a field, and the split is load bearing. NAME-FIELD checks that the
entity has the component and says which one did not; %NAME-FIELD does not, and
is what a hot loop names. DO-ENTITIES shadows the checked one inside its body,
so the same source is an AREF in a loop and a checked call outside it.")
  (:export #:component #:defcomponent #:components #:named #:forget
           #:id-of #:fields-of #:name-of #:store-for #:by-id))
(in-package #:lisp-graphics/ecs/component)

(defvar *components* (d:table))
(defvar *next-id* (d:box 0))

(defclass component ()
  ((id :initarg :id :reader id-of)
   (name :initarg :name :reader name-of)
   (fields :initarg :fields :reader fields-of))
  (:documentation "A declared component: its id, its name, and its fields as a
vector of (field-name . kind)."))

(defmethod print-object ((c component) stream)
  (print-unreadable-object (c stream :type t)
    (format stream "~a" (name-of c))))

(defun named (name)
  (d:at (d:all *components*) name))

(defun components ()
  (sort (d:vals (d:all *components*)) #'string< :key #'name-of))

(defun forget (name)
  (d:drop! *components* name))

(defun component (name fields)
  "Declare a component called NAME carrying FIELDS, each (field-name . kind).

Redeclaring under one name keeps the id and replaces the shape, so a field added
at the REPL costs that component's rows and nothing else's."
  (loop :for f :in fields
        :do (store:kind-type (cdr f)))
  (let* ((had (named name))
         (id (if had (id-of had) (d:swap! *next-id* #'1+))))
    (when had (setf id (id-of had)))
    (let ((c (make-instance 'component :id id :name name
                                       :fields (coerce fields 'simple-vector))))
      (d:keep! *components* name c)
      id)))

(defun store-for (id name fields)
  (world:ensure-store id name fields))

(defun by-id (id)
  (find id (d:vals (d:all *components*)) :key #'id-of))

(setf world:*materialise*
      (lambda (id world)
        (let ((c (by-id id)))
          (unless c
            (error "nothing has declared a component with id ~a" id))
          (world:ensure-store id (name-of c) (fields-of c) world))))

(defun %reader (name field index kind)
  (let ((fast (intern (format nil "%~a-~a" name (string-upcase field))))
        (safe (intern (format nil "~a-~a" name (string-upcase field))))
        (idvar (intern (format nil "+~a-ID+" name))))
    `((declaim (inline ,fast (setf ,fast)))
      (defun ,fast (e)
        (declare (type store:entity e) (optimize (speed 3) (safety 1)))
        (let ((s (world:store-of ,idvar)))
          (aref (store:column s ,index ,kind) (store:row s e))))
      (defun (setf ,fast) (v e)
        (declare (type store:entity e) (optimize (speed 3) (safety 1)))
        (let ((s (world:store-of ,idvar)))
          (setf (aref (store:column s ,index ,kind) (store:row s e)) v)))
      (defun ,safe (e)
        (let* ((s (world:store-of ,idvar))
               (r (store:row s e)))
          (when (minusp r) (error "entity ~a has no ~a" e ,(string-downcase (symbol-name name))))
          (aref (store:column s ,index ,kind) r)))
      (defun (setf ,safe) (v e)
        (let* ((s (world:store-of ,idvar))
               (r (store:row s e)))
          (when (minusp r) (error "entity ~a has no ~a" e ,(string-downcase (symbol-name name))))
          (setf (aref (store:column s ,index ,kind) r)
                (coerce v ',(store:kind-type kind))))))))

(defmacro defcomponent (name &body fields)
  "Declare component NAME with FIELDS, each written (field-name kind).

Generates the storage, an inline unchecked accessor and a checked one per
field, a membership test, and ADD-NAME and DROP-NAME."
  (let* ((decls (loop :for (f kind) :in fields
                      :collect (cons (string-downcase (symbol-name f)) kind)))
         (idvar (intern (format nil "+~a-ID+" name)))
         (adder (intern (format nil "ADD-~a" name)))
         (dropper (intern (format nil "DROP-~a" name)))
         (asker (intern (format nil "HAS-~a-P" name)))
         (args (mapcar (lambda (f) (intern (string-upcase (car f)))) decls)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (component ',name ',decls))
       (defparameter ,idvar (id-of (named ',name)))
       ,@(loop :for (f kind) :in fields
               :for i :from 0
               :append (%reader name (string-downcase (symbol-name f)) i kind))
       (defun ,asker (e)
         (store:hasp (world:store-of ,idvar) e))
       (defun ,adder (e &key ,@(loop :for a :in args
                                     :for f :in decls
                                     :collect (list a (store:kind-zero (cdr f)))))
         (let* ((s (world:store-of ,idvar))
                (r (store:add-row s e)))
           ,@(loop :for a :in args
                   :for f :in decls
                   :for i :from 0
                   :collect `(setf (aref (store:column s ,i ,(cdr f)) r)
                                   (coerce ,a ',(store:kind-type (cdr f)))))
           e))
       (defun ,dropper (e)
         (store:drop-row (world:store-of ,idvar) e))
       (defun ,(intern (format nil "ENSURE-~a-STORE" name)) ()
         (store-for ,idvar ',name (fields-of (named ',name))))
       ',name)))
