(defpackage #:lge2/ecs/iterate
  (:use #:cl)
  (:local-nicknames (#:store #:lge2/ecs/store)
                    (#:world #:lge2/ecs/world)
                    (#:component #:lge2/ecs/component))
  (:documentation "DO-ENTITIES: every entity that has all of these components.

The first component named DRIVES, statically. Choosing the smallest set at run
time would make iteration order depend on set sizes, so adding one entity could
flip which component drives and reorder every visit -- and a serial-against-
parallel check would not catch it, because both worlds would flip together. Put
the rare component first.

Every column, count and dense array is hoisted into a typed local before the
loop, and the body reaches a raw AREF through a MACROLET on the checked
accessor. So the same source text is an array reference inside the loop and a
checked call outside it, and INCF of it works because GET-SETF-EXPANSION
macroexpands the place.

The hoist is only sound because nothing may add or drop a component inside the
loop. That is what the command buffer is for.")
  (:export #:do-entities #:count-of #:with-columns #:rows-of))
(in-package #:lge2/ecs/iterate)

(defun count-of (name)
  (let ((c (component:named name)))
    (and c (store:store-count (world:store-of (component:id-of c))))))

(defun %fields (name)
  (let ((c (component:named name)))
    (unless c (error "no component called ~s is declared" name))
    (values (component:id-of c) (component:fields-of c))))

(defun rows-of (name)
  "How many dense rows a component has, which is how many entities have it."
  (multiple-value-bind (id fields) (%fields name)
    (declare (ignore fields))
    (store:store-count (world:store-of id))))

(defmacro with-columns (bindings &body body)
  "Bind locals to whole typed columns, each written (local component field).

DO-ENTITIES visits one entity at a time and is what almost everything wants. A
neighbour query is the exception: it reads rows it did not visit, and going
through an accessor costs a sparse lookup for every neighbour of every entity.
Here the column is the array and the index is a DENSE ROW, so a spatial index
that stores rows rather than entities reads its neighbours at one instruction.

Nothing may add or drop a component inside: the arrays are hoisted, and growing
one replaces it."
  (let ((binds '())
        (decls '()))
    (dolist (b bindings)
      (destructuring-bind (local name field) b
        (multiple-value-bind (id fields) (%fields name)
          (let* ((wanted (string-upcase (string field)))
                 (index (position wanted fields
                                  :key (lambda (f) (string-upcase (car f)))
                                  :test #'string=)))
            (unless index
              (error "component ~s has no field ~s; it has ~{~a~^ ~}"
                     name field (map 'list #'car fields)))
            (let ((kind (cdr (aref fields index))))
              (push `(,local (store:column (world:store-of ,id) ,index ,kind))
                    binds)
              (push `(type (simple-array ,(store:kind-type kind) (*)) ,local)
                    decls))))))
    `(let ,(nreverse binds)
       (declare ,@(nreverse decls) (optimize (speed 3) (safety 1)))
       ,@body)))

(defmacro do-entities ((var &rest names) &body body)
  (unless names (error "do-entities over nothing"))
  (let* ((stores (loop :for n :in names :collect (gensym (symbol-name n))))
         (rows (loop :for n :in names :collect (gensym "ROW")))
         (index (gensym "I"))
         (drive (first stores))
         (dense (gensym "DENSE"))
         (limit (gensym "N"))
         (binds '())
         (decls '())
         (shadows '()))
    (loop :for name :in names
          :for s :in stores
          :for r :in rows
          :for first := (eq s drive)
          :do (multiple-value-bind (id fields) (%fields name)
                (push `(,s (world:store-of ,id)) binds)
                (loop :for f :across fields
                      :for i :from 0
                      :for kind := (cdr f)
                      :for col := (gensym "COL")
                      :do (push `(,col (store:column ,s ,i ,kind)) binds)
                          (push `(type (simple-array ,(store:kind-type kind) (*))
                                       ,col)
                                decls)
                          (push (list (intern (format nil "~a-~a" name
                                                      (string-upcase (car f))))
                                      col
                                      (if first index r))
                                shadows))
                (if first
                    (progn (push `(,dense (store:store-dense ,s)) binds)
                           (push `(,limit (store:store-count ,s)) binds))
                    (progn
                      (push `(,(gensym "SP") (store:store-sparse ,s)) binds)
                      (push `(,(gensym "DN") (store:store-dense ,s)) binds)
                      (push `(,(gensym "CT") (store:store-count ,s)) binds)))))
    (setf binds (nreverse binds)
          decls (nreverse decls)
          shadows (nreverse shadows))
    (let ((others (loop :for name :in (rest names)
                        :for s :in (rest stores)
                        :for r :in (rest rows)
                        :collect (list s r))))
      `(let* ,binds
         (declare ,@decls
                  (type (simple-array (unsigned-byte 32) (*)) ,dense)
                  (type fixnum ,limit)
                  (optimize (speed 3) (safety 1)))
         (loop :for ,index :of-type fixnum :from 0 :below ,limit
               :do (let ((,var (aref ,dense ,index)))
                     (declare (type store:entity ,var))
                     (let ,(loop :for (s r) :in others
                                 :collect `(,r (store:row ,s ,var)))
                       (declare (type fixnum ,@(mapcar #'second others)))
                       (when (and ,@(loop :for (s r) :in others
                                          :collect `(>= ,r 0)))
                         (macrolet ,(loop :for (accessor col place) :in shadows
                                          :collect
                                          `(,accessor (%who)
                                             (if (eq %who ',var)
                                                 (list 'aref ',col ',place)
                                                 (list ',(intern
                                                          (format nil "%~a" accessor))
                                                       %who))))
                           ,@body)))))))))
