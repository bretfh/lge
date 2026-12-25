(in-package #:lisp-graphics/builder)

(defclass artwork ()
  ((name :initarg :name :reader artwork-name)
   (data :initarg :data :reader artwork-data)
   (form :initarg :form :reader artwork-form)))

(defun layer-kinds ()
  "Kinds accepted by MAKE-LAYER."
  '(:rectangle :ellipse :brush :path))

(defun make-layer (kind name &key (x 0) (y 0) (width 48) (height 32) (color #x70dcca))
  "Create a positioned art layer. Paths and brush marks use local coordinates."
  (list :kind kind :id name :x x :y y :width width :height height :color color
        :visible t :locked nil :opacity 100 :blend :normal :marks nil :clip nil))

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

(defun starting-artwork () (list :width 320 :height 180 :layers (sunset-layers)))

(defun check-properties (data keys)
  (loop for (key nil) on data by #'cddr
        unless (member key keys) do (error "Unexpected artwork property ~S" key)))

(defun validate-artwork (data)
  (check-properties data '(:width :height :layers))
  (assert (and (typep (getf data :width) '(integer 1 4096)) (typep (getf data :height) '(integer 1 4096))
               (<= (length (getf data :layers)) 128)))
  (let ((seen nil))
    (dolist (l (getf data :layers) data)
      (check-properties l '(:id :kind :x :y :width :height :color :visible :locked :opacity :blend :marks :clip))
      (let ((name (getf l :id)))
        (assert (and (stringp name) (<= 1 (length name) 80) (not (member name seen :test #'equal))) () "Bad layer name ~S" name)
        (push name seen))
      (assert (and (member (getf l :kind) (layer-kinds))
                   (member (getf l :blend) '(:normal :multiply :screen))
                   (typep (getf l :opacity) '(integer 0 100))
                   (typep (getf l :color) '(unsigned-byte 24))))
      (dolist (key '(:visible :locked :clip)) (assert (typep (getf l key) 'boolean)))
      (dolist (key '(:x :y)) (assert (typep (getf l key) '(integer -8192 8192))))
      (dolist (key '(:width :height)) (assert (typep (getf l key) '(integer 1 8192))))
      (loop for (color size . points) in (getf l :marks) do
        (assert (and (typep color '(or null (unsigned-byte 24))) (typep size '(integer 1 128))
                     points (evenp (length points)) (every (lambda (v) (typep v '(integer -16384 16384))) points)))))))

(defun read-data (text)
  (with-standard-io-syntax
    (let ((*read-eval* nil) (*package* (find-package :lisp-graphics/builder))) (validate-artwork (read-from-string text)))))

(defun data-text (data)
  (with-standard-io-syntax
    (let ((*print-readably* nil) (*print-pretty* t) (*print-case* :downcase) (*print-right-margin* 100))
      (prin1-to-string (validate-artwork data)))))

(defun artworks (text)
  (loop for definition in (source:definitions text)
        for value = (third (source:form-items (source:definition-form definition)))
        for quoted = (and value (equal "composite" (source:head text value)) (second (source:form-items value)))
        when (typep quoted 'source:prefixed-form)
          collect (let ((form (first (source:form-items quoted))))
                    (make-instance 'artwork :name (source:definition-name definition) :form form
                                            :data (read-data (source:form-text text form))))))

(defun write-artwork (text artwork data) (source:replace-form text (artwork-form artwork) (data-text data)))

(defun artwork-definition (name data) (format nil "(defparameter ~A~%  (ui:composite '~A))" name (data-text data)))

(defun add-artwork (design name data)
  (let ((at (source:form-start (design-method design))))
    (source:splice (design-text design) at at (format nil "~A~%~%" (artwork-definition name data)))))
