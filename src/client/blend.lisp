(defpackage #:lge2/client/blend
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:aget #:alen)
  (:import-from #:lge2/wire/frame #:absent-p)
  (:import-from #:lge2/wire/view #:view-blend #:view-camera #:view-eye #:view-projection)
  (:import-from #:lge2/client/view #:accept-view)
  (:import-from #:lge2/client/ear #:accept-eye)
  (:import-from #:lge2/client/probe #:note-view)
  (:import-from #:lge2/client/mesh #:add-instances)
  (:import-from #:lge2/client/view #:*camera* #:*eye* #:*projection*)
  (:export #:blended-p #:keep-rows #:accept-whole-view #:advance #:forget-blends #:*delay*
           #:*rows-from* #:*tick-at*))
(in-package #:lge2/client/blend)

(defparameter +history+ 10)
(defparameter +floor+ 0.012)
(defparameter +ceiling+ 0.12)

(defvar *rows* '())
(defvar *camera-shots* '())
(defvar *gap* 0.0167)
(defvar *spread* 0.003)
(defvar *last-arrival* nil)
(defvar *tick-at* nil)
(defvar *delay* 0.03)
(defvar *rows-from* nil)

(defun %now () (/ ((oget #j:performance "now")) 1000.0))

(defun %how (field)
  (let ((how (oget field "blend")))
    (if (absent-p how) "" (clstring how))))

(defun blended-p (layout)
  (let ((fields (oget layout "fields")))
    (dotimes (i (alen fields) nil)
      (unless (string= (%how (aget fields i)) "")
        (return t)))))

(defun %or-nil (x) (if (absent-p x) nil x))

(defun accept-whole-view (parsed)
  (note-view)
  (accept-view parsed)
  (accept-blend parsed)
  (accept-eye parsed))

(defun accept-blend (parsed)
  (%arrived (%now))
  (dolist (entry *rows*)
    (let ((newest (third entry)))
      (when (and newest (minusp (first newest)))
        (setf (first newest) *tick-at*))))
  (let ((camera (view-camera parsed)))
    (unless (or (absent-p (view-blend parsed)) (absent-p camera))
      (keep-camera camera (%or-nil (view-eye parsed)) (%or-nil (view-projection parsed))))))

(defun %arrived (now)
  (when *last-arrival*
    (setf *gap* (+ (* 0.95 *gap*) (* 0.05 (min 0.25 (- now *last-arrival*))))))
  (let ((predicted (and *tick-at* (+ *tick-at* *gap*))))
    (if (or (null predicted) (> (abs (- now predicted)) (+ 0.05 (* 3 *gap*))))
        (setf *tick-at* now)
        (let ((off (- now predicted)))
          (setf *tick-at* (+ predicted (* 0.05 off))
                *spread* (+ (* 0.95 *spread*) (* 0.05 (abs off)))))))
  (setf *last-arrival* now
        *delay* (max +floor+ (min +ceiling+ (+ *gap* (* 2.5 *spread*))))))

(defun %floats (data)
  (let* ((bytes (oget data "byteLength"))
         (copy (new #j:Uint8Array bytes)))
    ((oget copy "set") data)
    (new #j:Float32Array (oget copy "buffer"))))

(defun %push (history shot)
  (let ((out (cons shot history)))
    (if (> (length out) +history+) (subseq out 0 +history+) out)))

(defvar *row-at* (new #j:Object))

(defun keep-rows (key layout count data)
  (when (blended-p layout)
    (let* ((held (oget *row-at* key))
           (entry (if (eq held #j:undefined) nil held))
           (shot (list -1.0 count (%floats data))))
      (if entry
          (setf (cdr entry) (list* layout (%push (cddr entry) shot)))
          (let ((fresh (list* key layout (list shot))))
            (push fresh *rows*)
            (setf (oget *row-at* key) fresh)))
      t)))

(defun keep-camera (camera eye projection)
  (let ((now *tick-at*))
    (setf *camera-shots* (%push *camera-shots*
                                (list now 0 (new #j:Float32Array camera)
                                      (if eye (new #j:Float32Array eye) nil)
                                      (if projection (new #j:Float32Array projection) nil))))))

(defun %pair (history at)
  (let ((history (remove-if #'minusp history :key #'first)))
    (loop for (a b) on history
          when (and b (<= (first b) at))
            return (list b a)
          finally (let ((oldest (car (last history)))) (return (list oldest oldest))))))

(defun %weight (older newer at)
  (let ((span (- (first newer) (first older))))
    (if (<= span 0.0) 1.0 (max 0.0 (min 1.0 (/ (- at (first older)) span))))))

(defun %angle (a b w)
  (let ((d (- b a)))
    (loop while (> d pi) do (decf d (* 2 pi)))
    (loop while (< d (- pi)) do (incf d (* 2 pi)))
    (+ a (* d w))))

(defun %plan (layout)
  (let ((held (oget layout "$plan")))
    (if (eq held #j:undefined)
        (let ((fields (oget layout "fields"))
              (plan '()))
          (dotimes (f (alen fields))
            (let* ((field (aget fields f))
                   (how (%how field)))
              (unless (string= how "")
                (push (list (/ (oget field "offset") 4) (oget field "components")
                            (string= how "angle"))
                      plan))))
          (setf (oget layout "$plan") (reverse plan)))
        held)))

(defvar *mixer* nil)
(defun %mixer ()
  (or *mixer*
      (setf *mixer*
            (handler-case
                (new #j:Function "out" "a" "b" "w" "stride" "plan"
                     "const n=b.length,T=2*Math.PI;for(let p=0;p<plan.length;p+=3){const base=plan[p],width=plan[p+1],angle=plan[p+2];for(let r=base;r<n;r+=stride){for(let c=0;c<width;c++){const i=r+c,x=a[i];let d=b[i]-x;if(angle)d-=T*Math.round(d/T);out[i]=x+d*w;}}}return out;")
              (error () :none)))))
(defun %flat-plan (layout)
  (let ((held (oget layout "$flat")))
    (if (eq held #j:undefined)
        (let* ((plan (%plan layout))
               (flat (new #j:Int32Array (* 3 (length plan)))))
          (loop for (base width angle) in plan
                for i from 0 by 3
                do (setf (oget flat i) base
                         (oget flat (+ i 1)) width
                         (oget flat (+ i 2)) (if angle 1 0)))
          (setf (oget layout "$flat") flat))
        held)))
(defvar *outs* (new #j:Object))

(defun %out (key n)
  (let ((held (oget *outs* key)))
    (if (or (eq held #j:undefined) (/= (alen held) n))
        (setf (oget *outs* key) (new #j:Float32Array n))
        held)))

(defun %mix-rows (key layout older newer w)
  (let* ((a (third older))
         (b (third newer))
         (n (alen b))
         (out (%out key n))
         (stride (/ (oget layout "stride") 4)))
    ((oget out "set") b)
    (when (and (= n (alen a)) (not (eq (%mixer) :none)))
      (funcall (%mixer) out a b w stride (%flat-plan layout))
      (return-from %mix-rows out))
    (when (= n (alen a))
      (dolist (step (%plan layout))
        (destructuring-bind (base width angle) step
          (loop for row from base below n by stride
                do (dotimes (c width)
                     (let ((i (+ row c)))
                       (setf (oget out i)
                             (if angle
                                 (%angle (aget a i) (aget b i) w)
                                 (+ (aget a i) (* (- (aget b i) (aget a i)) w))))))))))
    out))

(defun %mix-array (a b w)
  (let* ((n (alen b)) (out (new #j:Float32Array n)))
    (dotimes (i n out)
      (setf (oget out i) (+ (aget a i) (* (- (aget b i) (aget a i)) w))))))

(defun advance ()
  (let ((at (- (%now) *delay*)))
    (dolist (entry *rows*)
      (destructuring-bind (key layout &rest history) entry
        (destructuring-bind (older newer) (%pair history at)
          (when (and older
                     (= (second older) (second newer) (second (first history))))
            (let ((out (%mix-rows key layout older newer (%weight older newer at))))
              (when *rows-from* (funcall *rows-from* key out))
              (add-instances key layout (new #j:Uint8Array (oget out "buffer"))))))))
    (when *camera-shots*
      (destructuring-bind (older newer) (%pair *camera-shots* at)
        (let ((w (if older (%weight older newer at) 1.0)))
          (setf *camera* (%mix-array (third older) (third newer) w))
          (when (and (fourth older) (fourth newer))
            (setf *eye* (%mix-array (fourth older) (fourth newer) w)
                  (oget #j:window "lge2eye") *eye*))
          (when (and (fifth older) (fifth newer))
            (setf *projection* (%mix-array (fifth older) (fifth newer) w))))))))

(defun forget-blends ()
  (setf *rows* '() *camera-shots* '() *last-arrival* nil *outs* (new #j:Object)
        *row-at* (new #j:Object)))
