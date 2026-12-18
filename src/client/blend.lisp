(defpackage #:lge2/client/blend
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:aget #:alen)
  (:import-from #:lge2/client/kernel #:define-kernel)
  (:import-from #:lge2/wire/frame #:absent-p)
  (:import-from #:lge2/wire/view #:view-blend #:view-camera #:view-eye #:view-projection)
  (:import-from #:lge2/client/view #:accept-view)
  (:import-from #:lge2/client/ear #:accept-eye)
  (:import-from #:lge2/client/probe #:note-view)
  (:import-from #:lge2/client/mesh #:add-instances)
  (:import-from #:lge2/client/view #:*camera* #:*eye* #:*projection*)
  (:export #:blended-p #:keep-rows #:accept-whole-view #:advance #:forget-blends #:*delay*
           #:*rows-from* #:*tick-at* #:*frame-at* #:spread #:keep-sample #:frame-samples))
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
(defvar *frame-at* nil "The common presentation time of this frame, in seconds.")
(defvar *delay* 0.03)
(defvar *rows-from* nil)
(defvar *batched* nil)
(defvar *offsets* '())
(defvar *offset* nil)
(defvar *origin* nil)
(defvar *last-stamp* nil)

(defun %now () (/ ((oget #j:performance "now")) 1000.0))

(defun %sample-time (local)
  ;; TICK-AT remains a local time for clients. Store history relative
  ;; to a fixed origin: translating both tick and playhead by this
  ;; amount cancels offset changes between consecutive server stamps.
  ;; A delayed batch draining after a stall can move OFFSET by seconds.
  (if *origin* (+ local (- *origin* *offset*)) local))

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

(defun %batch-arrived (stamp)
  (setf *batched* t)
  (if (numberp stamp) (%stamped (%now) stamp) (%arrived (%now))))

(defun %stamped (now stamp)
  (let ((kept (list (cons now (- now stamp))))
        (wanted (- now stamp)))
    (dolist (e *offsets*)
      (when (> (car e) (- now 2.0))
        (push e kept)
        (setf wanted (min wanted (cdr e)))))
    (setf *offsets* kept)
    (unless *origin* (setf *origin* wanted))
    (if (or (null *offset*) (> (abs (- wanted *offset*)) 0.25))
        (setf *offset* wanted)
        (let ((room (* 0.02 (max 0.0 (- now (or *last-arrival* now))))))
          (setf *offset* (+ *offset* (max (- room) (min room (- wanted *offset*)))))))
    (when (and *last-stamp* (> stamp *last-stamp*))
      (setf *gap* (+ (* 0.95 *gap*) (* 0.05 (min 0.25 (- stamp *last-stamp*))))))
    (setf *spread* (+ (* 0.95 *spread*) (* 0.05 (- now stamp *offset*)))
          *last-stamp* stamp
          *last-arrival* now
          *tick-at* (+ stamp *offset*)
          *delay* (max +floor+ (min +ceiling+ (+ *gap* (* 2.5 (max 0.0 *spread*))))))))

(setf lge2/client/net:*before-batch* #'%batch-arrived)

(defun accept-blend (parsed)
  (unless *batched*
    (%arrived (%now))
    (dolist (entry *rows*)
      (let ((newest (third entry)))
        (when (and newest (minusp (first newest)))
          (setf (first newest) (%sample-time *tick-at*))))))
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
(defvar *settled* (new #j:Object))

(defun keep-rows (key layout count data)
  (when (blended-p layout)
    ;; Arrival uploads the raw instance buffer immediately. If playback
    ;; still selects the same settled sample, ADVANCE must restore it
    ;; before drawing. Otherwise the camera follows the old CPU rows
    ;; while the GPU briefly renders the next packet.
    (setf (oget *settled* key) nil)
    (let* ((held (oget *row-at* key))
           (entry (if (eq held #j:undefined) nil held))
           (shot (list (if *batched* (%sample-time *tick-at*) -1.0) count (%floats data))))
      (if entry
          (setf (cdr entry) (list* layout (%push (cddr entry) shot)))
          (let ((fresh (list* key layout (list shot))))
            (push fresh *rows*)
            (setf (oget *row-at* key) fresh)))
      t)))

(defun keep-camera (camera eye projection)
  (let ((now (%sample-time *tick-at*)))
    (setf *camera-shots* (%push *camera-shots*
                                (list now 0 (new #j:Float32Array camera)
                                      (if eye (new #j:Float32Array eye) nil)
                                      (if projection (new #j:Float32Array projection) nil))))))

(defun %pair (history at)
  ;; Walk the existing list, skipping unstamped entries without copying it.
  ;; The first eligible adjacent pair has exactly the old filtered-list order.
  (let ((newer nil) (oldest nil))
    (dolist (shot history (list oldest oldest))
      (unless (minusp (first shot))
        (when (and newer (<= (first shot) at))
          (return (list shot newer)))
        (setf newer shot oldest shot)))))

(defun %weight (older newer at)
  (let ((span (- (first newer) (first older))))
    (if (<= span 0.0) 1.0 (max 0.0 (min 1.0 (/ (- at (first older)) span))))))

(defun keep-sample (history data)
  "Keep a typed array from this batch on the same timeline as instance rows."
  (let ((n (alen data)) (at (%sample-time *tick-at*)))
    (%push (when (and history (= n (second (first history)))
                      (<= 0 (- at (caar history)) .25))
             history)
           (list at n data))))

(defun frame-samples (history)
  "Return the two arrays bracketing the last ADVANCE and the fraction drawn."
  (destructuring-bind (older newer) (%pair history (or *frame-at* (caar history)))
    (values (third older) (third newer)
            (%weight older newer (or *frame-at* (caar history))))))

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
              (unless (or (string= how "") (string= how "id"))
                (push (list (/ (oget field "offset") 4) (oget field "components")
                            (string= how "angle"))
                      plan))))
          (setf (oget layout "$plan") (reverse plan)))
        held)))

(defun %id-at (layout)
  (let ((held (oget layout "$id")))
    (if (eq held #j:undefined)
        (let ((fields (oget layout "fields"))
              (at -1))
          (dotimes (f (alen fields))
            (let ((field (aget fields f)))
              (when (string= (%how field) "id")
                (setf at (/ (oget field "offset") 4)))))
          (setf (oget layout "$id") at))
        held)))

(define-kernel %mix-matched ((out :f32s) (a :f32s) (b :f32s) (w :num) (stride :num) (plan :i32s) (from :i32s))
  (let* ((tau (* 2 pi)))
    (for (r 0 (length b) stride)
      (let* ((src (aref from (floor (/ r stride)))))
        (when (>= src 0)
          (for (p 0 (length plan) 3)
            (let* ((base (aref plan p)) (width (aref plan (+ p 1))) (angle (aref plan (+ p 2))))
              (dotimes (c width)
                (let* ((x (aref a (+ src base c))) (d (- (aref b (+ r base c)) x)))
                  (when (/= angle 0) (setf d (- d (* tau (round (/ d tau))))))
                  (setf (aref out (+ r base c)) (+ x (* d w)))))))))))
  (return out))

(defun %from (a b stride id)
  (if (eq (oget b "$older") a)
      (oget b "$from")
      (let ((seen (new #j:Map))
            (from (new #j:Int32Array (floor (alen b) stride))))
        (loop for r from 0 below (alen a) by stride
              do ((oget seen "set") (aget a (+ r id)) r))
        (loop for r from 0 below (alen b) by stride
              for i from 0
              do (let ((src ((oget seen "get") (aget b (+ r id)))))
                   (setf (oget from i) (if (eq src #j:undefined) -1 src))))
        (setf (oget b "$older") a
              (oget b "$from") from))))

(define-kernel %mix-plan ((out :f32s) (a :f32s) (b :f32s) (w :num) (stride :num) (plan :i32s))
  (handler-case
   (progn
    (let* ((n (length b)) (tau (* 2 pi)))
    (for (p 0 (length plan) 3)
      (let* ((base (aref plan p)) (width (aref plan (+ p 1))) (angle (aref plan (+ p 2))))
        (for (r base n stride)
          (dotimes (c width)
            (let* ((i (+ r c)) (x (aref a i)) (d (- (aref b i) x)))
              (when (/= angle 0) (setf d (- d (* tau (round (/ d tau))))))
              (setf (aref out i) (+ x (* d w)))))))))
    (return 1))
   (error () (return 0))))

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
(defvar *spreads* (new #j:Object))

(defun spread (key fn)
  (setf (oget *spreads* key) fn))

(defun %deliver (key layout out)
  (let ((fn (oget *spreads* key)))
    (if (eq fn #j:undefined)
        (add-instances key layout (new #j:Uint8Array (oget out "buffer")))
        (funcall fn out))))

(defun %out (key n)
  (let ((held (oget *outs* key)))
    (if (or (eq held #j:undefined) (/= (alen held) n))
        (setf (oget *outs* key) (new #j:Float32Array n))
        held)))

(defun %run-mix-plan (out a b w stride plan)
  ;; Constructor failure (for example CSP) still takes the Lisp fallback.
  ;; Once compiled, the native kernel guards its own execution and reports
  ;; success, avoiding a Lisp exception scope for every equipment row.
  (if *%mix-plan-compiled*
      (= 1 (%mix-plan out a b w stride plan))
      (handler-case (= 1 (%mix-plan out a b w stride plan))
        (error () nil))))

(defun %mix-rows (key layout older newer w)
  (let* ((a (third older))
         (b (third newer))
         (n (alen b))
         (out (%out key n))
         (stride (/ (oget layout "stride") 4))
         (id (%id-at layout)))
    ((oget out "set") b)
    (when (>= id 0)
      (return-from %mix-rows
        (%mix-matched out a b w stride (%flat-plan layout) (%from a b stride id))))
    (when (and (= n (alen a))
               (%run-mix-plan out a b w stride (%flat-plan layout)))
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
  (let ((at (- (%sample-time (%now)) *delay*)))
    (setf *frame-at* at)
    (dolist (entry *rows*)
      (destructuring-bind (key layout &rest history) entry
        (destructuring-bind (older newer) (%pair history at)
          (when (and older
                     (= (second newer) (second (first history)))
                     (or (= (second older) (second newer)) (>= (%id-at layout) 0)))
            (let ((w (%weight older newer at)))
              (if (eq (oget *settled* key) newer)
                  (let ((out (oget *outs* key)))
                    (when (and *rows-from* (funcall *rows-from* key out))
                      (%deliver key layout out)))
                  (let ((out (%mix-rows key layout older newer w)))
                    (when *rows-from* (funcall *rows-from* key out))
                    (%deliver key layout out)
                    (setf (oget *settled* key) (if (or (eq older newer) (>= w 1.0)) newer nil)))))))))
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
  (setf *origin* nil *offset* nil *offsets* nil *last-stamp* nil
        *tick-at* nil *batched* nil *gap* .0167 *spread* .003)
  (setf *frame-at* nil *rows* '() *camera-shots* '() *last-arrival* nil *outs* (new #j:Object) *settled* (new #j:Object)
        *row-at* (new #j:Object) *spreads* (new #j:Object)))
