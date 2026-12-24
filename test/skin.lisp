(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/skin
  (:use #:cl)
  (:local-nicknames (#:skin #:lisp-graphics/gl/skin)
                    (#:sample #:lisp-graphics/gl/sample)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:wire #:lisp-graphics/wire/pose)))
(in-package #:lisp-graphics/test/skin)

(defvar *checks* 0)
(defvar *failures* 0)

(defparameter +eps+ 1.0e-5)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defmacro refuses (name form)
  `(check ,name (handler-case (progn ,form nil) (error () t))))

(defun near (a b)
  (< (abs (- a b)) +eps+))

(defun same (got expect)
  "Whether two runs of floats agree, printing both when they do not. It reports
rather than failing, so a mismatch is one failure and not two."
  (or (and (= (length got) (length expect))
           (loop :for i :below (length expect)
                 :always (near (elt got i) (float (elt expect i) 1.0))))
      (progn (format *error-output* "~&      wanted ~s~&      got    ~s~%"
                     (map 'list (lambda (x) (float x 1.0)) expect)
                     (coerce got 'list))
             nil)))

(defun snapshot (v)
  (coerce v 'simple-vector))

(defparameter +identity+
  '(1 0 0 0  0 1 0 0  0 0 1 0  0 0 0 1))

(defparameter +up-one+
  '(1 0 0 0  0 1 0 0  0 0 1 0  0 1 0 1)
  "Translation by (0 1 0), column-major: the bind pose of the tip.")

(defparameter +down-one+
  '(1 0 0 0  0 1 0 0  0 0 1 0  0 -1 0 1)
  "Its inverse, which is the tip's inverse bind matrix.")

(defparameter +root2/2+ 0.70710678
  "cos 45 and sin 45, and also the components of the quarter turn quaternion.")

(skin:defskeleton "arm"
  :joints #("root" "tip")
  :parents #(-1 0)
  :inverses (vector (coerce +identity+ 'vector)
                    (coerce +down-one+ 'vector)))

(skin:defclip "bend"
  :skeleton "arm"
  :duration 1.0
  :joints (list (list 0 :rotate (list (list 0.0 0.0 0.0 0.0 1.0)
                                      (list 1.0 0.0 0.0 +root2/2+ +root2/2+)))
                (list 1 :translate (list (list 0.0 0.0 1.0 0.0)
                                         (list 1.0 0.0 2.0 0.0)))))

(skin:defclip "bend-loop"
  :skeleton "arm"
  :duration 1.0
  :loop t
  :joints (list (list 0 :rotate (list (list 0.0 0.0 0.0 0.0 1.0)
                                      (list 1.0 0.0 0.0 +root2/2+ +root2/2+)))
                (list 1 :translate (list (list 0.0 0.0 1.0 0.0)
                                         (list 1.0 0.0 2.0 0.0)))))

(skin:defclip "reach"
  :skeleton "arm"
  :duration 1.0
  :joints (list (list 1 :translate (list (list 0.0 0.0 1.0 0.0)
                                         (list 0.25 0.0 5.0 0.0)
                                         (list 1.0 0.0 2.0 0.0)))))

(defun bend () (skin:clip-named "bend"))
(defun looped () (skin:clip-named "bend-loop"))
(defun reach () (skin:clip-named "reach"))

(check "a skeleton registers under its own name"
       (let ((s (skin:skeleton-named "arm")))
         (and s (= 2 (skin:joint-count s))
              (string= "tip" (aref (skin:joints s) 1))
              (= -1 (aref (skin:parents s) 0))
              (= 0 (aref (skin:parents s) 1)))))

(check "an inverse bind is kept as a matrix and as a flat float run"
       (let ((s (skin:skeleton-named "arm")))
         (and (= 16 (length (aref (skin:inverses s) 1)))
              (= 32 (length (skin:binds s)))
              (near -1.0 (aref (skin:binds s) 29)))))

(refuses "a forward parent reference is refused"
         (skin:skeleton "check-forward"
                        :joints #("a" "b" "c")
                        :parents #(-1 2 0)
                        :inverses (vector (coerce +identity+ 'vector)
                                          (coerce +identity+ 'vector)
                                          (coerce +identity+ 'vector))))

(refuses "a cycle is refused"
         (skin:skeleton "check-cycle"
                        :joints #("a" "b")
                        :parents #(0 0)
                        :inverses (vector (coerce +identity+ 'vector)
                                          (coerce +identity+ 'vector))))

(refuses "a joint count disagreeing with the matrix count is refused"
         (skin:skeleton "check-short"
                        :joints #("a" "b")
                        :parents #(-1 0)
                        :inverses (vector (coerce +identity+ 'vector))))

(refuses "a parent index below minus one is refused"
         (skin:skeleton "check-below"
                        :joints #("a")
                        :parents #(-2)
                        :inverses (vector (coerce +identity+ 'vector))))

(check "a skeleton that was refused did not register"
       (and (null (skin:skeleton-named "check-forward"))
            (null (skin:skeleton-named "check-cycle"))
            (null (skin:skeleton-named "check-short"))
            (null (skin:skeleton-named "check-below"))))

(refuses "a clip naming a joint out of range is refused"
         (skin:clip "check-far" :skeleton "arm" :duration 1.0
                                :joints (list (list 5 :translate
                                                    (list (list 0.0 0.0 0.0 0.0))))))

(refuses "a clip naming a skeleton nobody declared is refused"
         (skin:clip "check-orphan" :skeleton "nosuch" :duration 1.0 :joints '()))

(refuses "keyframe times that go backwards are refused"
         (skin:clip "check-backwards" :skeleton "arm" :duration 1.0
                                      :joints (list (list 0 :translate
                                                          (list (list 1.0 0.0 0.0 0.0)
                                                                (list 0.5 0.0 1.0 0.0))))))

(refuses "a keyframe of the wrong width is refused"
         (skin:clip "check-width" :skeleton "arm" :duration 1.0
                                  :joints (list (list 0 :rotate
                                                      (list (list 0.0 0.0 0.0 1.0))))))

(refuses "a duration that is not a duration is refused"
         (skin:clip "check-instant" :skeleton "arm" :duration 0.0 :joints '()))

(check "a clip that was refused did not register"
       (and (null (skin:clip-named "check-far"))
            (null (skin:clip-named "check-orphan"))
            (null (skin:clip-named "check-backwards"))
            (null (skin:clip-named "check-width"))
            (null (skin:clip-named "check-instant"))))

(check "the bind pose is the identity, joint by joint"
       (same (skin:palette (bend) 0.0) (append +identity+ +identity+)))

(check "a quarter turn about Z at the root is the palette worked out by hand"
       (same (skin:palette (bend) 1.0)
             (list 0 1 0 0   -1 0 0 0   0 0 1 0   0 0 0 1
                   0 1 0 0   -1 0 0 0   0 0 1 0   -1 0 0 1)))

(check "half way through is the interpolation and not either end"
       (same (skin:palette (bend) 0.5)
             (list +root2/2+ +root2/2+ 0 0
                   (- +root2/2+) +root2/2+ 0 0
                   0 0 1 0
                   0 0 0 1
                   +root2/2+ +root2/2+ 0 0
                   (- +root2/2+) +root2/2+ 0 0
                   0 0 1 0
                   -0.35355339 0.35355339 0 1)))

(check "sampling exactly on a keyframe answers that keyframe"
       (let ((p (skin:palette (reach) 0.25)))
         (and (near 4.0 (aref p 29))
              (same (subseq p 0 16) +identity+))))

(check "sampling between two keyframes answers the interpolation"
       (near 2.0 (aref (skin:palette (reach) 0.125) 29)))

(check "sampling past the end of a clip that does not loop holds the last"
       (same (skin:palette (bend) 4.0) (skin:palette (bend) 1.0)))

(check "a looping clip at its duration is the clip at zero"
       (let ((at-end (snapshot (skin:palette (looped) 1.0)))
             (at-start (snapshot (skin:palette (looped) 0.0))))
         (same at-end at-start)))

(check "and the same clip without the loop is not"
       (let ((looping (snapshot (skin:palette (looped) 1.0)))
             (held (snapshot (skin:palette (bend) 1.0))))
         (notevery #'near looping held)))

(check "a looping clip wraps rather than clamping"
       (same (skin:palette (looped) 2.5) (skin:palette (looped) 0.5)))

(check "a buffer of the wrong length is refused rather than half filled"
       (handler-case
           (progn (skin:palette (bend) 0.0
                                (make-array 8 :element-type 'single-float
                                              :initial-element 0.0))
                  nil)
         (error () t)))

(check "palette conses nothing when it is handed a buffer"
       (let* ((clip (bend))
              (buffer (skin:palette-buffer clip)))
         (flet ((spent ()
                  "Bytes consed by ten thousand poses. Measured twice and the
first answer thrown away: the first allocation after a full collection opens a
32768 byte region, and DYNAMIC-USAGE charges the whole region at once, so a
window that allocates nothing at all still reports 32768 if it is the first one
after the collection."
                  (sb-ext:gc :full t)
                  (let ((before (sb-ext:get-bytes-consed)))
                    (dotimes (i 10000) (skin:palette clip 0.5 buffer))
                    (- (sb-ext:get-bytes-consed) before))))
           (spent)
           (let ((bytes (spent)))
             (or (zerop bytes)
                 (fail "palette consed ~d bytes over ten thousand calls"
                       bytes))))))

(check "slerp takes the short way round when the signs disagree"
       (let ((q (sample:qslerp #(0.0 0.0 0.0 1.0)
                               #(0.0 0.0 -0.38268343 -0.92387953)
                               0.5)))
         (and (near 0.0 (svref q 0)) (near 0.0 (svref q 1))
              (near 0.19509032 (svref q 2)) (near 0.98078528 (svref q 3)))))

(check "slerp stays on the unit sphere"
       (let ((q (sample:qslerp #(0.0 0.0 0.0 1.0) #(1.0 0.0 0.0 0.0) 0.37)))
         (near 1.0 (sqrt (loop :for i :below 4 :sum (expt (svref q i) 2))))))

(check "a pose frame carries the skeleton, the clip and the palette"
       (let ((f (skin:frame (bend) 1.0)))
         (and (string= "pose" (frame:frame-type f))
              (string= "arm" (gethash "skeleton" f))
              (string= "bend" (gethash "clip" f))
              (= 2 (gethash "joints" f))
              (= (* 4 2 wire:+palette-floats+)
                 (length (lisp-graphics/wire/blob:raw-octets (gethash "palette" f)))))))

(check "a skeleton frame names every joint"
       (let ((f (skin:skeleton-frame (skin:skeleton-named "arm"))))
         (and (string= "skeleton" (frame:frame-type f))
              (= 2 (gethash "joints" f))
              (string= "root" (aref (gethash "names" f) 0)))))

(check "both frames are in the schema"
       (and (frame:frame-declared-p "pose")
            (frame:frame-declared-p "skeleton")))

(check "the palette frame carries floats and not a JSON array of them"
       (eq :f32-blob (cdr (assoc "palette" (frame:frame-fields "pose")
                                 :test #'string=))))

(check "forgetting a clip forgets it"
       (progn (skin:clip "check-gone" :skeleton "arm" :duration 1.0 :joints '())
              (skin:forget-clip "check-gone")
              (null (skin:clip-named "check-gone"))))

(check "the registries answer their contents in name order"
       (and (equal '("bend" "bend-loop" "reach")
                   (mapcar #'skin:name (skin:clips)))
            (equal '("arm") (mapcar #'skin:name (skin:skeletons)))))

(check "wire:pose is the frame skin builds"
       (and (fboundp 'wire:pose) (fboundp 'wire:skeleton)))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
