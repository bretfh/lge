(defpackage #:lisp-graphics/gl/skin
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:sample #:lisp-graphics/gl/sample)
                    (#:wire #:lisp-graphics/wire/pose))
  (:documentation "Skeletons and animation clips, declared in the image, and the
bone palette a pose is.

A PARENT INDEX IS ALWAYS STRICTLY LESS THAN ITS CHILD'S OWN, OR -1 FOR A ROOT,
AND THAT IS CHECKED AT DECLARATION. Everything here rests on it. The joints are
therefore topologically ordered by construction, so PALETTE walks them once from
zero upward and every parent's world matrix is already finished when the child
asks for it: no recursion, no visited set, no sort, no cost proportional to
depth. A skeleton that broke the rule would not be slow, it would be wrong -- a
child composed against whatever its parent's sixteen floats held from the
previous frame, which reads as one limb lagging a tick behind the rest and never
as an error. The rule also makes a cycle unrepresentable rather than a hang,
because a cycle needs a back edge and there are none.

PALETTE MUST NOT CONS, because it runs once per animated character per tick.
Every array it touches is a flat (simple-array single-float (*)) and its three
scratch matrices are stack allocated; lisp-graphics/gl/sample holds the arithmetic and
says why it does not use lisp-graphics/shared/math's representation.

The palette crosses to the browser and the clip does not. The client holds no
keyframes and does not know what a clip is, exactly as it holds no shader
source: sixteen floats per joint arrive already multiplied through the inverse
bind, and it draws them. lisp-graphics/wire/pose says why they arrive as a blob.

A clip holds the skeleton object it was declared against and not its name. That
buys the hot path a slot read instead of a table lookup, and costs one rule at
the REPL: redeclaring a skeleton does not reach the clips already declared over
it, so redeclare those too.")
  (:export #:skeleton #:defskeleton #:skeletons #:skeleton-named
           #:forget-skeleton
           #:clip #:defclip #:clips #:clip-named #:forget-clip
           #:name #:joints #:parents #:inverses #:binds #:joint-count
           #:clip-skeleton #:duration #:loopp #:tracks #:seconds
           #:palette #:palette-buffer
           #:frame #:skeleton-frame #:+matrix-floats+))
(in-package #:lisp-graphics/gl/skin)

(defvar *skeletons* (d:table))

(defvar *clips* (d:table))

(defconstant +matrix-floats+ 16
  "How many floats one joint contributes to a palette, so that nothing has to
spell 16. A constant and not a parameter: PALETTE multiplies by it in its inner
loop, and a special variable there is a generic multiply against a T, which
boxes a fixnum per joint in the one function whose contract is that it does
not.")

(defclass skeleton ()
  ((name :initarg :name :reader name)
   (joints :initarg :joints :reader joints)
   (parents :initarg :parents :reader parents)
   (inverses :initarg :inverses :reader inverses)
   (binds :initarg :binds :reader binds))
  (:documentation "One rig: a joint name per index, a parent index per joint,
and the matrix that takes a vertex out of the bind pose into joint space.

INVERSES AND BINDS ARE THE SAME MATRICES TWICE, both kept on purpose. INVERSES
is a vector of 16-element SIMPLE-VECTORs, which is what lisp-graphics/shared/math means
by a matrix and what a caller reading one back expects. BINDS is those matrices
laid end to end in one (simple-array single-float (*)), which is the only form
PALETTE can read without boxing a float per element. A skeleton is declared once
and posed sixty times a second, so the duplication is paid once."))

(defmethod print-object ((s skeleton) stream)
  (print-unreadable-object (s stream :type t)
    (format stream "~a ~d joints" (name s) (length (joints s)))))

(defun skeleton-named (name)
  (d:at (d:all *skeletons*) name))

(defun skeletons ()
  (sort (d:vals (d:all *skeletons*)) #'string< :key #'name))

(defun forget-skeleton (name)
  (d:drop! *skeletons* name))

(defun joint-count (skeleton)
  (length (joints skeleton)))

(defun %joint-names (name joints)
  (let ((n (length joints)))
    (when (zerop n)
      (error "skeleton ~a declares no joints; a rig with no joints has no ~
              palette and nothing can be skinned to it"
             name))
    (let ((out (make-array n)))
      (dotimes (j n out)
        (setf (svref out j) (string (elt joints j)))))))

(defun %parents (name parents count)
  "PARENTS as a (simple-array fixnum (*)), refusing anything that would break
the ordering invariant this file rests on."
  (unless (= count (length parents))
    (error "skeleton ~a names ~d joints and gives ~d parents; there is exactly ~
            one parent per joint"
           name count (length parents)))
  (let ((out (make-array count :element-type 'fixnum :initial-element -1)))
    (dotimes (j count out)
      (let ((p (elt parents j)))
        (unless (integerp p)
          (error "the parent of joint ~d of skeleton ~a is ~s and not a whole ~
                  number"
                 j name p))
        (unless (or (= p -1) (and (<= 0 p) (< p j)))
          (error "joint ~d of skeleton ~a names parent ~d, and ~a. A parent is ~
                  -1 for a root or an index strictly less than the child's own, ~
                  which is what lets a palette be computed in one forward pass"
                 j name p
                 (cond ((= p j) "a joint cannot be its own parent")
                       ((> p j)
                        "a forward reference would be composed against a parent ~
                         that has not been computed yet")
                       (t "there is no such joint"))))
        (setf (aref out j) p)))))

(defun %binds (name inverses count)
  "The inverse bind matrices twice: as matrices, and as one flat float run."
  (unless (= count (length inverses))
    (error "skeleton ~a names ~d joints and gives ~d inverse bind matrices; a ~
            joint with no inverse bind cannot be posed and a matrix with no ~
            joint has nothing to pose"
           name count (length inverses)))
  (let ((kept (make-array count))
        (flat (make-array (* +matrix-floats+ count)
                          :element-type 'single-float :initial-element 0.0)))
    (dotimes (j count (values kept flat))
      (let ((m (elt inverses j)))
        (unless (= +matrix-floats+ (length m))
          (error "the inverse bind of joint ~d of skeleton ~a has ~d elements; ~
                  a matrix is ~d, column-major"
                 j name (length m) +matrix-floats+))
        (let ((copy (make-array +matrix-floats+)))
          (dotimes (i +matrix-floats+)
            (let ((x (elt m i)))
              (unless (realp x)
                (error "element ~d of the inverse bind of joint ~d of skeleton ~
                        ~a is ~s and not a number"
                       i j name x))
              (setf (svref copy i) (float x 1.0)
                    (aref flat (+ (* j +matrix-floats+) i)) (float x 1.0))))
          (setf (svref kept j) copy))))))

(defun skeleton (name &key joints parents inverses &allow-other-keys)
  "Declare NAME as a rig: JOINTS named in index order, PARENTS one index per
joint, INVERSES one inverse bind matrix per joint.

A parent is -1 for a root or an index strictly less than the child's, which is
checked here and relied on everywhere. Answers the name, as every registering
function here does."
  (let* ((names (%joint-names name joints))
         (n (length names)))
    (multiple-value-bind (kept flat) (%binds name inverses n)
      (d:keep! *skeletons* name
               (make-instance 'skeleton
                              :name name :joints names
                              :parents (%parents name parents n)
                              :inverses kept :binds flat))))
  name)

(defmacro defskeleton (name &body options)
  `(skeleton ,name ,@options))

(defstruct (track (:constructor %track (translate rotate scale)))
  (translate nil)
  (rotate nil)
  (scale nil))

(defclass clip ()
  ((name :initarg :name :reader name)
   (skeleton :initarg :skeleton :reader clip-skeleton)
   (duration :initarg :duration :reader duration)
   (loopp :initarg :loopp :reader loopp)
   (tracks :initarg :tracks :reader tracks))
  (:documentation "One animation over one skeleton. TRACKS is a joint-indexed
SIMPLE-VECTOR holding a TRACK or NIL, and a joint with no track sits exactly
where its inverse bind puts it.

A CHANNEL THAT IS ABSENT IS NOT A CHANNEL OF ZEROES. A missing translation is
the origin, a missing rotation the identity and a missing scale one, so a clip
that only rotates declares only rotation and pays nothing per joint for the two
it left out. Writing them as constant tracks instead would triple the keyframe
data of every rig that only ever rotates, which is most of them."))

(defmethod print-object ((c clip) stream)
  (print-unreadable-object (c stream :type t)
    (format stream "~a over ~a ~,3fs~:[~; looping~]"
            (name c) (name (clip-skeleton c)) (duration c) (loopp c))))

(defun clip-named (name)
  (d:at (d:all *clips*) name))

(defun clips ()
  (sort (d:vals (d:all *clips*)) #'string< :key #'name))

(defun forget-clip (name)
  (d:drop! *clips* name))

(defun %keys (name joint kind decls width)
  "One channel's keyframes, each written (time . components), as a
SAMPLE:CHANNEL. Times must not go backwards: sampling walks them forward, so a
time out of order makes a span of negative length and the joint jumps."
  (let ((n (length decls)))
    (when (zerop n)
      (error "the ~a channel of joint ~d in clip ~a has no keyframes; a channel ~
              with nothing in it is an absent channel and should be left out"
             kind joint name))
    (let ((times (make-array n :element-type 'single-float
                               :initial-element 0.0))
          (values (make-array (* n width) :element-type 'single-float
                                          :initial-element 0.0)))
      (loop :for key :in decls
            :for i :from 0
            :do (unless (= (length key) (1+ width))
                  (error "keyframe ~d of the ~a channel of joint ~d in clip ~a ~
                          has ~d numbers; it is a time and ~d components"
                         i kind joint name (length key) width))
                (let ((at (float (first key) 1.0)))
                  (when (and (plusp i) (< at (aref times (1- i))))
                    (error "keyframe ~d of the ~a channel of joint ~d in clip ~
                            ~a is at ~,4f, before the one at ~,4f. Keyframe ~
                            times are non-decreasing"
                           i kind joint name at (aref times (1- i))))
                  (setf (aref times i) at)
                  (dotimes (c width)
                    (setf (aref values (+ (* i width) c))
                          (float (nth (1+ c) key) 1.0)))))
      (sample:channel times values width))))

(defun %tracks (name count decls)
  (let ((out (make-array count :initial-element nil)))
    (dolist (decl decls out)
      (destructuring-bind (index &key translate rotate scale) decl
        (unless (and (integerp index) (<= 0 index) (< index count))
          (error "clip ~a animates joint ~s and its skeleton has ~d joints, ~
                  numbered 0 to ~d. A palette is indexed by joint, so a track ~
                  outside that range has nowhere to be written"
                 name index count (1- count)))
        (when (svref out index)
          (error "clip ~a declares joint ~d twice; the second declaration would ~
                  replace the first and say nothing about it"
                 name index))
        (setf (svref out index)
              (%track (and translate (%keys name index "translate" translate 3))
                      (and rotate (%keys name index "rotate" rotate 4))
                      (and scale (%keys name index "scale" scale 3))))))))

(defun clip (name &key skeleton duration ((:loop looping) nil) joints
                    &allow-other-keys)
  "Declare NAME as an animation of DURATION seconds over the skeleton called
SKELETON, from JOINTS, each written (index &key translate rotate scale) with
each channel a list of keyframes written (time . components).

A rotation is a quaternion (x y z w) and is slerped; a translation and a scale
are three numbers each and are lerped. :LOOP says a sample past the end wraps
rather than holding the last keyframe. Answers the name, as every registering
function here does."
  (let* ((s (or (skeleton-named skeleton)
                (error "clip ~a animates skeleton ~a, which is not declared. A ~
                        clip cannot check a joint index against a skeleton it ~
                        cannot see, and an index past the end would read a ~
                        matrix that is not there"
                       name skeleton)))
         (n (joint-count s)))
    (unless (and (realp duration) (plusp duration))
      (error "clip ~a lasts ~s; a duration is a positive number of seconds, ~
              because a looping sample divides by it"
             name duration))
    (d:keep! *clips* name
             (make-instance 'clip :name name :skeleton s
                                  :duration (float duration 1.0)
                                  :loopp (and looping t)
                                  :tracks (%tracks name n joints))))
  name)

(defmacro defclip (name &body options)
  `(clip ,name ,@options))

(declaim (inline seconds))

(defun seconds (clip time)
  "TIME brought inside CLIP: wrapped when it loops, clamped when it does not. A
looping clip sampled exactly at its duration answers what it answers at zero,
which is what makes the seam invisible instead of a held frame."
  (let ((d (duration clip))
        (raw (if (typep time 'single-float) time (float time 1.0))))
    (declare (type single-float d raw) (optimize (speed 3) (safety 1)))
    (cond ((not (loopp clip)) (cond ((< raw 0.0) 0.0) ((> raw d) d) (t raw)))
          ((<= d 0.0) 0.0)
          (t (let ((k (- raw (* d (ffloor (/ raw d))))))
               (declare (type single-float k))
               (if (< k 0.0) (+ k d) k))))))

(defun palette-buffer (clip)
  "A buffer PALETTE can fill for CLIP. A caller posing the same skeleton every
tick allocates one of these once and hands it back forever."
  (make-array (* +matrix-floats+ (joint-count (clip-skeleton clip)))
              :element-type 'single-float :initial-element 0.0))

(defun palette (clip time &optional buffer)
  "CLIP sampled at TIME as a bone palette: sixteen floats per joint, in joint
order, ready for an :F32-BLOB.

BUFFER is filled and answered when it is given, and it must be exactly sixteen
floats per joint, because it is what goes on the wire. Without one a fresh array
is allocated, which is right for a declaration and wrong for a tick.

TWO PASSES, BOTH FORWARD, NEITHER RECURSIVE. The first writes each joint's world
matrix into its own sixteen, composing against its parent's sixteen, which is
already finished because a parent index is strictly less than its child's. The
second multiplies each of those by its inverse bind, in place. One pass cannot
do both: a child needs its parent's world matrix and the inverse bind has
already consumed it."
  (let* ((skeleton (clip-skeleton clip))
         (n (joint-count skeleton))
         (want (* +matrix-floats+ n))
         (out (or buffer (make-array want :element-type 'single-float
                                          :initial-element 0.0)))
         (parents (parents skeleton))
         (binds (binds skeleton))
         (tracks (tracks clip))
         (now (seconds clip time)))
    (declare (type (simple-array single-float (*)) out binds)
             (type (simple-array fixnum (*)) parents)
             (type simple-vector tracks)
             (type fixnum n want)
             (type single-float now)
             (optimize (speed 3) (safety 1)))
    (unless (= want (length out))
      (error "the palette buffer for clip ~a holds ~d floats and its skeleton ~
              needs ~d, being ~d joints of ~d"
             (name clip) (length out) want n +matrix-floats+))
    (let ((s (make-array 10 :element-type 'single-float :initial-element 0.0))
          (local (make-array 16 :element-type 'single-float
                                :initial-element 0.0))
          (work (make-array 16 :element-type 'single-float
                               :initial-element 0.0)))
      (declare (dynamic-extent s local work)
               (type (simple-array single-float (10)) s)
               (type (simple-array single-float (16)) local work))
      (dotimes (j n)
        (declare (type fixnum j))
        (let ((track (svref tracks j))
              (at (* j +matrix-floats+))
              (parent (aref parents j)))
          (declare (type fixnum at parent))
          (sample:vec3 (and track (track-translate track)) now s 0 0.0)
          (sample:quat (and track (track-rotate track)) now s 3)
          (sample:vec3 (and track (track-scale track)) now s 7 1.0)
          (sample:compose s local 0)
          (if (minusp parent)
              (sample:copy16 local 0 out at)
              (sample:mul16 out (* parent +matrix-floats+) local 0 out at))))
      (dotimes (j n)
        (declare (type fixnum j))
        (let ((at (* j +matrix-floats+)))
          (declare (type fixnum at))
          (sample:mul16 out at binds at work 0)
          (sample:copy16 work 0 out at))))
    out))

(defun skeleton-frame (skeleton)
  "SKELETON as the client will be told about it. It has to reach a client before
any pose naming it, the way a layout precedes a mesh."
  (wire:skeleton :name (name skeleton)
                 :joints (joint-count skeleton)
                 :names (joints skeleton)))

(defun frame (clip time &optional buffer)
  "CLIP at TIME as a pose frame. BUFFER is PALETTE's, so a sender that keeps one
allocates nothing here but the frame itself."
  (let ((s (clip-skeleton clip)))
    (wire:pose :skeleton (name s) :clip (name clip)
               :joints (joint-count s)
               :palette (wire:pack-palette (palette clip time buffer)
                                           (joint-count s)))))
