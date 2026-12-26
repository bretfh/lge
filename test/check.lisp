(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:blob #:lisp-graphics/wire/blob)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:build #:lisp-graphics/build/client)
                    (#:actors #:lisp-graphics/run/actors)
                    (#:fault #:lisp-graphics/run/fault)
                    (#:s #:lisp-graphics/shared/scalar)
                    (#:store #:lisp-graphics/ecs/store)
                    (#:world #:lisp-graphics/ecs/world)
                    (#:ecs #:lisp-graphics/ecs/component)
                    (#:ecs-iterate #:lisp-graphics/ecs/iterate)
                    (#:shader #:lisp-graphics/gl/shader)
                    (#:layout #:lisp-graphics/gl/layout)
                    (#:target #:lisp-graphics/gl/target)
                    (#:pass #:lisp-graphics/gl/pass)
                    (#:program #:lisp-graphics/gl/program)
                    (#:scene #:lisp-graphics/wire/scene)
                    (#:jzon #:com.inuoe.jzon)))
(in-package #:lisp-graphics/test)

(defvar *checks* 0)
(defvar *failures* 0)

(defparameter +line-limit+ 400
  "A file is one idea, and a file that has outgrown that is two files.")

(defparameter +whitespace+ '(#\Space #\Tab #\Newline #\Return))

(defparameter +js-forbidden+
  '("(sin " "(cos " "(tan " "(asin " "(acos " "(atan " "(float " "(case "
    ":local-nicknames")
  "Forms that compile on the server and fail or miscompile in the browser. The
trig functions and FLOAT are exported by JSCL and never defined, so calling one
is an undefined-function error inside a compiled function in the browser with
nothing on the server to say why. CASE miscompiles outright: it stored the cdr
of the value rather than the value. And a :LOCAL-NICKNAMES clause is a
compile-time error, because JSCL's DEFPACKAGE dispatches its options with ECASE
and has no arm for it.")

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun root ()
  (asdf:system-source-directory :lisp-graphics))

(defun src-files ()
  (remove-if (lambda (f) (char= #\. (char (file-namestring f) 0)))
             (directory (merge-pathnames "src/**/*.lisp" (root)))))

(defun client-files ()
  "The sources the cross-compiler reads, as the build itself lists them. Not
guessed from a directory: blob.lisp sits beside frame.lisp and only one of them
goes to the browser."
  (mapcar #'build:client-file build:*client-files*))

(defun lines-of (file)
  (with-open-file (in file)
    (loop :for line := (read-line in nil nil) :while line :collect line)))

(defun scan (file on-comment)
  "Walk FILE tracking whether it is inside a string, calling ON-COMMENT with the
line number of every comment, and answering the lines with the contents of every
string blanked out.

The blanking is what makes a rule about code a rule about code. Every rule below
greps, and every one of them would otherwise be answered by its own docstring
explaining the thing it forbids."
  (let ((in-string nil) (n 0) (out '()))
    (dolist (line (lines-of file) (nreverse out))
      (incf n)
      (let ((clean (make-string-output-stream)))
        (loop :with i := 0
              :while (< i (length line))
              :for c := (char line i)
              :do (cond ((and in-string (char= c #\\))
                         (incf i))
                        ((and (not in-string)
                              (char= c #\#)
                              (< (1+ i) (length line))
                              (char= #\\ (char line (1+ i))))
                         (write-string "   " clean)
                         (incf i 2))
                        ((char= c #\")
                         (setf in-string (not in-string))
                         (write-char c clean))
                        ((and (not in-string) (char= c #\;))
                         (funcall on-comment n)
                         (return))
                        (t (write-char (if in-string #\Space c) clean)))
                  (incf i))
        (push (get-output-stream-string clean) out)))))

(defun code-lines (file)
  (scan file (lambda (n) (declare (ignore n)))))

(defun commented-lines (file)
  (let ((found '()))
    (scan file (lambda (n) (push n found)))
    (nreverse found)))

(defun package-line (file)
  (find-if (lambda (l) (or (eql 0 (search "(defpackage" l)) (eql 0 (search "(in-package" l)))) (lines-of file)))

(defun expected-package (file)
  (let* ((dirs (pathname-directory file))
         (tail (subseq dirs (1+ (position "src" dirs :test #'equal)))))
    (list (format nil "#:lisp-graphics/~{~a/~}~a" tail (pathname-name file))
          (format nil "#:lisp-graphics~{/~a~}" tail))))

(defun skip-form (text i)
  "The index just past the form beginning at or after I."
  (let ((n (length text)))
    (loop :while (and (< i n) (member (char text i) +whitespace+))
          :do (incf i))
    (cond
      ((>= i n) i)
      ((char= #\( (char text i))
       (let ((depth 0))
         (loop :while (< i n)
               :do (let ((c (char text i)))
                     (cond ((and (char= c #\#) (< (1+ i) n)
                                 (char= #\\ (char text (1+ i))))
                            (incf i 2))
                           ((char= c #\() (incf depth) (incf i))
                           ((char= c #\)) (decf depth) (incf i))
                           (t (incf i)))
                     (when (zerop depth) (return i)))
               :finally (return i))))
      (t (loop :while (and (< i n) (not (member (char text i) +whitespace+)))
               :do (incf i)
               :finally (return i))))))

(defun without-server-arms (text)
  "TEXT with every #-JSCL-TARGET form removed.

The server arm of a reader conditional is code the browser never compiles, so a
rule about what JSCL can do must not be answered by it. Without this the shim
that exists so nothing calls (SIN X) is itself reported for containing (SIN X)."
  (let ((out (make-string-output-stream))
        (needle "#-jscl-target")
        (n (length text))
        (i 0))
    (loop :while (< i n)
          :do (if (and (<= (+ i (length needle)) n)
                       (string-equal needle text :start2 i :end2 (+ i (length needle))))
                  (setf i (skip-form text (+ i (length needle))))
                  (progn (write-char (char text i) out)
                         (incf i))))
    (get-output-stream-string out)))

(defun client-code (file)
  (without-server-arms (format nil "~{~a~%~}" (code-lines file))))

(defun offends (file needles)
  (let ((text (client-code file)))
    (some (lambda (bad) (search bad text :test #'char-equal)) needles)))

(defun exported-symbols ()
  "Every symbol every package under src/ says it exports, with its package."
  (loop :for package :in (list-all-packages)
        :for name := (package-name package)
        :when (uiop:string-prefix-p "LISP-GRAPHICS/" name)
          :append (loop :for s :being :the :external-symbols :of package
                        :collect (cons package s))))

(defun promised-p (symbol)
  "Whether a symbol the package exports is anything at all.

A function, a macro, a variable, a class or a type. Anything else is a name a
package offers and does not have, which a caller finds out by calling it and
getting an undefined function out of a package that says it has one."
  (or (fboundp symbol)
      (macro-function symbol)
      (boundp symbol)
      (find-class symbol nil)
      (handler-case (progn (typep 0 symbol) t) (error () nil))))

(defun dual-image-p (package)
  "Whether this package is cross-compiled for the browser as well as read here.

EXEMPT, AND THE EXEMPTION IS THE POINT OF THE RULE RATHER THAN A HOLE IN IT. A
DEFFRAME gives the sending image a constructor and the receiving image a reader
per field, and both images register the declaration -- so LISP-GRAPHICS/WIRE/VIEW exports
DRAWS-MESH, which exists in the browser and does not exist here, on purpose. A
rule that could not say so would be answered by deleting the exports that make
the wire one vocabulary."
  (let ((name (string-downcase (package-name package))))
    (and (uiop:string-prefix-p "lisp-graphics/" name)
         (member (concatenate 'string "src/" (subseq name (length "lisp-graphics/")))
                 build:*client-files* :test #'string=)
         t)))

(check "every symbol a package exports is something"
       (let ((missing (loop :for (package . symbol) :in (exported-symbols)
                            :unless (or (dual-image-p package)
                                        (promised-p symbol))
                              :collect (format nil "~a:~a"
                                               (package-name package)
                                               (symbol-name symbol)))))
         (when missing (fail "exported and undefined: ~{~a~^ ~}" missing))
         (null missing)))

(check "no comments under src/"
       (let ((bad (remove nil (mapcar (lambda (f)
                                        (let ((c (commented-lines f)))
                                          (when c (list (file-namestring f) c))))
                                      (src-files)))))
         (when bad (fail "commented: ~s" bad))
         (null bad)))

(check "no file over the line limit"
       (every (lambda (f) (<= (length (lines-of f)) +line-limit+)) (src-files)))

(check "src is ascii"
       (every (lambda (f)
                (every (lambda (l) (every (lambda (c) (< (char-code c) 128)) l))
                       (lines-of f)))
              (src-files)))

(check "a package is spelled the way its path is"
       (every (lambda (f)
                (let ((line (package-line f)))
                  (and line (member (string-right-trim ")" (subseq line (search "#:" line))) (expected-package f) :test #'string-equal))))
              (src-files)))

(check "there are no package.lisp files"
       (notany (lambda (f) (string= "package" (pathname-name f))) (src-files)))

(check "nothing the client loads names a form jscl does not have"
       (let ((bad (remove-if-not (lambda (f) (offends f +js-forbidden+))
                                 (client-files))))
         (when bad (fail "offending: ~s" (mapcar #'file-namestring bad)))
         (null bad)))

(check "every file the client loads is a file"
       (every #'probe-file (client-files)))

(defun scratch-file (text)
  (let ((f (merge-pathnames "test/scratch.lisp" (root))))
    (with-open-file (out f :direction :output :if-exists :supersede)
      (write-string text out))
    f))

(check "a character literal is not a string and not a comment"
       (let ((f (scratch-file "(defun f (c) (char= c #\\\"))
(defun g (c) (char= c #\\;))
(defun h () \"a docstring with a ; in it\" 1)
")))
         (unwind-protect (null (commented-lines f))
           (ignore-errors (delete-file f)))))

(check "a comment after a character literal is still a comment"
       (let ((f (scratch-file "(defun f (c) (char= c #\\\")) ; here
")))
         (unwind-protect (equal '(1) (commented-lines f))
           (ignore-errors (delete-file f)))))

(check "the rule can still see a violation"
       (let ((f (merge-pathnames "test/offender.lisp" (root))))
         (unwind-protect
              (progn (with-open-file (out f :direction :output :if-exists :supersede)
                       (format out "(defun f (x) (sin x))~%"))
                     (offends f +js-forbidden+))
           (ignore-errors (delete-file f)))))

(check "one is one" (= (blob:single-bits 1.0) #x3f800000))
(check "minus two is minus two" (= (blob:single-bits -2.0) #xc0000000))
(check "zero is zero" (= (blob:single-bits 0.0) 0))
(check "a third is a third" (= (blob:single-bits (/ 1.0 3.0)) #x3eaaaaab))
(check "a half is a half" (= (blob:single-bits 0.5) #x3f000000))
(check "the largest finite single" (= (blob:single-bits 3.4028235e38) #x7f7fffff))
(check "a denormal is a denormal" (= (blob:single-bits 1.4e-45) 1))
(check "a negative zero keeps its sign" (= (blob:single-bits -0.0) #x80000000))

(check "base64 pads the way base64 pads"
       (and (string= (blob:base64 #(77)) "TQ==")
            (string= (blob:base64 #(77 97)) "TWE=")
            (string= (blob:base64 #(77 97 110)) "TWFu")))

(check "a float blob is four bytes a float, little endian"
       (string= (blob:f32-blob #(1.0)) "AACAPw=="))

(check "a u16 blob is two bytes a number, little endian"
       (string= (blob:u16-blob #(1 258)) "AQACAQ=="))

(frame:defframe probe ()
  (seed :int)
  (name :string)
  (lit :bool)
  (verts :f32-blob))

(frame:defframe hello (:from :client)
  (schema :int))

(check "a frame declares itself" (frame:frame-declared-p "probe"))

(check "an inbound frame is read here and built there"
       (and (frame:frame-declared-p "hello")
            (fboundp 'hello-schema)
            (not (fboundp 'hello))))

(check "an inbound field is read as its declaration says"
       (let ((raw (make-hash-table :test 'equal)))
         (setf (gethash "type" raw) "hello"
               (gethash "schema" raw) 12.0d0)
         (eql 12 (hello-schema raw))))

(check "a direction that is not a direction does not compile"
       (handler-case
           (progn (macroexpand-1 '(frame:defframe bad (:from :nobody) (x :int)))
                  nil)
         (error () t)))

(check "a frame names its own type"
       (string= "probe" (gethash "type" (probe :seed 1))))

(check "a field arrives encoded, not as it was passed"
       (let ((f (probe :seed 3.7 :name "x" :lit t :verts #(1.0))))
         (and (= 4 (gethash "seed" f))
              (string= "x" (gethash "name" f))
              (eq t (gethash "lit" f))
              (search "\"verts\":\"AACAPw==\"" (jzon:stringify f)))))

(check "a field the browser left unset reads as nothing and not as NULL"
       (let ((parsed (jzon:parse "{\"type\":\"act\",\"name\":\"pointer\",\
\"action\":null,\"down\":true,\"x\":1,\"y\":2}")))
         (and (frame:absent-p (frame:field-of parsed "action"))
              (null (scene:act-action parsed))
              (string= "pointer" (scene:act-name parsed)))))

(check "an undeclared field is not a keyword the constructor takes"
       (handler-case (progn (apply #'probe '(:nope 1)) nil)
         (error () t)))

(check "a kind that is not a kind does not compile"
       (handler-case (progn (macroexpand-1 '(frame:defframe bad () (x :colour))) nil)
         (error () t)))

(check "the schema line is stable and says what it carries"
       (string= (frame:schema-line "probe" (frame:frame-fields "probe"))
                "probe:seed=int,name=string,lit=bool,verts=f32-blob,"))

(check "the schema hash stays inside 32 bits"
       (< -1 (frame:schema-hash) 4294967296))

(check "the schema hash does not care what order frames were declared in"
       (let* ((before (frame:schema-hash))
              (saved frame:*frames*)
              (after (progn (setf frame:*frames* (reverse frame:*frames*))
                            (frame:register "probe" (frame:frame-fields "probe"))
                            (frame:schema-hash))))
         (setf frame:*frames* saved)
         (= before after)))

(check "the schema hash moves when a field changes"
       (let ((before (frame:schema-hash))
             (saved frame:*frames*))
         (frame:register "probe" '(("seed" . :float)))
         (let ((after (frame:schema-hash)))
           (setf frame:*frames* saved)
           (/= before after))))

(check "an absent value is absent"
       (and (frame:absent-p nil) (not (frame:absent-p 0))))

(check "the registry can build what the generated constructor builds"
       (let ((a (probe :seed 1 :name "x" :lit t :verts #(1.0)))
             (b (frame:build "probe" :seed 1 :name "x" :lit t :verts #(1.0))))
         (every (lambda (k) (equalp (gethash k a) (gethash k b)))
                '("type" "seed" "name" "lit" "verts"))))

(check "the registry builds a frame this image has no constructor for"
       (let ((f (frame:build "hello" :schema 7)))
         (and (string= "hello" (frame:frame-type f))
              (eql 7 (frame:read-of "hello" "schema" f)))))

(check "a batch carries its tick's stamp and each frame's blobs as bytes after a header that places them"
       (let* ((f (probe :seed 1 :name "x" :lit t :verts #(1.0 2.0)))
              (out (multiple-value-bind (shape octets) (lisp-graphics/serve/batch::%shape f)
                     (lisp-graphics/serve/batch::%assemble (list (list "k" shape octets)))))
              (n (logior (aref out 0) (ash (aref out 1) 8) (ash (aref out 2) 16) (ash (aref out 3) 24)))
              (head (jzon:parse (sb-ext:octets-to-string out :start 4 :end (+ 4 n) :external-format :utf-8)))
              (entry (aref head 1))
              (base (logand (+ 4 n 3) (lognot 3)))
              (at (+ base (aref (gethash "b" entry) 0))))
         (and (realp (aref head 0))
              (string= "k" (gethash "k" entry))
              (= 0 (gethash "$b" (gethash "verts" (gethash "f" entry))))
              (= 8 (aref (gethash "b" entry) 1))
              (equalp (subseq out at (+ at 8)) #(0 0 128 63 0 0 0 64)))))

(check "the registry refuses a field the schema does not have"
       (handler-case (progn (frame:build "probe" :nope 1) nil)
         (error () t)))

(check "the registry refuses a frame nobody declared"
       (handler-case (progn (frame:build "nonesuch" :x 1) nil)
         (error () t)))

(check "a table keeps what it is given"
       (let ((tbl (d:table)))
         (d:keep! tbl "a" 1)
         (and (= 1 (d:at (d:all tbl) "a"))
              (null (d:at (d:all tbl) "b")))))

(check "a table drops what it is told to"
       (let ((tbl (d:table)))
         (d:keep! tbl "a" 1)
         (d:drop! tbl "a")
         (d:emptyp (d:all tbl))))

(check "claim answers the winner's object"
       (let ((tbl (d:table)))
         (d:claim tbl "a" :first)
         (eq :first (d:claim tbl "a" :second))))

(check "a box swaps under a pure function"
       (let ((b (d:box 1)))
         (d:swap! b #'1+)
         (= 2 (d:held b))))

(check "a delay is a whole number of wheel ticks"
       (every (lambda (hz)
                (let ((ms (* 1000 (actors:quantised (/ 1.0 hz)))))
                  (< (abs (- ms (round ms))) 1e-3)))
              '(15 20 24 30 50 60 72 100 144)))

(check "a page folding its pending looks reaches the pose the server reports"
       (let* ((k (lisp-graphics/shared/scalar:deg 0.13))
              (looks '((1 4.0 -2.0) (2 -7.5 1.0) (3 300.0 40.0) (4 -2.0 -90.0)))
              (yaw 0.3) (pitch 0.1))
         (dolist (l looks)
           (setf yaw (lisp-graphics/shared/scalar:wrap-angle (- yaw (* (second l) k)))
                 pitch (lisp-graphics/shared/scalar:clamp (- pitch (* (third l) k))
                                                 -1.55 1.55)))
         (let ((mine (lisp-graphics/shared/look:settle 0.3 0.1 (reverse looks)
                                              (- k) (- k) -1.55 1.55)))
           (and (< (abs (- (car mine) yaw)) 1e-5)
                (< (abs (- (cdr mine) pitch)) 1e-5)
                (equal (lisp-graphics/shared/look:unacked (reverse looks) 2)
                       '((4 -2.0 -90.0) (3 300.0 40.0)))))))

(check "a frame between two palettes is the straight line between them"
       (let ((out (make-array 4 :element-type 'single-float))
             (was (make-array 4 :element-type 'single-float :initial-contents '(0.0 2.0 -1.0 10.0)))
             (now (make-array 4 :element-type 'single-float :initial-contents '(1.0 4.0 1.0 10.0))))
         (lisp-graphics/shared/mix:mix-floats out was now 0.25 4)
         (and (< (abs (- (aref out 0) 0.25)) 1e-6)
              (< (abs (- (aref out 1) 2.5)) 1e-6)
              (< (abs (- (aref out 2) -0.5)) 1e-6)
              (< (abs (- (aref out 3) 10.0)) 1e-6))))

(check "a rate nobody would think twice about is expressible"
       (plusp (actors:quantised (/ 1.0 60))))

(actors:boot)

(check "a tick is handed a single float and not a double"
       (let ((seen (d:box nil)))
         (actors:repeat 0.01 (lambda (s) (d:put! seen s)) :as :probe-type)
         (sleep 0.3)
         (actors:cancel :probe-type)
         (typep (d:held seen) 'single-float)))

(check "a tick that throws is recorded rather than lost"
       (progn
         (fault:forget-faults)
         (actors:repeat 0.01
                        (lambda (s) (declare (ignore s)) (error "a deliberate tick"))
                        :as :probe-throw :what "a probe tick")
         (sleep 0.3)
         (actors:cancel :probe-throw)
         (find "a deliberate tick" (fault:faults)
               :key (lambda (f) (princ-to-string (fault:condition-of f)))
               :test #'string=)))

(check "a tick that throws does not stop the ticks after it"
       (let ((n (d:box 0)))
         (actors:repeat 0.01
                        (lambda (s)
                          (declare (ignore s))
                          (d:swap! n #'1+)
                          (when (< (d:held n) 3) (error "still going")))
                        :as :probe-survive :what "a probe tick")
         (sleep 0.4)
         (actors:cancel :probe-survive)
         (> (d:held n) 5)))

(check "sixty a second is sixty a second and not what the wheel's millisecond makes it"
       (let ((stamps (d:box '())))
         (actors:repeat (/ 1.0 60)
                        (lambda (s)
                          (declare (ignore s))
                          (d:swap! stamps (lambda (all) (cons (get-internal-real-time) all))))
                        :as :probe-rate :what "a probe tick")
         (sleep 2.0)
         (actors:cancel :probe-rate)
         (let* ((all (reverse (d:held stamps)))
                (span (/ (- (car (last all)) (first all))
                         (float internal-time-units-per-second 1.0)))
                (hz (/ (1- (length all)) span)))
           (< 58.0 hz 62.0))))

(check "a cancelled tick stops rather than arming itself again"
       (let ((n (d:box 0)))
         (actors:repeat 0.01 (lambda (s) (declare (ignore s)) (d:swap! n #'1+))
                        :as :probe-stop :what "a probe tick")
         (sleep 0.2)
         (actors:cancel :probe-stop)
         (let ((was (d:held n)))
           (sleep 0.2)
           (= was (d:held n)))))

(actors:leave)
(fault:forget-faults)

(ecs:defcomponent spot (x :f32) (y :f32))
(ecs:defcomponent speed (dx :f32))
(ecs:defcomponent mark (n :u32))

(defun fresh-world (&optional (n 0))
  (setf world:*world* (world:make-world))
  (ensure-spot-store)
  (ensure-speed-store)
  (ensure-mark-store)
  (dotimes (i n)
    (let ((e (world:spawn)))
      (add-spot e :x (float i 1.0) :y 0.0)
      (add-speed e :dx 2.0)
      (when (zerop (mod i 3)) (add-mark e :n i)))))

(check "a store agrees with a hash table over ten thousand edits"
       (progn
         (fresh-world)
         (let ((model (make-hash-table))
               (store (world:store-of +spot-id+))
               (bad nil))
           (dotimes (i 10000)
             (let ((e (random 200)))
               (if (zerop (random 2))
                   (progn (store:add-row store e) (setf (gethash e model) t))
                   (progn (store:drop-row store e) (remhash e model)))
               (unless (eq (store:hasp store e) (and (gethash e model) t))
                 (setf bad (list i e)))))
           (and (null bad)
                (= (hash-table-count model) (store:store-count store))
                (loop :for e :being :the :hash-keys :of model
                      :always (= e (aref (store:store-dense store)
                                         (store:row store e))))))))

(check "a component reads back what it was given"
       (progn (fresh-world 10)
              (and (= 3.0 (spot-x 3)) (= 2.0 (speed-dx 3)) (= 6 (mark-n 6)))))

(check "an entity without a component says which one it has not got"
       (progn (fresh-world 10)
              (handler-case (progn (mark-n 1) nil)
                (error (e) (search "mark" (princ-to-string e))))))

(check "do-entities visits the intersection and nothing else"
       (progn (fresh-world 12)
              (let ((seen '()))
                (ecs-iterate:do-entities (e mark spot)
                  (push e seen))
                (equal '(0 3 6 9) (sort seen #'<)))))

(check "dropping a component takes an entity out of the intersection"
       (progn (fresh-world 12)
              (drop-speed 4)
              (let ((n 0))
                (ecs-iterate:do-entities (e spot speed) (declare (ignore e)) (incf n))
                (= 11 n))))

(check "killing an entity takes it out of every store"
       (progn (fresh-world 12)
              (world:kill 6)
              (and (= 11 (ecs-iterate:rows-of 'spot))
                   (= 11 (ecs-iterate:rows-of 'speed))
                   (= 3 (ecs-iterate:rows-of 'mark)))))

(check "a ref does not follow an index that was reused"
       (progn (fresh-world 4)
              (let ((r (world:ref-of 2)))
                (world:kill 2)
                (let ((again (world:spawn)))
                  (and (= 2 again) (null (world:index-of r)))))))

(check "with-columns reaches a row the loop did not visit"
       (progn (fresh-world 6)
              (ecs-iterate:with-columns ((px spot x))
                (and (= 0.0 (aref px 0)) (= 5.0 (aref px 5))))))

(check "a field kind that is not a kind does not compile"
       (handler-case (progn (macroexpand-1 '(ecs:defcomponent bad (x :colour))) nil)
         (error () t)))

(check "do-entities over a hundred thousand conses nothing"
       (progn
         (fresh-world 0)
         (dotimes (i 100000)
           (let ((e (world:spawn)))
             (add-spot e :x 1.0 :y 2.0)
             (add-speed e :dx 0.5)))
         (flet ((pass ()
                  (ecs-iterate:do-entities (e spot speed)
                    (incf (spot-x e) (speed-dx e)))))
           (pass)
           (sb-ext:gc :full t)
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 10) (pass))
             (< (- (sb-ext:get-bytes-consed) before) 4096)))))

(shader:define-shader-entity lit () ())
(shader:define-class-shader (lit :fragment)
  "vec3 light(vec3 c) { return c * 2.0; }")

(shader:define-shader-entity fogged () ())
(shader:define-class-shader (fogged :fragment 10)
  "vec3 fog(vec3 c) { return c * 0.5; }")

(shader:define-shader-entity surface (lit fogged) ())
(shader:define-class-shader (surface :fragment 100)
  "void main() { frag = vec4(fog(light(vec3(1.0))), 1.0); }")

(defun source-of (name)
  (shader:effective-source name :fragment))

(check "a shader is every fragment along the precedence list"
       (let ((text (source-of 'surface)))
         (and (search "light(vec3 c)" text)
              (search "fog(vec3 c)" text)
              (search "void main" text))))

(check "a fragment comes before the one that calls it"
       (let ((text (source-of 'surface)))
         (< (search "light(vec3 c)" text)
            (search "fog(vec3 c)" text)
            (search "void main" text))))

(check "the version line goes on exactly once, and first"
       (progn
         (shader:entity-program 'surface)
         (let ((text (program:fragment (program:named "surface"))))
           (and (zerop (search "#version 300 es" text))
                (null (search "#version" text :start2 15))))))

(check "a class with no shader of that type answers nothing"
       (null (shader:effective-source 'surface :vertex)))

(check "redefining a mixin moves the mixin and everything under it"
       (let ((heard '()))
         (let ((shader:*on-change* (lambda (n) (push n heard))))
           (shader:define-class-shader (lit :fragment)
             "vec3 light(vec3 c) { return c * 3.0; }"))
         (and (member 'lit heard)
              (member 'surface heard)
              (search "c * 3.0" (source-of 'surface)))))

(check "a class can refuse what a mixin insists on"
       (progn
         (setf (shader:inhibited (find-class 'surface)) '((fogged . :fragment)))
         (shader:recompute 'surface)
         (let ((text (source-of 'surface)))
           (and (search "light(vec3 c)" text)
                (not (search "fog(vec3 c)" text))))))

(check "and takes it back when it stops refusing"
       (progn
         (setf (shader:inhibited (find-class 'surface)) '())
         (shader:recompute 'surface)
         (and (search "fog(vec3 c)" (source-of 'surface)) t)))

(check "a shader entity becomes a program under its own name"
       (progn
         (shader:entity-program 'surface :uniforms '("u_time"))
         (let ((p (program:named "surface")))
           (and p (search "void main" (program:fragment p))))))

(check "the shims agree with the host"
       (every (lambda (x)
                (and (< (abs (- (s:sin* x) (sin x))) 1e-6)
                     (< (abs (- (s:cos* x) (cos x))) 1e-6)))
              '(0.0 0.5 1.0 -1.0 3.0)))

(check "clamp clamps" (and (= 0 (s:clamp -1 0 1)) (= 1 (s:clamp 9 0 1))))

(check "an angle wraps into the half-open turn"
       (every (lambda (a)
                (and (<= (- s:+pi+) (s:wrap-angle a)) (< (s:wrap-angle a) s:+pi+)))
              (list 0.0 s:+pi+ (* 3 s:+pi+) (- (* 5 s:+pi+)))))

(check "approach arrives and does not overshoot"
       (and (= 10 (s:approach 9.5 10 1)) (= 5 (s:approach 4 10 1))))

(layout:deflayout "check-sprite"
  (offset 2 :u16) (angle 1 :u16) (size 1 :u16) (tint 4 :u8 :normalise t))

(layout:deflayout "check-rigged"
  (pos 3 :f32) (joints 4 :u8 :integer t) (weights 4 :u8 :normalise t))

(check "a layout derives its stride"
       (and (= 12 (layout:stride (layout:named "check-sprite")))
            (= 20 (layout:stride (layout:named "check-rigged")))))

(check "every field lands on a multiple of its own width"
       (every (lambda (f)
                (zerop (mod (layout:field-offset f)
                            (layout:kind-size (layout:field-kind f)))))
              (append (layout:fields (layout:named "check-sprite"))
                      (layout:fields (layout:named "check-rigged")))))

(check "the stride is what the offsets say it is"
       (let* ((l (layout:named "check-sprite"))
              (last (car (last (layout:fields l)))))
         (>= (layout:stride l)
             (+ (layout:field-offset last)
                (* (layout:field-components last)
                   (layout:kind-size (layout:field-kind last)))))))

(check "a field is found by name and refused by absence"
       (and (= 8 (layout:offset-of (layout:named "check-sprite") 'tint))
            (null (ignore-errors
                   (layout:offset-of (layout:named "check-sprite") 'nose)))))

(check "a buffer that is not a whole number of rows is refused"
       (and (= 40 (layout:row-count (layout:named "check-sprite") 480))
            (null (ignore-errors
                   (layout:row-count (layout:named "check-sprite") 481)))))

(check "a layout naming a kind that is not declared does not compile"
       (null (ignore-errors (layout:layout "check-bad" '(a 1 :f64)))))

(check "an attribute wider than four components does not compile"
       (null (ignore-errors (layout:layout "check-bad" '(a 9 :f32)))))

(check "a normalised float does not compile"
       (null (ignore-errors (layout:layout "check-bad" '(a 1 :f32 :normalise t)))))

(check "a field that is both normalised and integer does not compile"
       (null (ignore-errors
              (layout:layout "check-bad" '(a 4 :u8 :normalise t :integer t)))))

(check "a layout with no fields does not compile"
       (null (ignore-errors (layout:layout "check-bad"))))

(check "the wire form carries a location per field, in declaration order"
       (let ((fields (gethash "fields" (layout:wire "check-sprite"))))
         (and (= 4 (length fields))
              (loop :for i :below 4
                    :always (= i (gethash "location" (aref fields i))))
              (string= "UNSIGNED_BYTE" (gethash "type" (aref fields 3)))
              (eq t (gethash "normalise" (aref fields 3))))))

(check "an octet vector goes to base64 without being rounded first"
       (string= "AAEC/f7/"
                (blob:u8-blob (make-array 6 :element-type '(unsigned-byte 8)
                                            :initial-contents
                                            '(0 1 2 253 254 255)))))

(check "u8-blob is a declared field kind"
       (member :u8-blob frame:+kinds+))

(check "everything under src/shared reaches both images"
       (let* ((named (mapcar #'file-namestring (client-files)))
              (stray (remove-if
                      (lambda (f) (member (file-namestring f) named :test #'string=))
                      (directory (merge-pathnames "src/shared/*.lisp" (root))))))
         (when stray
           (fail "under src/shared and not in *client-files*: ~{~a~^ ~}"
                 (mapcar #'file-namestring stray)))
         (null stray)))

(check "the client knows every enum a layout can name"
       (let ((text (format nil "~{~a~%~}"
                           (lines-of (build:client-file "src/client/gl")))))
         (every (lambda (kind)
                  (or (search (format nil "\"~a\"" (layout:kind-gl (first kind))) text)
                      (fail "no gl constant named ~a, which layout kind ~s needs"
                            (layout:kind-gl (first kind)) (first kind))))
                layout:+kinds+)))

(check "the default framebuffer is declared without anyone declaring it"
       (let ((screen (target:named target:+screen+)))
         (and screen (target:screenp screen) (zerop (target:width screen)))))

(check "every frame the renderer needs is in the schema"
       (every (lambda (name)
                (or (frame:frame-declared-p name)
                    (fail "no frame named ~a is declared" name)))
              '("mesh" "unmesh" "render" "view" "draws" "look")))

(check "a listener that throws does not stop the ones either side of it"
       (let ((heard '()))
         (shader:watch :check-first-throws
                       (lambda (name) (declare (ignore name))
                         (error "a deliberate listener")))
         (shader:watch :check-survives (lambda (name) (push name heard)))
         (shader:watch :check-last-throws
                       (lambda (name) (declare (ignore name))
                         (error "a deliberate listener")))
         (unwind-protect
              (progn (shader:recompute 'lit) (member 'lit heard))
           (shader:unwatch :check-first-throws)
           (shader:unwatch :check-survives)
           (shader:unwatch :check-last-throws))))

(check "a pass binding a texture that is not declared is refused"
       (and (null (ignore-errors
                   (pass:pass "check-unbound" :program "surface" :target "screen"
                              :textures (list (cons "nope" "u_nope")))))
            (null (pass:named "check-unbound"))))

(check "no makefile target is defined twice"
       (let* ((lines (lines-of (merge-pathnames "Makefile" (root))))
              (names (loop :for line :in lines
                           :for colon := (position #\: line)
                           :when (and colon (plusp colon)
                                      (alpha-char-p (char line 0))
                                      (not (search ".PHONY" line))
                                      (not (find #\= line :end colon)))
                             :collect (subseq line 0 colon)))
              (twice (remove-duplicates
                      (remove-if (lambda (n) (= 1 (count n names :test #'string=)))
                                 names)
                      :test #'string=)))
         (when twice
           (fail "defined more than once in the Makefile: ~{~a~^ ~}. Make keeps ~
                  the last recipe and warns on stderr, where a test suite never ~
                  looks: the target runs and does something else"
                 twice))
         (null twice)))

(check "a rig's eye is where the orbit matrix puts the camera"
       (let ((rig (lisp-graphics/camera/rig:make-rig :x 3.0 :y 2.0 :z -1.0 :yaw 0.7 :pitch -0.3
                                            :zoom 6.0 :want 6.0 :shoulder 0.5 :rise 1.2)))
         (lisp-graphics/camera/rig:tick! rig 0.1)
         (multiple-value-bind (ex ey ez) (lisp-graphics/camera/rig:eye rig)
           (let ((p (lisp-graphics/shared/math:m4transform-point
                     (lisp-graphics/shared/look:orbit 3.0 2.0 -1.0 0.7 -0.3 6.0 0.5 1.2)
                     (lisp-graphics/shared/math:v3 ex ey ez))))
             (< (+ (abs (aref p 0)) (abs (aref p 1)) (abs (aref p 2))) 1.0e-4)))))

(check "a wall pulls the boom in at once and lets it out slowly"
       (let ((rig (lisp-graphics/camera/rig:make-rig :zoom 10.0 :want 10.0))
             (wall 4.0))
         (flet ((ray (x y z dx dy dz far)
                  (declare (ignore x y z dx dy dz))
                  (and wall (< wall far) wall)))
           (lisp-graphics/camera/rig:tick! rig 0.016 #'ray)
           (let ((in (lisp-graphics/camera/rig:rig-boom rig)))
             (setf wall nil)
             (lisp-graphics/camera/rig:tick! rig 0.016 #'ray)
             (let ((out (lisp-graphics/camera/rig:rig-boom rig)))
               (and (< (abs (- in 3.7)) 1.0e-4) (< in out 5.0)))))))

(check "swing-back starts on a change of held movement and a held button stops it"
       (let ((rig (lisp-graphics/camera/rig:make-rig :yaw 1.0)))
         (lisp-graphics/camera/rig:follow! rig 0.0 0.016 0 '(:forward))
         (let ((moved (lisp-graphics/camera/rig:rig-yaw rig)))
           (dotimes (i 200) (lisp-graphics/camera/rig:follow! rig 0.0 0.016 0 '(:forward)))
           (let ((home (lisp-graphics/camera/rig:rig-yaw rig)))
             (setf (lisp-graphics/camera/rig:rig-yaw rig) 1.0)
             (lisp-graphics/camera/rig:follow! rig 0.0 0.016 2 '(:back))
             (and (< moved 1.0) (< (abs home) 1.0e-4)
                  (= 1.0 (lisp-graphics/camera/rig:rig-yaw rig))
                  (null (lisp-graphics/camera/rig:rig-returning rig)))))))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
