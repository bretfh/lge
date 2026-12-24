(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/audio
  (:use #:cl)
  (:local-nicknames (#:frame #:lisp-graphics/wire/frame)
                    (#:build #:lisp-graphics/build/client)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:thr #:lisp-graphics/audio/throttle)
                    (#:snd #:lisp-graphics/audio/sound)
                    (#:emitter #:lisp-graphics/audio/emitter)
                    (#:space #:lisp-graphics/audio/space)
                    (#:wire-space #:lisp-graphics/wire/space)
                    (#:game #:lisp-graphics/game/protocol)
                    (#:resend #:lisp-graphics/game/resend)))
(in-package #:lisp-graphics/test/audio)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun root ()
  (asdf:system-source-directory :lisp-graphics))

(defun refused (thunk)
  "Whether THUNK signalled. What every declaration check below is asking."
  (handler-case (progn (funcall thunk) nil)
    (error () t)))

(defun octets (n &optional (fill 7))
  (make-array n :element-type '(unsigned-byte 8) :initial-element fill))

(defun clips (&rest sizes)
  (mapcar (lambda (n) (octets n)) sizes))

(check "a sound with clips, a bus, a gain and an interval registers"
       (progn (snd:forget "check-swing")
              (snd:defsound "check-swing"
                :clips (clips 64 64 64) :bus "sfx" :gain 0.8 :interval 200)
              (let ((found (snd:named "check-swing")))
                (and found
                     (= 3 (length (snd:clips found)))
                     (string= "sfx" (snd:bus found))
                     (= 200.0 (snd:interval found))
                     (null (snd:looping found))))))

(check "a sound with no clips is refused"
       (and (refused (lambda () (snd:sound "check-mute" :clips '())))
            (refused (lambda () (snd:sound "check-mute")))
            (null (snd:named "check-mute"))))

(check "the complaint about no clips says what a clip is"
       (handler-case (progn (snd:sound "check-mute" :clips '()) nil)
         (error (e) (search "octet" (princ-to-string e)))))

(check "a clip that is not octets is refused"
       (and (refused (lambda ()
                       (snd:sound "check-path" :clips (list "sfx/swing.ogg"))))
            (refused (lambda () (snd:sound "check-empty" :clips (clips 0))))
            (null (snd:named "check-path"))))

(check "an unknown bus is refused"
       (and (refused (lambda ()
                       (snd:sound "check-bus" :clips (clips 8) :bus "musick")))
            (null (snd:named "check-bus"))))

(check "the complaint about a bus lists the buses there are"
       (handler-case
           (progn (snd:sound "check-bus" :clips (clips 8) :bus "nope") nil)
         (error (e) (every (lambda (bus) (search bus (princ-to-string e)))
                           snd:+buses+))))

(check "a negative interval is refused"
       (and (refused (lambda ()
                       (snd:sound "check-gap" :clips (clips 8) :interval -1)))
            (refused (lambda ()
                       (snd:sound "check-gap" :clips (clips 8) :interval "soon")))
            (null (snd:named "check-gap"))))

(check "a negative gain is refused"
       (and (refused (lambda ()
                       (snd:sound "check-loud" :clips (clips 8) :gain -0.5)))
            (null (snd:named "check-loud"))))

(check "an interval and a gain arrive as floats whatever they were written as"
       (progn (snd:forget "check-whole")
              (snd:defsound "check-whole" :clips (clips 8) :interval 150 :gain 1)
              (let ((found (snd:named "check-whole")))
                (and (typep (snd:interval found) 'single-float)
                     (typep (snd:gain found) 'single-float)))))

(check "a clip becomes a URL under the asset path and not one made up here"
       (let ((found (snd:named "check-swing")))
         (every (lambda (u) (eql 0 (search "/asset/sound/check-swing/" u)))
                (snd:urls found))))

(check "a clip becomes a URL and the octets stay behind"
       (let ((found (snd:named "check-swing")))
         (and (= 3 (length (snd:urls found)))
              (every #'stringp (snd:urls found))
              (every (lambda (u) (eql 0 (search "/" u))) (snd:urls found))
              (= 3 (length (remove-duplicates (snd:urls found) :test #'string=))))))

(check "every declared sound is answered in name order"
       (let ((names (mapcar #'snd:name (snd:sounds))))
         (equal names (sort (copy-list names) #'string<))))

(check "forgetting a sound drops it"
       (progn (snd:sound "check-gone" :clips (clips 8))
              (snd:forget "check-gone")
              (null (snd:named "check-gone"))))

(check "every sound frame the client will be sent is declared"
       (and (frame:frame-declared-p "sounds")
            (frame:frame-declared-p "play")))

(check "the sounds frame carries the fields the client reads"
       (equal '("buses" "table") (mapcar #'car (frame:frame-fields "sounds"))))

(check "the play frame carries the fields the client reads"
       (equal '("clip" "name" "source" "gain" "x" "y" "z")
              (mapcar #'car (frame:frame-fields "play"))))

;;; --- emitters: a noise that is being made somewhere, or nowhere ---

(snd:forget "check-hum")
(snd:defsound "check-hum" :clips (clips 48 48) :bus "ambience" :looping t)

(check "the emit frame carries the fields the client reads"
       (equal '("clip" "offset" "id" "name" "stop" "x" "y" "z"
                "gain" "ref" "rolloff" "occlusion" "detune" "fade")
              (mapcar #'car (frame:frame-fields "emit"))))

(check "an emitter is a state and setting it again is moving it"
       (progn (emitter:hush)
              (emitter:emit "check-one" "check-hum" :x 1.0 :y 2.0 :z 3.0)
              (emitter:emit "check-one" "check-hum" :x 9.0 :y 2.0 :z 3.0)
              (and (= 1 (length (emitter:emitters)))
                   (= 9.0 (emitter:x-of (emitter:named "check-one"))))))

;; A BED IS AN EMITTER WITH NO POSITION AT ALL, which is the case the loops
;; alist could not express: it is keyed by bus, so a game has one and asking for
;; a second replaces the first. An indoor room tone against an outdoor wind is
;; two of them at once and it is the ordinary ambience arrangement.
(check "an emitter with no position at all is a bed"
       (progn (emitter:hush)
              (emitter:emit "check-bed" "check-hum" :gain 0.5)
              (let ((e (emitter:named "check-bed")))
                (and e
                     (null (emitter:placedp e))
                     (null (emitter:x-of e))
                     (= 0.5 (emitter:gain-of e))))))

(check "two beds sound at once, which one loop per bus could not"
       (progn (emitter:hush)
              (emitter:emit "check-inside" "check-hum" :gain 0.8)
              (emitter:emit "check-outside" "check-hum" :gain 0.2)
              (= 2 (length (emitter:emitters)))))

;; TWO OF THE THREE IS REFUSED AND NOT COMPLETED. The coordinate that would be
;; invented is zero and zero is a real place -- PLAY-FRAME's rule, in the same
;; words, one frame along.
(check "an emitter given two of three coordinates is refused"
       (and (refused (lambda () (emitter:emit "check-half" "check-hum"
                                              :x 1.0 :y 2.0)))
            (refused (lambda () (emitter:emit "check-half" "check-hum" :z 3.0)))
            (null (emitter:named "check-half"))))

(check "an emitter carries a detune and a fade onto the wire"
       (progn (emitter:hush)
              (emitter:emit "check-tuned" "check-hum" :x 0.0 :y 0.0 :z 0.0
                            :detune 7.0 :fade 0.4)
              (let ((f (emitter:frame-of (emitter:named "check-tuned"))))
                (and (= 7.0 (frame:read-of "emit" "detune" f))
                     (= 0.4 (frame:read-of "emit" "fade" f))))))

;; A STOP IS THE OTHER HALF OF A START. Silencing carries the fade the emitter
;; was made with, so a game that gave a fitting a third of a second to come up
;; does not have to say so a second time to get a third of a second back.
(check "silencing an emitter carries the fade it was emitted with"
       (progn (emitter:hush)
              (emitter:emit "check-going" "check-hum" :x 0.0 :y 0.0 :z 0.0
                            :fade 0.3)
              (let ((f (emitter:silence "check-going")))
                (and f
                     (eq t (frame:read-of "emit" "stop" f))
                     (= 0.3 (frame:read-of "emit" "fade" f))))))

(check "an emitter is in the greeting under the key it lands in"
       (progn (emitter:hush)
              (emitter:emit "check-greet" "check-hum" :x 0.0 :y 0.0 :z 0.0)
              (let ((pairs (emitter:frames)))
                (and (= 1 (length pairs))
                     (string= "emit:check-greet" (car (first pairs)))))))

(emitter:hush)

;;; --- spaces: the room it is all heard in ---

(check "the space frame carries the fields the client reads"
       (equal '("name" "url" "wet" "fade" "stop")
              (mapcar #'car (frame:frame-fields "space"))))

(check "a space declares an impulse response and answers a URL for it"
       (progn (space:hush)
              (space:defspace "check-hall" :impulse (octets 512) :wet 0.3)
              (let ((s (space:named "check-hall")))
                (and s
                     (= 0.3 (space:wet s))
                     (eql 0 (search "/asset/space/check-hall" (space:url s)))))))

;; A WET LEVEL ALONE IS ENOUGH ONCE THE ROOM EXISTS, and that is what makes this
;; one verb rather than a declaration and an ENTER. The room and how much of it
;; you are standing in are one state.
(check "turning a space up does not need its octets again"
       (progn (space:space "check-hall" :wet 0.75 :fade 0.2)
              (let ((s (space:named "check-hall")))
                (and (= 0.75 (space:wet s))
                     (= 0.2 (space:fade s))
                     (= 512 (length (space:impulse s)))))))

(check "a space with no response and no prior declaration is refused"
       (and (refused (lambda () (space:space "check-nowhere" :wet 0.5)))
            (null (space:named "check-nowhere"))))

(check "an empty or non-octet response is refused"
       (and (refused (lambda () (space:space "check-bad" :impulse (octets 0))))
            (refused (lambda () (space:space "check-bad" :impulse "hall.wav")))
            (null (space:named "check-bad"))))

(check "a negative wet level is refused"
       (refused (lambda () (space:space "check-hall" :wet -0.2))))

;; SEVERAL AT ONCE, WHICH IS WHAT A THRESHOLD IS. Walking out of a door is one
;; response falling away as another rises, not a switch between two rooms.
(check "two spaces are wet at once and each is turned on its own"
       (progn (space:defspace "check-outside" :impulse (octets 256) :wet 0.1)
              (and (= 2 (length (space:spaces)))
                   (= 0.75 (space:wet (space:named "check-hall")))
                   (= 0.1 (space:wet (space:named "check-outside"))))))

(check "a space reads back off the wire as the room that built it"
       (let ((f (space:frame-of (space:named "check-hall"))))
         (and (string= "space" (frame:frame-type f))
              (string= "check-hall" (frame:read-of "space" "name" f))
              (= 0.75 (frame:read-of "space" "wet" f))
              (frame:absent-p (frame:read-of "space" "stop" f)))))

(check "every space is in the greeting under the key it lands in"
       (let ((pairs (space:frames)))
         (and (= 2 (length pairs))
              (equal (mapcar #'car pairs)
                     (list (wire-space:space-key "check-hall")
                           (wire-space:space-key "check-outside"))))))

(check "silencing a space answers the frame that says so, and twice is not an error"
       (let ((f (space:silence "check-outside")))
         (and f
              (eq t (frame:read-of "space" "stop" f))
              (null (space:named "check-outside"))
              (null (space:silence "check-outside")))))

(check "the engine has an arm that resends a space"
       (and (resend::%resend :space "check-hall")
            (resend::%resend :space "check-outside")))

(check "spaces are declared to a client before the noises heard through them"
       (progn (space:hush)
              (space:defspace "check-order" :impulse (octets 128) :wet 0.4)
              (emitter:emit "check-heard-in-it" "check-hum" :x 0.0 :y 0.0 :z 0.0)
              (let* ((types (mapcar (lambda (p) (frame:frame-type (cdr p)))
                                    (game:declared (make-instance 'game:game))))
                     (room (position "space" types :test #'string=))
                     (noise (position "emit" types :test #'string=)))
                (and room noise (< room noise)))))

(space:hush)
(emitter:hush)

(snd:forget "check-wire")
(snd:defsound "check-wire"
  :clips (clips 32 32) :bus "music" :gain 0.5 :interval 0 :looping t)

(defun entry-named (table name)
  (find name (coerce table 'list) :key (lambda (e) (gethash "name" e))
                                  :test #'string=))

(check "a sounds frame reads back as the declarations that built it"
       (let* ((f (snd:frame))
              (table (frame:read-of "sounds" "table" f))
              (entry (entry-named table "check-wire")))
         (and (string= "sounds" (frame:frame-type f))
              entry
              (string= "music" (gethash "bus" entry))
              (= 0.5 (gethash "gain" entry))
              (= 0.0 (gethash "interval" entry))
              (eq t (gethash "loops" entry))
              (= 2 (length (gethash "clips" entry))))))

(check "the frame names every bus, whether or not anything is on it"
       (let ((buses (frame:read-of "sounds" "buses" (snd:frame))))
         (and (= (length snd:+buses+) (length buses))
              (every (lambda (b) (find b buses :test #'string=)) snd:+buses+))))

(check "the wire carries clip URLs and never clip octets"
       (let* ((table (frame:read-of "sounds" "table" (snd:frame)))
              (entry (entry-named table "check-wire"))
              (clips (gethash "clips" entry)))
         (and (every #'stringp (coerce clips 'list))
              (equal (coerce clips 'list) (snd:urls (snd:named "check-wire")))
              (notany (lambda (c) (typep c '(vector (unsigned-byte 8))))
                      (coerce clips 'list)))))

(check "a play frame reads back as the request that built it"
       (let ((f (snd:play-frame "check-swing" :source "goblin-3" :gain 0.25
                                :x 1.0 :y 2.0 :z 3.0)))
         (and (string= "play" (frame:frame-type f))
              (string= "check-swing" (frame:read-of "play" "name" f))
              (string= "goblin-3" (frame:read-of "play" "source" f))
              (= 0.25 (frame:read-of "play" "gain" f))
              (= 1.0 (frame:read-of "play" "x" f))
              (= 3.0 (frame:read-of "play" "z" f)))))

(check "a play with no position and no source is a play all the same"
       (let ((f (snd:play-frame "check-swing")))
         (and (frame:absent-p (frame:read-of "play" "source" f))
              (frame:absent-p (frame:read-of "play" "x" f))
              (frame:absent-p (frame:read-of "play" "gain" f)))))

(check "a play with two of three coordinates is refused"
       (and (refused (lambda () (snd:play-frame "check-swing" :x 1.0 :y 2.0)))
            (refused (lambda () (snd:play-frame "check-swing" :z 3.0)))))

(check "a play for a sound nobody declared is refused"
       (refused (lambda () (snd:play-frame "check-nonesuch"))))

(check "the registry builds the same play frame the constructor does"
       (let ((a (snd:play-frame "check-swing" :source "s" :gain 1.0))
             (b (frame:build "play" :name "check-swing" :source "s" :gain 1.0)))
         (every (lambda (key) (equal (gethash key a) (gethash key b)))
                '("type" "name" "source" "gain"))))

(defvar *heard* '())

(registry:watch :check-audio
                (lambda (kind name) (push (cons kind name) *heard*)))

(check "declaring a sound notifies the registry, after the clips it registered"
       (progn (setf *heard* '())
              (snd:defsound "check-heard" :clips (clips 8))
              (and (equal '(:sound . "check-heard") (first *heard*))
                   (plusp (length (rest *heard*)))
                   (every (lambda (e) (eq :asset (car e))) (rest *heard*)))))

(check "forgetting a sound notifies the registry the same way"
       (progn (setf *heard* '())
              (snd:forget "check-heard")
              (and (equal '(:sound . "check-heard") (first *heard*))
                   (every (lambda (e) (eq :asset (car e))) (rest *heard*))
                   (null (snd:named "check-heard")))))

(check "a sound that fails a check notifies nothing"
       (progn (setf *heard* '())
              (refused (lambda () (snd:sound "check-quiet" :clips '())))
              (refused (lambda ()
                         (snd:sound "check-quiet" :clips (clips 8) :bus "nope")))
              (null *heard*)))

(check "redeclaring a sound notifies again"
       (progn (snd:defsound "check-again" :clips (clips 8))
              (setf *heard* '())
              (snd:defsound "check-again" :clips (clips 8 8))
              (and (equal '(:sound . "check-again") (first *heard*))
                   (= 2 (length (snd:clips (snd:named "check-again")))))))

(registry:unwatch :check-audio)

(check "the engine has an arm that resends a sound, and knows when it has none"
       (and (resend::%resend :sound "check-again")
            (null (resend::%resend :nothing-of-that-kind "check-again"))))

(check "a sound table is in what a game declares, exactly once"
       (let ((types (mapcar (lambda (pair) (frame:frame-type (cdr pair)))
                            (game:declared (make-instance 'game:game)))))
         (= 1 (count "sounds" types :test #'string=))))

(check "the client sources include the audio files, in load order"
       (let ((files build:*client-files*))
         (and (member "src/wire/sound" files :test #'string=)
              (member "src/wire/space" files :test #'string=)
              (member "src/audio/throttle" files :test #'string=)
              (member "src/client/audio" files :test #'string=)
              (< (position "src/wire/sound" files :test #'string=)
                 (position "src/client/audio" files :test #'string=))
              (< (position "src/wire/space" files :test #'string=)
                 (position "src/client/audio" files :test #'string=))
              (< (position "src/audio/throttle" files :test #'string=)
                 (position "src/client/audio" files :test #'string=))
              (< (position "src/client/js" files :test #'string=)
                 (position "src/client/audio" files :test #'string=))
              (< (position "src/client/audio" files :test #'string=)
                 (position "src/client/run" files :test #'string=)))))

(defparameter +gap+ 200.0
  "The interval every throttle check below is measured against, in
milliseconds.")

(check "one source inside the interval gets one play"
       (progn (thr:forget-plays)
              (let ((first (thr:allow-play "swing" "goblin-1" 0.0 +gap+))
                    (again (thr:allow-play "swing" "goblin-1" 100.0 +gap+)))
                (and first (not again)))))

(check "two sources inside the interval get two plays"
       (progn (thr:forget-plays)
              (let ((one (thr:allow-play "swing" "goblin-1" 0.0 +gap+))
                    (two (thr:allow-play "swing" "goblin-2" 100.0 +gap+)))
                (and one two))))

(check "a source is throttled on its own sounds and not on anyone else's"
       (progn (thr:forget-plays)
              (let ((swing (thr:allow-play "swing" "goblin-1" 0.0 +gap+))
                    (hit (thr:allow-play "hit" "goblin-1" 10.0 +gap+))
                    (again (thr:allow-play "swing" "goblin-1" 20.0 +gap+)))
                (and swing hit (not again)))))

(check "a play the throttle skipped does not push the window forward"
       (progn (thr:forget-plays)
              (let ((first (thr:allow-play "swing" "goblin-1" 0.0 +gap+))
                    (skipped (thr:allow-play "swing" "goblin-1" 100.0 +gap+))
                    (after (thr:allow-play "swing" "goblin-1" 250.0 +gap+)))
                (and first
                     (not skipped)
                     after))))

(check "the interval elapsing lets the same source play again"
       (progn (thr:forget-plays)
              (and (thr:allow-play "swing" "goblin-1" 0.0 +gap+)
                   (thr:allow-play "swing" "goblin-1" 200.0 +gap+)
                   (thr:allow-play "swing" "goblin-1" 400.0 +gap+))))

(check "a sound with no interval is never throttled"
       (progn (thr:forget-plays)
              (and (thr:allow-play "gate" "door-1" 0.0 0.0)
                   (thr:allow-play "gate" "door-1" 0.0 0.0)
                   (thr:allow-play "gate" "door-1" 0.0 0.0))))

(check "a play with no source at all is its own throttle"
       (progn (thr:forget-plays)
              (let ((first (thr:allow-play "music-sting" nil 0.0 +gap+))
                    (again (thr:allow-play "music-sting" nil 100.0 +gap+))
                    (named (thr:allow-play "music-sting" "hud" 100.0 +gap+)))
                (and first (not again) named))))

(check "a clock that goes backwards does not lock a source out"
       (progn (thr:forget-plays)
              (and (thr:allow-play "swing" "goblin-1" 1000.0 +gap+)
                   (thr:allow-play "swing" "goblin-1" 0.0 +gap+))))

(check "the throttle answers a yes or a no and can stop nothing"
       (let ((named '()))
         (do-external-symbols (s (find-package "LISP-GRAPHICS/AUDIO/THROTTLE"))
           (push (symbol-name s) named))
         (and named
              (notany (lambda (n) (or (search "STOP" n) (search "PAUSE" n)
                                      (search "CANCEL" n)))
                      named)
              (member (thr:allow-play "swing" "goblin-9" 0.0 +gap+) '(t nil))
              t)))

(check "throttling a source that no longer exists can be forgotten"
       (progn (thr:forget-plays)
              (thr:allow-play "swing" "goblin-1" 0.0 +gap+)
              (thr:allow-play "swing" "goblin-2" 0.0 +gap+)
              (let ((before (thr:plays)))
                (thr:forget-source "goblin-1")
                (and (= 2 before)
                     (= 1 (thr:plays))
                     (thr:allow-play "swing" "goblin-1" 10.0 +gap+)
                     (not (thr:allow-play "swing" "goblin-2" 10.0 +gap+))))))

(check "two sources are two keys and one source is one"
       (progn (thr:forget-plays)
              (thr:allow-play "swing" "goblin-1" 0.0 +gap+)
              (thr:allow-play "swing" "goblin-1" 400.0 +gap+)
              (let ((one (thr:plays)))
                (thr:allow-play "swing" "goblin-2" 400.0 +gap+)
                (and (= 1 one) (= 2 (thr:plays))))))

(thr:forget-plays)

(dolist (name '("check-swing" "check-whole" "check-wire" "check-again"))
  (snd:forget name))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
