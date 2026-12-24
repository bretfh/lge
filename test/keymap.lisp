(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/keymap
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:build #:lisp-graphics/build/client)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:keys #:lisp-graphics/game/keymap)))
(in-package #:lisp-graphics/test/keymap)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun refused (thunk)
  "Whether THUNK signalled. What every declaration check below is asking."
  (handler-case (progn (funcall thunk) nil)
    (error () t)))

(defun complaint (thunk)
  "What THUNK complained about, as a string, or NIL if it did not complain."
  (handler-case (progn (funcall thunk) nil)
    (error (e) (princ-to-string e))))

(check "a map of codes and actions registers under its name"
       (progn (keys:forget "check-wasd")
              (keys:defkeymap "check-wasd"
                ("KeyW" :forward) ("KeyS" :back)
                ("KeyA" :left) ("KeyD" :right))
              (let ((found (keys:named "check-wasd")))
                (and found (= 4 (length (keys:bindings found)))))))

(check "a key answers the action it was bound to"
       (eq :forward (keys:action-of "check-wasd" "KeyW")))

(check "a key nobody bound answers no action rather than erroring"
       (and (null (keys:action-of "check-wasd" "KeyZ"))
            (null (keys:action-of "check-wasd" "F5"))
            (null (keys:action-of "check-nonesuch" "KeyW"))))

(check "an action reached from two keys is two keys and one action"
       (progn (keys:forget "check-both")
              (keys:defkeymap "check-both"
                ("KeyW" :forward) ("ArrowUp" :forward) ("KeyS" :back))
              (and (equal '("KeyW" "ArrowUp") (keys:keys-of "check-both" :forward))
                   (eq :forward (keys:action-of "check-both" "KeyW"))
                   (eq :forward (keys:action-of "check-both" "ArrowUp"))
                   (equal '(:forward :back) (keys:actions "check-both")))))

(check "a key bound twice in one map is refused"
       (and (refused (lambda ()
                       (keys:defkeymap "check-twice"
                         ("KeyW" :forward) ("KeyS" :back) ("KeyW" :crouch))))
            (null (keys:named "check-twice"))))

(check "and the complaint names both actions the key was given"
       (let ((said (complaint (lambda ()
                                (keys:defkeymap "check-twice"
                                  ("KeyW" :forward) ("KeyW" :crouch))))))
         (and said
              (search "KeyW" said)
              (search "FORWARD" said)
              (search "CROUCH" said))))

(check "a key bound twice to the same action is still a key bound twice"
       (refused (lambda ()
                  (keys:defkeymap "check-same"
                    ("KeyW" :forward) ("KeyW" :forward)))))

(check "a character where a code belongs is refused, and says what to write"
       (let ((said (complaint (lambda ()
                                (keys:defkeymap "check-char" ("w" :forward))))))
         (and said (search "KeyW" said) (null (keys:named "check-char")))))

(check "a key that is not a string is refused"
       (and (refused (lambda () (keys:defkeymap "check-key" (:key-w :forward))))
            (refused (lambda () (keys:keymap "check-key"
                                             :bindings '((37 . :left)))))))

(check "an action that is not a keyword is refused"
       (and (refused (lambda () (keys:defkeymap "check-act" ("KeyW" "forward"))))
            (refused (lambda () (keys:defkeymap "check-act" ("KeyW" forward))))
            (null (keys:named "check-act"))))

(check "a binding that is not a pair at all is refused"
       (refused (lambda () (keys:keymap "check-shape" :bindings '("KeyW")))))

(check "a map without a name is refused"
       (and (refused (lambda () (keys:keymap :wasd)))
            (refused (lambda () (keys:keymap "")))))

(check "a map with no bindings is a map, and every key in it is unbound"
       (progn (keys:forget "check-empty")
              (keys:defkeymap "check-empty")
              (and (keys:named "check-empty")
                   (null (keys:action-of "check-empty" "KeyW")))))

(check "an action name goes to lower case and comes back a keyword"
       (and (string= "forward" (keys:action-name :forward))
            (string= "look-at" (keys:action-name :look-at))
            (eq :forward (keys:action "forward"))
            (eq :look-at (keys:action "look-at"))))

(check "an action name nobody declared answers nothing"
       (and (null (keys:action "nothing-was-ever-called-this"))
            (null (keys:action ""))
            (null (keys:action nil))
            (null (keys:action 7))))

(check "every declared map is answered in name order"
       (let ((names (mapcar #'keys:name (keys:keymaps))))
         (equal names (sort (copy-list names) #'string<))))

(check "the map a game says is current is the map that is current"
       (progn (keys:use "check-wasd")
              (and (string= "check-wasd" (keys:current))
                   (string= "check-both" (keys:use "check-both"))
                   (string= "check-both" (keys:current)))))

(check "using a map nobody declared is refused and changes nothing"
       (and (refused (lambda () (keys:use "check-nonesuch")))
            (string= "check-both" (keys:current))))

(check "forgetting a map drops it"
       (progn (keys:defkeymap "check-gone" ("KeyG" :go))
              (keys:forget "check-gone")
              (null (keys:named "check-gone"))))

(check "forgetting the current map leaves nothing current"
       (progn (keys:defkeymap "check-only" ("KeyG" :go))
              (keys:use "check-only")
              (keys:forget "check-only")
              (and (null (keys:current))
                   (string= keys:+none+
                            (frame:read-of "keymap" "name" (keys:frame))))))

(check "the first map declared when none is current becomes the current one"
       (progn (keys:forget "check-first")
              (keys:use nil)
              (keys:defkeymap "check-first" ("KeyG" :go))
              (string= "check-first" (keys:current))))

(check "the keymap frame is declared and carries the fields the client reads"
       (and (frame:frame-declared-p "keymap")
            (equal '("name" "keys") (mapcar #'car (frame:frame-fields "keymap")))))

(keys:forget "check-wire")
(keys:defkeymap "check-wire"
  ("KeyW" :forward) ("ArrowUp" :forward) ("ShiftLeft" :run))
(keys:use "check-wire")

(check "a keymap frame reads back as the map that built it"
       (let* ((f (keys:frame))
              (keys (frame:read-of "keymap" "keys" f)))
         (and (string= "keymap" (frame:frame-type f))
              (string= "check-wire" (frame:read-of "keymap" "name" f))
              (= 3 (length keys))
              (string= "KeyW" (gethash "key" (aref keys 0)))
              (string= "forward" (gethash "action" (aref keys 0)))
              (string= "ArrowUp" (gethash "key" (aref keys 1)))
              (string= "forward" (gethash "action" (aref keys 1)))
              (string= "ShiftLeft" (gethash "key" (aref keys 2)))
              (string= "run" (gethash "action" (aref keys 2))))))

(check "the keys are an array of pairs and not an object"
       (let ((keys (frame:read-of "keymap" "keys" (keys:frame))))
         (and (vectorp keys)
              (every (lambda (e) (and (hash-table-p e)
                                      (= 2 (hash-table-count e))))
                     (coerce keys 'list)))))

(check "the frame is the same object every time, encoded once at declaration"
       (eq (keys:frame) (keys:frame)))

(check "the engine ships exactly one keymap frame, whatever is declared"
       (and (= 1 (length (keys:frames)))
            (eq (keys:frame) (first (keys:frames)))))

(check "the frame moves when the map is redeclared"
       (progn (keys:defkeymap "check-wire" ("KeyJ" :forward))
              (let ((keys (frame:read-of "keymap" "keys" (keys:frame))))
                (and (= 1 (length keys))
                     (string= "KeyJ" (gethash "key" (aref keys 0)))))))

(check "an act frame carries the code and the action side by side"
       (let ((f (frame:build "act" :name "KeyJ" :action "forward" :down t
                             :x 0.0 :y 0.0)))
         (and (string= "KeyJ" (frame:read-of "act" "name" f))
              (string= "forward" (frame:read-of "act" "action" f))
              (eq :forward (keys:action (frame:read-of "act" "action" f))))))

(check "an unbound key is an act with a code and no action"
       (let ((f (frame:build "act" :name "F5" :down t :x 0.0 :y 0.0)))
         (and (string= "F5" (frame:read-of "act" "name" f))
              (null (frame:read-of "act" "action" f))
              (null (keys:action (frame:read-of "act" "action" f))))))

(defun heard (thunk)
  "Every (kind . name) the registry announced while THUNK ran."
  (let ((seen '()))
    (registry:watch :check-keymap
                    (lambda (kind name) (push (cons kind name) seen)))
    (unwind-protect (funcall thunk)
      (registry:unwatch :check-keymap))
    (nreverse seen)))

(check "declaring a map notifies the registry, under its own kind and name"
       (equal '((:keymap . "check-heard"))
              (heard (lambda () (keys:defkeymap "check-heard" ("KeyH" :hear))))))

(check "forgetting a map notifies the same way"
       (equal '((:keymap . "check-heard"))
              (heard (lambda () (keys:forget "check-heard")))))

(check "switching the current map notifies"
       (equal '((:keymap . "check-wire"))
              (heard (lambda () (keys:use "check-wire")))))

(check "a map that fails a check notifies nothing"
       (null (heard (lambda ()
                      (ignore-errors
                       (keys:defkeymap "check-refused"
                         ("KeyW" :forward) ("KeyW" :back)))))))

(check "the listener above is taken back off again"
       (null (d:at (registry:listeners) :check-keymap)))

(check "the client sources include the keymap wire file, before the input file"
       (let ((files build:*client-files*))
         (and (member "src/wire/keymap" files :test #'string=)
              (member "src/client/input" files :test #'string=)
              (< (position "src/wire/keymap" files :test #'string=)
                 (position "src/client/input" files :test #'string=)))))

(check "the client file that resolves a key answers by action, not by code"
       (let ((text (format nil "~{~a~%~}"
                           (with-open-file (in (build:client-file
                                                "src/client/input"))
                             (loop :for line := (read-line in nil nil)
                                   :while line :collect line)))))
         (and (search "held-p" text)
              (search "action-of" text)
              (search "accept-keymap" text))))

(dolist (name '("check-wasd" "check-both" "check-empty" "check-first"
                "check-wire"))
  (keys:forget name))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
