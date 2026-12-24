(defpackage #:lisp-graphics/world
  (:use #:cl)
  (:documentation "Load a project, make a fresh world and advance it in seconds.
FIND-ACTOR resolves expanded instance paths. PROPERTY reads authored values.
STATE-VALUE reads the running simulation. No window or server is needed.")
  (:local-nicknames (#:doc #:lisp-graphics/scene/document)
                    (#:play #:lisp-graphics/scene/play))
  (:import-from #:lisp-graphics/scene/document
                #:load-project #:parse-project #:validate #:property
                #:actor-path #:actor-kind #:register-kind #:kind-help)
  (:export #:load-project #:parse-project #:validate #:make-world
           #:find-actor #:actor-path #:actor-kind #:property #:state-value
           #:interact #:interact-nearby #:advance
           #:register-kind #:kind-help))
(in-package #:lisp-graphics/world)

(defun make-world (project &key (scene (doc:field project "entry")))
  "Create independent runtime state for SCENE, defaulting to PROJECT's entry."
  (doc:instantiate project scene))

(defun find-actor (world path)
  "Find the actor at an expanded instance PATH such as west/crest, or NIL."
  (doc:locate world path))

(defun state-value (actor key &optional default)
  "Read live state by string KEY, returning DEFAULT and NIL for a missing key."
  (gethash key (doc:actor-state actor) default))

(defun interact (world &key target)
  "Activate a gate or switch regardless of distance. Reject missing or foreign
actors. The target must be the actor returned by FIND-ACTOR in this WORLD."
  (unless (and (typep target 'doc:actor)
               (eq target (find-actor world (actor-path target))))
    (error "Expected an actor in this world, received ~S" target))
  (play:trigger world (actor-path target)))

(defun interact-nearby (world)
  "Activate the closest gate or switch within 2.3 units of the first player.
Without a player, activate the first eligible actor."
  (play:trigger world))

(defun advance (world &key seconds keys)
  "Advance WORLD by nonnegative SECONDS. KEYS is a list such as (\"KeyW\").
Return WORLD. The source project stays unchanged."
  (check-type seconds (real 0 *))
  (play:advance world seconds keys)
  world)
