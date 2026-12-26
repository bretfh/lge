(defpackage #:lisp-graphics/scene
  (:documentation "Author and run LGE scenes from Lisp. LOAD-PROJECT reads a document.
INSTANTIATE expands one scene into a WORLD. LOCATE finds an ACTOR by ID path.
Use ADVANCE to simulate that world or load lisp-graphics/browser-scene to serve it.")
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play #:lisp-graphics/scene/display #:lisp-graphics/scene/rig #:lisp-graphics/scene/consumer)
  (:export #:project-factory #:load-project #:parse-project #:validate #:instantiate #:register-kind
           #:catalogue #:kind-help #:object #:field #:find-scene #:world #:world-actors
           #:actor #:actor-path #:actor-kind #:actor-properties #:actor-state
           #:actor-target #:actor-asset #:property #:locate #:position-of #:shapes #:block-shape
           #:mesh-points #:mesh-indices #:collision-shapes
           #:consumer #:consumer-name #:consumer-owner #:*consumers* #:add-consumer #:consumes #:moved
           #:placement-matrix #:clear-distance #:sees-p #:route #:*world* #:advance #:trigger #:signal-target #:world-scene #:scene-game
           #:load-rig #:rigs #:rig-info #:rig-of #:figure-palette))

(in-package #:lisp-graphics/scene)

(defun project-factory (project &key (scene (field project "entry")) (playing t))
  "Capture a JSON project now. Each call produces a fresh WORLD-SCENE for APP:RUN or replay."
  (let* ((source (parse-project (com.inuoe.jzon:stringify project)))
         (id (copy-seq scene)))
    (lambda ()
      (make-instance 'world-scene :world (instantiate source id) :playing playing))))
