(defpackage #:lge2/scene-api
  (:nicknames #:lge2/scene)
  (:documentation "Author and run LGE2 scenes from Lisp. LOAD-PROJECT reads a document.
INSTANTIATE expands one scene into a WORLD. LOCATE finds an ACTOR by ID path.
Use ADVANCE to simulate that world or RUN-PROJECT to serve a saved game.")
  (:use #:cl #:lge2/scene/document #:lge2/scene/play #:lge2/scene/display #:lge2/scene/rig)
  (:export #:load-project #:parse-project #:validate #:instantiate #:register-kind
           #:catalogue #:kind-help #:object #:field #:find-scene #:world #:world-actors
           #:actor #:actor-path #:actor-kind #:actor-properties #:actor-state
           #:actor-target #:actor-asset #:property #:locate #:position-of #:shapes #:block-shape
           #:mesh-points #:mesh-indices #:collision-shapes
           #:advance #:trigger #:signal-target #:world-scene #:scene-game #:run-project #:ensure-client
           #:load-rig #:rig-info #:figure-palette))
