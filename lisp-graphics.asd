;; Files shared with the browser hold #j forms for JSCL alone. Miser looks at them even where it skips them.
#+miser
(defun asdf-user::skip-javascript (compile)
  (let ((*readtable* (copy-readtable)))
    (set-dispatch-macro-character #\# #\j
      (lambda (stream char arg)
        (declare (ignore char arg))
        (unless *read-suppress* (error "Only JSCL reads #j"))
        (read stream t nil t)))
    (funcall compile)))

(asdf:defsystem #:lisp-graphics
  :description "Lisp Graphics Environment"
  :author "Bret Horne"
  :license "GPL"
  :version "0.1.0"
  :depends-on (#:lisp-graphics/ui #:lisp-graphics/canvas #:lisp-graphics/world #:lisp-graphics/game)
  :in-order-to ((asdf:test-op (asdf:test-op #:lisp-graphics/test))))

(asdf:defsystem #:lisp-graphics/world
  :description "Load and simulate a project without a display"
  :depends-on (#:com.inuoe.jzon #:lisp-graphics/score)
  :pathname "src/"
  :components ((:module "scene"
                :components ((:file "document")
                             (:file "play" :depends-on ("document"))
                             (:file "build" :depends-on ("play"))
                             (:file "consumer" :depends-on ("play"))
                             (:file "sound" :depends-on ("consumer"))))
               (:file "world" :depends-on ("scene"))))

(asdf:defsystem #:lisp-graphics/implementation
  :description "Common Lisp runtime services"
  :depends-on (#+miser #:miser-thread)
  :components ((:file "src/implementation")))

(asdf:defsystem #:lisp-graphics/introspection
  :description "What a development tool asks of the Lisp it runs in"
  :depends-on (#+sbcl #:sb-introspect)
  :components ((:file "src/introspection")))

(asdf:defsystem #:lisp-graphics/core
  :description "Compose scenes and drive their lifecycle"
  :pathname "src/"
  :components ((:file "core")))

(asdf:defsystem #:lisp-graphics/app-context
  :description "Scene hosts and viewers for applications with their own event loop"
  :depends-on (#:lisp-graphics/core)
  :serial t :components ((:file "src/app/runtime") (:file "src/app/context")))

(asdf:defsystem #:lisp-graphics/app
  :description "Launch and drive one application on a selected host"
  :depends-on (#:lisp-graphics/app-context #:lisp-graphics/implementation)
  :serial t :components ((:file "src/app") (:file "src/app/input")))

(asdf:defsystem #:lisp-graphics/game
  :description "Define a game without a server"
  :depends-on (#:lisp-graphics/core #:com.inuoe.jzon)
  :pathname "src/"
  :components ((:module "protocol" :pathname "game/" :components ((:file "protocol")))
               (:file "game" :depends-on ("protocol"))))

(asdf:defsystem #:lisp-graphics/digest
  :description "Short content identifiers for editing and asset URLs"
  :components ((:file "src/serve/digest")))

(asdf:defsystem #:lisp-graphics/files
  :description "Atomic writes for local tools"
  :depends-on (#:cffi #:babel)
  :components ((:file "src/files")))

(asdf:defsystem #:lisp-graphics/math
  #+miser :around-compile #+miser "asdf-user::skip-javascript"
  :description "Vectors, matrices and seeded numbers"
  :pathname "src/shared/" :serial t
  :components ((:file "scalar") (:file "rnd") (:file "math")))

(asdf:defsystem #:lisp-graphics/draft
  :description "Propose, validate and undo changes to a private project"
  :depends-on (#:lisp-graphics/math #:lisp-graphics/resource #:lisp-graphics/world #:lisp-graphics/digest #:lisp-graphics/implementation #:lisp-graphics/files)
  :pathname "src/"
  :components ((:module "studio"
                :components ((:file "registry")
                             (:file "objects")
                             (:file "documents" :depends-on ("registry" "objects"))
                             (:file "core" :depends-on ("documents"))
                             (:file "shape" :depends-on ("objects"))
                             (:file "shape/surface" :depends-on ("shape"))
                             (:file "model" :depends-on ("core" "shape"))
                             (:file "commands" :depends-on ("model"))))
               (:file "draft" :depends-on ("studio"))))

(asdf:defsystem #:lisp-graphics/data
  :description "Persistent tables, faults and declaration notifications"
  :depends-on (#:fset #:lisp-graphics/implementation)
  :pathname "src/" :serial t
  :components ((:file "data") (:file "run/fault") (:file "gl/registry")))

(asdf:defsystem #:lisp-graphics/report
  :description "Reports that a finished application leaves when it breaks"
  :depends-on (#:lisp-graphics/data #:com.inuoe.jzon)
  :pathname "src/run/" :components ((:file "report")))

(asdf:defsystem #:lisp-graphics/install
  :description "Put a finished application in a person's menu"
  :depends-on (#:uiop)
  :pathname "src/run/" :components ((:file "install")))

(asdf:defsystem #:lisp-graphics/resource
  :description "Named artwork, sound and data, and jobs that make them"
  :depends-on (#:lisp-graphics/implementation #:lisp-graphics/digest #:babel)
  :pathname "src/" :serial t
  :components ((:file "provider") (:file "resource")))

(asdf:defsystem #:lisp-graphics/ui-base
  :description "Widget declarations and layout for games and applications"
  :depends-on (#:lisp-graphics/core #:lisp-graphics/data #:lisp-graphics/resource)
  :pathname "src/" :serial t
  :components ((:file "ui/metrics") (:file "paint") (:file "ui/property") (:file "ui/property/color") (:file "ui/property/motion") (:file "ui/property/properties") (:file "ui/widget") (:file "ui/layout") (:file "ui/layout/paint")))

(asdf:defsystem #:lisp-graphics/sdl
  :description "SDL window and input bindings"
  :depends-on (#:cffi)
  :components ((:file "src/sdl")))

(asdf:defsystem #:lisp-graphics/gpu
  :description "SDL graphics devices and shader pipelines"
  :depends-on (#:lisp-graphics/sdl #:alexandria #:babel)
  :pathname "src/" :serial t
  :components ((:file "gpu") (:file "gpu/pipeline")))

(asdf:defsystem #:lisp-graphics/ui
  :description "Common controls, input and presentation without windowing dependencies"
  :depends-on (#:lisp-graphics/ui-base #:lisp-graphics/app #:lisp-graphics/sprite)
  :pathname "src/"
  :components ((:module "controls" :pathname "ui/"
                :components ((:file "runtime") (:file "events")
                             (:file "input" :depends-on ("runtime" "events"))
                             (:file "motion" :depends-on ("runtime"))
                             (:file "style" :depends-on ("motion"))
                             (:file "presentation" :depends-on ("input" "style"))))
               (:file "ui" :depends-on ("controls"))
               (:file "ui/host" :depends-on ("ui"))
               (:file "ui/components" :depends-on ("ui" "ui/host")) (:file "ui/tables" :depends-on ("ui/components")) (:file "ui/chart" :depends-on ("ui/host"))
               (:file "ui/illustration" :depends-on ("ui"))
               (:file "ui/drawing" :depends-on ("ui/illustration"))))

(asdf:defsystem #:lisp-graphics/canvas
  :description "Drawing calls for surfaces and games"
  :depends-on (#:lisp-graphics/ui-base #:lisp-graphics/sprite)
  :pathname "src/" :components ((:file "canvas") (:file "canvas/particles" :depends-on ("canvas"))))

(asdf:defsystem #:lisp-graphics/sprite
  :description "Pixel artwork and tile maps kept as data"
  :depends-on (#:lisp-graphics/resource)
  :pathname "src/" :components ((:file "sprite")))

(asdf:defsystem #:lisp-graphics/score
  :description "Notes, clips and instruments"
  :depends-on (#:lisp-graphics/resource)
  :pathname "src/" :serial t :components ((:file "score") (:file "score/clip") (:file "score/voice") (:file "score/music") (:file "score/midi") (:file "score/playback")))

(asdf:defsystem #:lisp-graphics/film
  :description "Pictures and captions in time with a score"
  :depends-on (#:lisp-graphics/canvas #:lisp-graphics/score)
  :pathname "src/" :components ((:file "film")))

(asdf:defsystem #:lisp-graphics/window
  :description "SDL host for scenes"
  :depends-on (#:lisp-graphics/ui #:lisp-graphics/gpu)
  :pathname "src/" :serial t
  :components ((:file "window/cairo") (:file "window/cairo/print") (:file "window/host") (:file "window/host/input") (:file "window/host/inspect") (:file "window")))

(asdf:defsystem #:lisp-graphics/demo
  :description "Example interface for inspection and replay"
  :depends-on (#:lisp-graphics/window)
  :components ((:file "src/demo")))

(asdf:defsystem #:lisp-graphics/media
  #+miser :around-compile #+miser "asdf-user::skip-javascript"
  :description "Binary formats and media declarations"
  :depends-on (#:lisp-graphics/math #:lisp-graphics/data #:lisp-graphics/app #:alexandria
               #:com.inuoe.jzon #:babel #:flexi-streams)
  :pathname "src/" :serial t
  :components ((:module "shared"
                :serial t
                :components ((:file "look") (:file "mix")))
               (:module "wire"
                :serial t
                :components ((:file "blob") (:file "frame")
                             (:file "shaders") (:file "mesh")
                             (:file "render") (:file "view")
                             (:file "texture") (:file "pose")
                             (:file "sound") (:file "space") (:file "keymap")
                             (:file "uniforms")))
               (:file "gl/bulk")))

(asdf:defsystem #:lisp-graphics/audio
  :description "Clips, emitters, spatial audio and mixing without a renderer"
  :depends-on (#:lisp-graphics/media #:lisp-graphics/score)
  :pathname "src/" :serial t
  :components ((:module "audio"
                :serial t
                :components ((:file "throttle") (:file "sound")
                             (:file "emitter")
                             (:file "space") (:file "mix")))
               (:file "audio-api" :pathname "audio")))

(asdf:defsystem #:lisp-graphics/ui-render
  :description "Atlas and screen presentation for render graphs"
  :depends-on (#:lisp-graphics/ui #:lisp-graphics/render)
  :pathname "src/"
  :components ((:module "ui"
                :serial t
                :components ((:file "atlas")
                             (:file "draw") (:file "screen")))))

(asdf:defsystem #:lisp-graphics/model
  :description "Read jointed triangle parts without loading graphics or Studio"
  :depends-on (#:lisp-graphics/resource #:com.inuoe.jzon)
  :components ((:file "src/model")))

(asdf:defsystem #:lisp-graphics/render
  :description "Declare graphics resources and submit draws without a window or server"
  :depends-on (#:lisp-graphics/media #:lisp-graphics/model #:opticl)
  :pathname "src/" :serial t
  :components ((:module "gl"
                :serial t
                :components ((:file "png")
                             (:file "layout") (:file "program")
                             (:file "uniform")
                             (:file "shader") (:file "mesh")
                             (:file "target") (:file "texture")
                             (:file "mip") (:file "glyphs")
                             (:file "font") (:file "text")
                             (:file "pass") (:file "sample") (:file "skin") (:file "turn") (:file "motion")
                             (:file "obj") (:file "gltf")))
               (:module "camera"
                :serial t
                :components ((:file "rig")))
               (:file "render") (:file "geometry")))

(asdf:defsystem #:lisp-graphics/trace
  :description "Time simulation and replay spans"
  :components ((:file "src/run/trace")))

(asdf:defsystem #:lisp-graphics/ecs
  :description "Component storage, systems and worker scheduling"
  :depends-on (#:lisp-graphics/app #:lisp-graphics/data #:alexandria)
  :pathname "src/" :serial t
  :components ((:file "run/pool")
               (:module "ecs"
                :serial t
                :components ((:file "store") (:file "world")
                             (:file "component") (:file "iterate")
                             (:file "command") (:file "system")
                             (:file "schedule")))))

(asdf:defsystem #:lisp-graphics/bindings
  :description "Named control maps and adjustable parameters"
  :depends-on (#:lisp-graphics/media)
  :pathname "src/game/" :serial t
  :components ((:file "knob") (:file "keymap")))

(asdf:defsystem #:lisp-graphics/network-protocol
  :description "Wire declarations shared by browser servers and loopback SDL clients"
  :depends-on (#:lisp-graphics/media)
  :pathname "src/wire/"
  :components ((:file "handshake") (:file "probe") (:file "scene")
               (:file "pointer") (:file "carry") (:file "mouse")
               (:file "repl") (:file "trace") (:file "page") (:file "touch")))

(asdf:defsystem #:lisp-graphics/nrepl
  :description "Optional loopback REPL for a running Lisp image"
  :depends-on (#:lisp-graphics/data #:bordeaux-threads #:usocket)
  :components ((:file "src/serve/nrepl")))

(asdf:defsystem #:lisp-graphics/browser
  :description "Browser rendering, game hosting and the optional client compiler"
  :depends-on (#:lisp-graphics/nrepl #:lisp-graphics/network-protocol #:lisp-graphics/ui-render #:lisp-graphics/audio #:lisp-graphics/ecs #:lisp-graphics/bindings
               #:lisp-graphics/game #:lisp-graphics/digest #:lisp-graphics/trace
               #:alexandria
               #:bordeaux-threads
               #:clack
               #:clack-handler-hunchentoot
               #:com.inuoe.jzon
               #:flexi-streams
               #:fset
               #:hunchentoot
               #:lack
               #:lass
               #:opticl
               #:sento
               #:spinneret
               #:uiop
               #:usocket
               #:websocket-driver)
  :serial t
  :pathname "src/"
  :components (
               (:file "run/phase") (:file "run/actors")
               (:module "build"
                :serial t
                :components ((:file "client") (:file "jscl")))
               (:module "serve"
                :serial t
                :components ((:file "page") (:file "meter") (:file "echo")
                             (:file "route") (:file "port") (:file "tcp") (:file "socket") (:file "batch") (:file "tracing")
                             (:file "asset")
                             (:file "relay")))
               (:module "game"
                :serial t
                :components ((:file "looks") (:file "declare") (:file "resend") (:file "serve") (:file "repl")))))

(asdf:defsystem #:lisp-graphics/scene
  :description "Data-only scenes, reusable instances and an LGE game"
  :depends-on (#:lisp-graphics/world #:lisp-graphics/render #:lisp-graphics/game #:lisp-graphics/digest #:lisp-graphics/audio #:lisp-graphics/sprite #:lisp-graphics/files)
  :serial t :pathname "src/"
  :components ((:module "scene-implementation" :pathname "scene/" :serial t
                :components ((:file "daylight") (:file "geometry") (:file "picture") (:file "animation") (:file "display") (:file "rig") (:file "rig/binding") (:file "rig/performance") (:file "frame") (:file "still")))
               (:file "scene") (:file "scene/presentation")))

(asdf:defsystem #:lisp-graphics/browser-scene
  :description "Host a scene over HTTP and send frames to browser clients"
  :depends-on (#:lisp-graphics/scene #:lisp-graphics/browser)
  :components ((:file "src/browser-scene")))

(asdf:defsystem #:lisp-graphics/app-browser
  :description "Present a portable application to a web client"
  :depends-on (#:lisp-graphics/browser-scene)
  :serial t
  :components ((:file "src/ui/page") (:file "src/app-browser")))

(asdf:defsystem #:lisp-graphics/app-sdl
  :description "Run a portable application locally with SDL3"
  :depends-on (#:lisp-graphics/window #:lisp-graphics/scene #:lisp-graphics/audio #:lisp-graphics/canvas #:lisp-graphics/report #:lisp-graphics/install)
  :pathname "src/" :serial t
  :components ((:file "sdl/graph") (:file "sdl/audio") (:file "app-sdl") (:file "app-sdl/embed") (:file "sdl/music")))

(asdf:defsystem #:lisp-graphics/studio-core
  :description "Headless authoring, durable Studio drafts and three-way review"
  :depends-on (#:lisp-graphics/draft #:lisp-graphics/scene #:lisp-graphics/trace)
  :pathname "src/studio/" :serial t
  :components ((:file "display") (:file "store") (:file "review") (:file "sessions") (:file "replay")))

(asdf:defsystem #:lisp-graphics/studio-mcp
  :description "Local scoped Studio tools over MCP stdio"
  :depends-on (#:lisp-graphics/studio-core #:lisp-graphics/help #:lisp-graphics/ui)
  :pathname "src/studio/" :serial t
  :components ((:file "evaluation") (:file "tools") (:file "mcp")))

(asdf:defsystem #:lisp-graphics/workspace
  :description "Local scene editor and preview controls"
  :depends-on (#:lisp-graphics/studio-core #:lisp-graphics/help #:lisp-graphics/ui)
  :pathname "src/studio/"
  :serial t
  :components ((:file "reach") (:file "arm") (:file "recipes") (:file "transport") (:file "picking")
               (:file "pose") (:file "viewport") (:file "reference") (:file "takes") (:file "live") (:file "drafts")
               (:file "workspace")))

(asdf:defsystem #:lisp-graphics/team
  :description "Git, notes, shared moments and checks for a project"
  :depends-on (#:lisp-graphics/project #:lisp-graphics/workspace #:lisp-graphics/report)
  :pathname "src/studio/" :serial t
  :components ((:file "notes") (:file "git") (:file "moment") (:file "check") (:file "crash")))

(asdf:defsystem #:lisp-graphics/handoff
  :description "Give a person or a program one thing to change, for review"
  :depends-on (#:lisp-graphics/team #:lisp-graphics/studio-mcp #:alexandria)
  :pathname "src/studio/" :components ((:file "handoff") (:file "handoff/files" :depends-on ("handoff"))))

(asdf:defsystem #:lisp-graphics/studio-pipeline
  :description "Optional local provider client for Studio"
  :depends-on (#:lisp-graphics/workspace)
  :pathname "src/studio/"
  :components ((:file "pipeline")))

(asdf:defsystem #:lisp-graphics/editor
  :description "Text buffer and line commands, without a window or a browser"
  :depends-on (#:lisp-graphics/files)
  :components ((:file "src/editor")))

(asdf:defsystem #:lisp-graphics/source
  :description "Read Lisp files as text, without evaluating them"
  :depends-on (#:lisp-graphics/editor)
  :components ((:file "src/source")))

(asdf:defsystem #:lisp-graphics/project
  :description "Open, create, change, run and test ordinary ASDF systems"
  :depends-on (#:lisp-graphics/help #:lisp-graphics/source #:lisp-graphics/resource #:lisp-graphics/builder #:lisp-graphics/app #:lisp-graphics/files #:lisp-graphics/draft
               #:lisp-graphics/editor #:lisp-graphics/implementation #:lisp-graphics/introspection #:trivial-gray-streams #:closer-mop)
  :pathname "src/studio/" :serial t
  :components ((:file "project") (:file "templates") (:file "merge") (:file "changes") (:file "windows") (:file "values") (:file "selection") (:file "program") (:file "process") (:file "code") (:file "edits") (:file "history") (:file "properties") (:file "live-process") (:file "resources") (:file "assets") (:file "jobs") (:file "panel") (:file "extensions") (:file "documentation") (:file "guide")))

(asdf:defsystem #:lisp-graphics/builder
  :description "Edit windows and artwork in their Lisp source"
  :depends-on (#:lisp-graphics/ui #:lisp-graphics/source #:lisp-graphics/introspection #:closer-mop)
  :pathname "src/" :serial t
  :components ((:file "builder") (:file "builder/artwork") (:file "builder/view") (:file "builder/extract") (:file "builder/rules") (:file "builder/holders")))

(asdf:defsystem #:lisp-graphics/studio
  :description "Studio on the main-thread SDL application runtime"
  :depends-on (#:lisp-graphics/app-sdl #:lisp-graphics/canvas #:lisp-graphics/score #:lisp-graphics/film #:lisp-graphics/project #:lisp-graphics/editor
               #:lisp-graphics/workspace #:lisp-graphics/team #:lisp-graphics/handoff #:lisp-graphics/packaging #:cl-ppcre)
  :pathname "src/studio/app/" :serial t
  :components ((:file "workspace") (:file "style") (:file "controls")
               (:file "pose") (:file "take") (:file "projects") (:file "tools") (:file "audio")
               (:file "walk") (:file "material") (:file "scene") (:file "display") (:file "editor") (:file "panels")
               (:file "designer") (:file "choice") (:file "interface") (:file "interface-edit") (:file "interface-tools") (:file "illustration") (:file "code") (:file "running") (:file "players") (:file "world-pick") (:file "tuning") (:file "dock") (:file "panel-tabs") (:file "measure")
               (:file "drafts") (:file "operations") (:file "poses") (:file "mesh") (:file "models") (:file "model-build") (:file "rigging") (:file "performance") (:file "resources") (:file "library") (:file "resource-editor") (:file "grid-tools") (:file "map-tools") (:file "particles") (:file "score-editor") (:file "film") (:file "film-media") (:file "film-composite") (:file "beat") (:file "voice-editor") (:file "music") (:file "audio-takes") (:file "instruments") (:file "compare") (:file "drawing") (:file "retouch") (:file "drawing-tools") (:file "pixel-selection") (:file "drawing-layout") (:file "drawing-type") (:file "git") (:file "notes") (:file "checks") (:file "handoffs") (:file "release") (:file "help")
               (:file "inspector") (:file "monitor") (:file "links") (:file "scene-layout")
               (:file "navigation") (:file "places") (:file "view") (:file "replay-view") (:file "studio")
               (:file "launcher") (:file "api")))

(asdf:defsystem #:lisp-graphics/collider
  :description "SuperCollider instruments for Studio"
  :depends-on (#:lisp-graphics/studio #:cl-collider)
  :components ((:file "src/studio/collider")))

(asdf:defsystem #:lisp-graphics/packaging
  :description "Build a system into programs that need no Lisp"
  :depends-on (#:lisp-graphics/project)
  :components ((:file "src/packaging")))

(asdf:defsystem #:lisp-graphics/deploy
  :description "Save a program with the C libraries it opens beside it"
  :depends-on (#:lisp-graphics/app-sdl #:deploy)
  :components ((:file "src/deploy")))

(asdf:defsystem #:lisp-graphics/studio-app-tools
  :description "Scoped inspection and replay for an isolated SDL application"
  :depends-on (#:lisp-graphics/demo #:lisp-graphics/studio-mcp)
  :components ((:file "src/studio/app-tools")))

(asdf:defsystem #:lisp-graphics/test
  :description "Every test, each in a fresh Lisp"
  :components ((:file "test/run"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (when (uiop:symbol-call :lisp-graphics/test :run-tests) (error "Some tests failed"))))

(asdf:defsystem #:lisp-graphics/help
  :description "Read-only task and signature lookup in the current image"
  :depends-on (#:lisp-graphics/introspection)
  :components ((:file "src/help")))

(asdf:defsystem #:lisp-graphics/network
  :description "Optional loopback game protocol adapter for the SDL application host"
  :depends-on (#:lisp-graphics/network-protocol #:lisp-graphics/app-sdl)
  :pathname "src/network/" :serial t
  :components ((:file "connection") (:file "frames") (:file "application")))
