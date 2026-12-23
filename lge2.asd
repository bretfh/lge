(asdf:defsystem #:lge2/core
  :description "Composable scenes and host-independent execution"
  :pathname "src/" :components ((:file "core")))

(asdf:defsystem #:lge2/ui-base
  :description "Widget declarations and layout for games and applications"
  :depends-on (#:lge2/core #:fset #:atomics)
  :pathname "src/" :serial t
  :components ((:file "data") (:file "run/fault") (:file "gl/registry")
               (:file "ui/metrics") (:file "ui/widget") (:file "ui/layout")))

(asdf:defsystem #:lge2/sdl
  :depends-on (#:cffi)
  :pathname "native/application/" :components ((:file "sdl")))

(asdf:defsystem #:lge2/gpu
  :depends-on (#:lge2/sdl #:alexandria #:babel)
  :pathname "native/application/" :serial t
  :components ((:file "gpu") (:file "pipeline")))

(asdf:defsystem #:lge2/ui
  :description "Common controls, input and presentation without windowing dependencies"
  :depends-on (#:lge2/ui-base)
  :pathname "src/ui/" :serial t
  :components ((:file "runtime") (:file "input") (:file "presentation")))

(asdf:defsystem #:lge2/application
  :description "SDL host for scenes"
  :depends-on (#:lge2/ui #:lge2/gpu)
  :pathname "native/application/" :serial t
  :components ((:file "paint") (:file "application") (:file "input") (:file "inspect") (:file "fixture")))

(asdf:defsystem #:lge2
  :description "A game engine: one lisp image, and a renderer that knows nothing"
  :author "Bret Horne"
  :license "GPL"
  :version "0.0.1"
  :depends-on (#:lge2/ui #:alexandria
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
  :in-order-to ((asdf:test-op (asdf:test-op #:lge2/test)))
  :serial t
  :pathname "src/"
  :components ((:module "run"
                :serial t
                :components ((:file "phase") (:file "trace") (:file "actors")
                             (:file "pool")))
               (:module "shared"
                :serial t
                :components ((:file "scalar") (:file "rnd") (:file "math")
                             (:file "look") (:file "mix")))
               (:module "wire"
                :serial t
                :components ((:file "blob") (:file "frame") (:file "handshake")
                             (:file "probe")
                             (:file "shaders") (:file "scene") (:file "mesh")
                             (:file "render") (:file "view") (:file "carry") (:file "mouse")
                             (:file "texture") (:file "pose")
                             (:file "sound") (:file "space") (:file "keymap")
                             (:file "uniforms") (:file "repl") (:file "trace") (:file "page") (:file "touch")))
               (:module "ecs"
                :serial t
                :components ((:file "store") (:file "world")
                             (:file "component") (:file "iterate")
                             (:file "command") (:file "system")
                             (:file "schedule")))
               (:module "gl"
                :serial t
                :components ((:file "bulk") (:file "png")
                             (:file "layout") (:file "program")
                             (:file "uniform")
                             (:file "shader") (:file "mesh")
                             (:file "target") (:file "texture")
                             (:file "mip") (:file "glyphs")
                             (:file "font") (:file "text")
                             (:file "pass") (:file "sample") (:file "skin") (:file "motion")
                             (:file "obj") (:file "gltf")))
               (:module "ui"
                :serial t
                :components ((:file "atlas")
                             (:file "draw") (:file "screen")))
               (:module "audio"
                :serial t
                :components ((:file "throttle") (:file "sound")
                             ;; EMITTER AFTER SOUND, because an emitter is an
                             ;; instance of a declared sound and refuses one
                             ;; that is not declared -- by name, at the call.
                             (:file "emitter")
                             ;; SPACE NEXT TO THEM AND DEPENDING ON NEITHER. A
                             ;; room is not a sound and holds none: it is an
                             ;; impulse response and a wet level, and the
                             ;; convolution it asks for is over the whole mix
                             ;; rather than over anything declared here.
                             (:file "space") (:file "mix")))
               (:module "camera"
                :serial t
                :components ((:file "rig")))
               (:module "build"
                :serial t
                :components ((:file "client") (:file "jscl")))
               (:module "serve"
                :serial t
                :components ((:file "digest") (:file "page") (:file "meter") (:file "echo")
                             (:file "route") (:file "port") (:file "tcp") (:file "socket") (:file "batch") (:file "tracing")
                             (:file "asset")
                             (:file "relay") (:file "nrepl")))
               (:module "game"
                :serial t
                :components ((:file "protocol") (:file "knob") (:file "keymap")
                             (:file "looks") (:file "declare") (:file "resend") (:file "serve") (:file "repl")))))

(asdf:defsystem #:lge2/scene
  :description "Data-only scenes, reusable instances and an LGE game"
  :depends-on (#:lge2)
  :serial t :pathname "src/"
  :components ((:module "scene" :serial t
                :components ((:file "document") (:file "play") (:file "geometry") (:file "animation") (:file "display") (:file "rig")))
               (:file "scene-api")))

(asdf:defsystem #:lge2/studio-core
  :description "Headless authoring, durable Studio drafts and three-way review"
  :depends-on (#:lge2/scene #:ironclad #:sb-posix #:cffi)
  :pathname "src/studio/"
  :serial t
  :components ((:file "registry") (:file "objects") (:file "core") (:file "model") (:file "commands")
               (:file "store") (:file "review") (:file "sessions") (:file "replay")))

(asdf:defsystem #:lge2/studio-mcp
  :description "Local scoped Studio tools over MCP stdio"
  :depends-on (#:lge2/studio-core)
  :pathname "src/studio/" :serial t
  :components ((:file "evaluation") (:file "tools") (:file "mcp")))

(asdf:defsystem #:lge2/studio
  :description "Local scene editor and preview controls"
  :depends-on (#:lge2/studio-core #:sb-introspect)
  :pathname "src/studio/"
  :serial t
  :components ((:file "build") (:static-file "browser.lisp")
               (:file "reach") (:file "recipes") (:file "transport") (:file "picking")
               (:file "pose") (:file "viewport")
               (:file "style") (:file "live") (:file "reference") (:file "guide") (:file "palette")
               (:file "page") (:file "takes") (:file "inspector") (:file "drafts") (:file "server")))

(asdf:defsystem #:lge2/studio-pipeline
  :description "Optional local provider client for Studio"
  :depends-on (#:lge2/studio)
  :pathname "src/studio/"
  :components ((:file "pipeline")))

(asdf:defsystem #:lge2/miser
  :description "Build and launch the optional native Miser player from SBCL"
  :depends-on (#:lge2)
  :serial t
  :components ((:file "src/build/export")
               (:file "native/offline/scene-export")
               (:file "src/build/miser")))

(asdf:defsystem #:lge2/studio-lisp
  :description "Studio on the main-thread SDL application runtime"
  :depends-on (#:lge2/application #:lge2/studio-pipeline #:lge2/miser #:cl-ppcre)
  :serial t
  :components ((:file "native/jester") (:file "native/studio/workspace")
               (:file "native/studio/pose") (:file "native/studio/sidecar") (:file "native/studio/canvas-data")
               (:file "native/studio/board") (:file "native/studio/take")
               (:file "native/studio/canvas-api") (:file "native/studio/canvas-source")
               (:file "native/studio/projects") (:file "native/studio/production")
               (:file "native/studio/tools") (:file "native/studio/audio") (:file "native/studio/cue")
               (:file "native/studio/walk") (:file "native/studio/material") (:file "native/studio/scene") (:file "native/studio/display") (:file "native/studio/preview")
               (:file "native/studio/recording")
               (:file "native/studio/art") (:file "native/studio/references") (:file "native/studio/panels")
               (:file "native/studio/view") (:file "native/studio/studio")
               (:file "native/studio/launcher")))

(asdf:defsystem #:lge2/studio-app-tools
  :description "Scoped inspection and replay for an isolated SDL application"
  :depends-on (#:lge2/application #:lge2/studio-mcp)
  :components ((:file "native/application/tools")))
