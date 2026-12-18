(asdf:defsystem #:lge2
  :description "A game engine: one lisp image, and a renderer that knows nothing"
  :author "Bret Horne"
  :license "GPL"
  :version "0.0.1"
  :depends-on (#:alexandria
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
  :components ((:file "data")
               (:module "run"
                :serial t
                :components ((:file "phase") (:file "trace") (:file "fault") (:file "actors")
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
                :components ((:file "registry")
                             (:file "bulk") (:file "png")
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
                :components ((:file "widget") (:file "layout")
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
