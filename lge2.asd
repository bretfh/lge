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
                :components ((:file "fault") (:file "actors") (:file "pool")))
               (:module "shared"
                :serial t
                :components ((:file "scalar") (:file "rnd") (:file "math")))
               (:module "wire"
                :serial t
                :components ((:file "blob") (:file "frame") (:file "handshake")
                             (:file "shaders") (:file "scene") (:file "mesh")
                             (:file "render") (:file "view")
                             (:file "texture") (:file "pose")
                             (:file "sound") (:file "keymap")
                             (:file "uniforms") (:file "repl")))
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
                             (:file "pass") (:file "sample") (:file "skin")
                             (:file "obj")))
               (:module "ui"
                :serial t
                :components ((:file "widget") (:file "layout")
                             (:file "draw") (:file "screen")))
               (:module "audio"
                :serial t
                :components ((:file "throttle") (:file "sound")))
               (:module "build"
                :serial t
                :components ((:file "client") (:file "jscl")))
               (:module "serve"
                :serial t
                :components ((:file "page") (:file "meter") (:file "echo")
                             (:file "route") (:file "socket")
                             (:file "asset")
                             (:file "relay")))
               (:module "game"
                :serial t
                :components ((:file "protocol") (:file "knob") (:file "keymap")
                             (:file "serve") (:file "repl")))))
