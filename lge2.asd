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
               #:sento
               #:spinneret
               #:uiop
               #:websocket-driver)
  :in-order-to ((asdf:test-op (asdf:test-op #:lge2/test)))
  :serial t
  :pathname "src/"
  :components ((:file "data")
               (:module "run"
                :serial t
                :components ((:file "fault") (:file "actors")))
               (:module "shared"
                :serial t
                :components ((:file "scalar")))
               (:module "wire"
                :serial t
                :components ((:file "blob") (:file "frame") (:file "handshake")))
               (:module "build"
                :serial t
                :components ((:file "client")))
               (:module "serve"
                :serial t
                :components ((:file "page") (:file "socket")))))
