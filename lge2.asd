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
  :author "Bret Horne" :license "GPL"
  :description "LGE application runtime for Automatty"
  :depends-on (#:lge2/application))
