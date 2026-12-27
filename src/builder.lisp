(defpackage #:lisp-graphics/builder
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui) (#:source #:lisp-graphics/source)
                    (#:w #:lisp-graphics/ui/widget) (#:style #:lisp-graphics/ui/style))
  (:documentation "Read a UI:VIEW method as controls and edit its source in place.")
  (:import-from #:lisp-graphics/ui #:composite)
  (:export #:design #:read-design #:design-text #:design-class #:design-package #:design-root #:design-rules
           #:controls #:find-control #:view-classes
           #:control #:call #:container #:holder #:panes #:pages #:page-key #:offered-properties #:block-control #:read-control
           #:control-key #:control-label #:control-text #:control-form #:control-parent #:control-children
           #:properties #:describe-argument #:literal-value #:property-text #:computed-property-p #:value-text #:event-property
           #:binding-slots #:bind-property #:set-property #:insert-control #:remove-control #:move-control #:group-controls #:extract-component #:instance-arguments #:instance-edit #:edit-controls #:call-operator #:copy-control #:new-control #:fresh-ids #:prefix
           #:property-form #:control-design #:design-method #:read-data #:data-text #:rule #:rule-design #:rule-selector #:rule-value #:find-rule #:rule-for #:set-rule #:inline-value #:set-inline
           #:draw-view #:control-of #:with-marks
           #:palette #:register-control
           #:artwork #:artworks #:artwork-name #:artwork-data #:write-artwork #:add-artwork #:artwork-definition
           #:make-layer #:layer-kinds #:validate-artwork #:starting-artwork #:composite))
(in-package #:lisp-graphics/builder)
