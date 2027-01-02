---
name: lge-extend
description: Add a project-defined LGE Studio panel, palette control, resource kind, scene behavior, authoring operation or template using public APIs. Use for reusable extensions outside the engine checkout.
---

# Extend a project from Lisp

Keep runtime behavior in the game's or application's own system. Put
authoring-only code in an optional ASDF system such as `lantern/studio`
that depends on the runtime and the relevant LGE systems. Load this
companion explicitly when working with trusted project code. Test a fresh
runtime load without it.

## Choose the smallest extension point

Inspect each signature with `./lge help NAME` from the engine root.

| Goal | Public call | Contract to preserve |
| --- | --- | --- |
| Show a tool for a selection | `studio:register-panel` | The factory returns a fresh component. Filter with `:for` and choose a dock. |
| Offer a control in the palette | `builder:register-control` | Provide a valid starting expression the designer can read. |
| Add a resource format | `resource:register-kind` | Supply a reader and identify dependent resources when needed. |
| Add scene behavior | `scene:register-kind` | Register before loading the scene in both authoring and play images. Include field help, units and limits. |
| Make an undoable edit | `draft:register-operation` | Register before opening drafts. Declare typed inputs, a namespaced ID, version and read dependencies. |
| Seed a project | `studio:register-template` | Specialize `studio:starting-files` and check the resulting ASDF system in a clean process. |

Keep previews deterministic and free of I/O. A provider job can build
an expensive result separately. Adopt that result through a proposed
change after rechecking its target and revision.

## Load a trusted companion

Define `lantern/studio` in `lantern.asd`. For panels, project edits and
searchable tasks, depend on `lisp-graphics/project`. Export `install` from
the same-named package. Place registrations inside that function so every
activation, including a reload, rebuilds its own collection.

See `examples/courtyard/studio.lisp` for a complete example. In Studio open
Courtyard, choose Code, and select **Load courtyard/studio** under Project
tools in the Files pane. Return to Scene, select Gate A and check the
Gate timing panel. Find `courtyard/set-duration` in the actions palette.
Preview a duration of 1.25 seconds, apply it, then undo once. Unload or
reload from Code. Choosing a secondary system in the Files pane lets you
load a companion with a different name.

From the engine checkout, run a project help query in a fresh process.

```sh
./lge help --project examples/courtyard --json --tasks timing
```

Explicit project help executes the trusted companion. Ordinary engine
help and reading an ASDF definition in Studio leave the companion inactive.

## Give a panel a lifetime

```lisp
(defpackage #:lantern/studio
  (:use #:cl)
  (:local-nicknames (#:studio #:lisp-graphics/studio)
                    (#:ui #:lisp-graphics/ui)
                    (#:help #:lisp-graphics/help))
  (:export #:install #:brightness))
(in-package #:lantern/studio)

(defun brightness (fuel)
  "Clamp FUEL to the unit interval."
  (min 1 (max 0 fuel)))

(defclass details (ui:component)
  ((project :initarg :project :reader project)))
(defmethod ui:view ((self details))
  (ui:label (princ-to-string (studio:selection (project self)))))

(defun install (project)
  (let ((book (help:make-catalog :lantern/studio "lantern/studio")))
    (help:add-task book "Set brightness" 'brightness
                   :example "(lantern/studio:brightness 0.5)" :topics "fuel light")
    (studio:register-help book))
  (studio:register-panel "Lantern measurements"
                         (lambda () (make-instance 'details :project project))
                         :for '(:scene-node) :dock :bottom))
```

Use `studio:load-extension` on an open project to install or reload its
companion. `studio:install-extension` accepts a system name and installer
directly. Inspect `studio:extension-system`, `studio:extension-help` and
`(studio:panels :bottom (studio:selection project) project)`. Call
`studio:unload-extension` in `unwind-protect` outside the editor.
Registrations outside an installer are still image-wide.

Inside the installer, schedule cancellation of jobs and release of
subscriptions with `studio:on-unload`. Wrap late callbacks with
`studio:extension-callback`. A failed install unwinds cleanup in reverse
order and retains the previous registrations. Class definitions, global
side effects and arbitrary code executed by ASDF cannot be rolled back.
Use fresh processes for projects that conflict in package or system names.

## Verify isolation

Use `studio:propose`, `studio:preview` and `studio:commit` on the owning
project. Bind `(studio:with-extension (project) ...)` around direct
`draft:operations` and draft edits on that thread. After a reload, propose
again. Never keep using an edit from a replaced companion.

Run `./lge check extensions studio-panels`. Verify same-title panels in
two projects, failed installation, repeated reload, project switching,
undo and a fresh CLI process. Keep the extension independent of private
Studio packages and editor globals.
