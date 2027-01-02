---
name: lge-studio
description: Use LGE Studio to inspect or edit an existing ASDF project, preview reversible changes from Lisp, work with the designer, or carry out a Studio Hand over request.
---

# Work on the same project as Studio

From the engine root, use `./lge studio PROJECT` for a requested desktop
session, or `./lge studio PROJECT --browser` for a requested browser
session. Open a scene JSON file directly to inspect the scene on its own.
F1 explains the current workspace. Use `./lge help --guide` to list the
same topics, then `./lge help --guide running-page` for Running, for example.
For unattended edits use the public
Lisp API or work in the project's files.

## Find the right subject

- In Running, choose Edit, select the control and use Open in Code.
  Interact returns input to the program. For a rendered object, pause,
  choose Edit and use Inspect hit to see the selected surface and part.
- The window designer reads the project's `ui:view` method. Keep the
  outer layout a literal control call, give interactive controls stable IDs
  and put dynamic logic in readers. Leave computed forms intact when editing.
- Shared styles live in `ui:stylesheet` rules. Use `ui:handle-action`
  methods for messages. Keep the system's `:entry-point` runnable.

## Preview a source edit from Lisp

In `./lge lisp` from the checkout, try this on the bundled timer.
`studio:open-project` inspects the system definition. `studio:open-view`
loads the project's code, so use it with a trusted project.

```lisp
(asdf:load-system :lisp-graphics/studio)
(defpackage #:tour (:use #:cl) (:local-nicknames (#:studio #:lisp-graphics/studio)))
(in-package #:tour)
(let* ((project (studio:open-project "examples/egg/"))
       (view (studio:open-view project "egg::main" :width 420 :height 420)))
  (unwind-protect
       (let* ((target (studio:pick view 210 345))
              (change (studio:propose project :set-property :subject target
                                      :property :background-color :value "#266457"
                                      :scope :rule)))
         (studio:preview project change))
    (studio:close-view project view)))
```

This picks Start and returns the proposed files without writing them.
For another project, use `studio:windows` and `studio:properties` to find
the class and editable scopes. Use `:definition` for one control or
`:rule` for a shared style. Review the preview before `studio:commit`.
Use `studio:undo` and `studio:redo` on the project to verify reversibility.

Keep the target captured when the edit began. If a file changes underneath
you, inspect `studio:reload-files` for conflicts, re-read the source and
prepare a fresh change. Reopen the affected view and exercise its handler.

## Work handed over by Studio

When `LGE_REQUEST` is set, the request arrives on standard input and in
that file. Work inside the supplied private draft or branch. `LGE_MCP`,
if present, points to the granted tool configuration. Keep credentials
out of logs and use only the granted scope. Leave the result for review
with a short account of the changes, checks and remaining uncertainties.
