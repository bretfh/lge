---
name: lge-studio
description: Use LGE Studio, the IDE for Common Lisp projects - open a project for a person, inspect or edit its windows through Studio's Lisp API, export a program, or carry out a request that Studio handed over. Use when the task mentions Studio, the designer, exporting, or a request received from Studio.
---

# Studio

Studio works on the same files you do. It reads a window's `ui:view` form out of
the Lisp source, shows it as something to select and drag, and writes each change
back into that form. There is no separate design file. Whatever you write by hand
shows up in it, and whatever a person changes there shows up in the source, so
read a file again before you edit it.

What each page does is in `docs/Studio.org`. The person sees it with F1.

## Open it for someone

```sh
./lge studio /home/me/code/egg    # designer open on it
./lge studio                      # the Projects page
```

It needs their screen, so do not start it yourself unless they ask. Studio takes
in files that change on disk while it is open.

## Keep a window easy to design

The designer can edit what is written as plain calls and shows the rest as a
block it does not touch.

- Make the body of `ui:view` one `ui:` call with the others nested in it, and
  write options as literals. A `let` around the whole view turns the whole view
  into one block. Compute values in readers and small functions instead.
- Give controls IDs, so a selection and its handler can be found by name.
- Put looks in rules of a `ui:stylesheet` rather than in `:style`, so a change
  applies to every control of that class.
- One `ui:handle-action` method per message. **Open handler** goes to it.
- Keep `:entry-point "egg:start"` in the `.asd`. Run and Export start there.

## Do the same from Lisp

Everything the designer does is a call in `lisp-graphics/studio`. Edits are
written to the source and can be undone.

```lisp
(asdf:load-system :lisp-graphics/studio)
(defpackage #:work (:use #:cl) (:local-nicknames (#:studio #:lisp-graphics/studio)))
(in-package #:work)

(defvar *project* (studio:open-project "/home/me/code/egg/"))
(studio:load-project *project*)
(defvar *view* (studio:open-view *project* (uiop:find-symbol* '#:main '#:egg) :width 420 :height 420))

(studio:select *project* (studio:pick *view* 210 345))          ; the control at a point
(studio:properties *project* (studio:selection *project*))      ; what can be set, and where it was written
(studio:commit *project*
               (studio:propose *project* :set-property :subject (studio:selection *project*)
                               :property :background-color :value "#266457" :scope :rule))
(studio:undo *project*)
```

`:scope :rule` changes the stylesheet rule and `:scope :definition` the one
control. Other useful calls: `studio:add-file`, `studio:add-dependency`,
`studio:add-system`, `studio:add-handler`, `studio:rename-file`,
`studio:search-project`, `studio:test`. Editing the files by hand is just as
good. Use these when the change is about a selection or must be one undoable step.

## Export

`./lge build /home/me/code/egg` is enough from a shell. From Lisp:

```lisp
(let ((job (studio:export *project* "/home/me/built/")))
  (lisp-graphics/provider:wait job)
  (list (lisp-graphics/provider:status job) (lisp-graphics/provider:result job) (studio:build-log job)))
```

The result is one Linux program that needs no Lisp. It is built with guix, and
the first build also needs a checkout of Miser at `../miser` or in `MISER_SRC`.
Run it with `--self-test` and the two `SDL_` variables set to check that it
starts. Building for the browser is not possible yet.

## When Studio handed you the request

You were started by the Hand over page if `LGE_REQUEST` is set. The request is on
standard input and in that file. You are in a private copy or a branch, so
change files here and nowhere else. `LGE_MCP`, when set, is a file describing an
MCP server with the tools you were given. A person reviews the result before it
is taken, so end with a short account of what you changed and what you did not
check.
