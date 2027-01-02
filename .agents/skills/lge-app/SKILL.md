---
name: lge-app
description: Build or revise LGE application windows, tools, menus and forms. Use for CLOS components, controls, keyboard focus, responsive layout and Studio-editable views. For drawing inside a surface see lge-2d.
---

# Build a window that stays editable

Start with the `window` template for a new project. In an existing system
keep the entry point and package nicknames. Look at `examples/egg/egg.lisp`
for a timed component or `examples/files/files.lisp` for selection,
sorting and dialogs. Ask `./lge help ui:table ui:dialog` for live options.

## Connect one real interaction

1. Put persistent state on the component or in a model it owns. Make
   `ui:view` a read of that state. Give Studio one outer control call
   with nested controls and literal options. Put computations in readers
   and helpers. Studio preserves computed forms as opaque blocks.
2. Give each interactive control a stable string ID. For tables, use
   `:key-of` to identify the item across sorts and filters. Capture the
   edited item's identity in `:subject`. Check it is still current before
   committing a delayed edit.
3. Handle the message in a `ui:handle-action` method specialized on the
   verb. Read `ui:event-subject` and `ui:event-value`. For text, distinguish
   the draft from the Enter commit with `ui:editing`. Keep invalid input
   visible with a way to correct it.
4. Dispatch already invalidates the component. For background results,
   return to the application thread with `app:post`, check that the
   request is still relevant, update state and call `ui:invalidate`.

## Make the window feel deliberate

Give the root `:width :grow :height :grow` when it should fill the host.
Give flexible space to the content. Keep the primary action reachable
at small sizes. Use `ui:stylesheet` for classes and focus, hover,
selected and disabled states. Check label colors explicitly. Inspect
`ui:computed-style` and `ui:bounds` when a control clips or disappears.

Let focused controls handle typing, arrows and activation. The root's
`ui:shortcut` gets unclaimed keys. Return true for handled shortcuts.
Restore focus after a dialog. A clicked button may still claim Space.
For timed components call the inherited `core:advance` for transitions,
and return the inherited `core:next-wakeup` when idle.

## Prove the interaction

Mount the component with `ui:with-view`, use `ui:click` or `ui:send-input`
and assert model changes. See `test/examples/counter-check.lisp`.
Drive the actual entry point with `lge look`. For example, from the
engine checkout run `./lge look examples/egg click:start wait:90 controls`
and check for Pause. Exercise keyboard-only input, an empty list, a long
name and a failed operation. Inspect the window at the target size.
