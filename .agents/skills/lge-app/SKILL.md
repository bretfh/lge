---
name: lge-app
description: Write an LGE window, tool or 2D game in Common Lisp - components, controls, stylesheets, drawing, keys, time, files and tests. Use when writing or changing the code of a project made with LGE.
---

# Write an application

Read `examples/egg/egg.lisp` first, a timer in 54 lines, and
`examples/snake/snake.lisp` for a game in 92. `examples/files/files.lisp` has a
table, a split and dialogs. Each is a whole project in one source file. Copy that shape: package, state, rules, styles, view, actions,
`start`. Write the fewest lines that do what was asked.

## How a window works

A window is a CLOS class. Three methods matter.

- `ui:view` returns a fresh tree of controls from the current state. It is
  called again after every change, so it only reads. Make its body one `ui:`
  call, with no `let` around it, or Studio's designer cannot see inside.
- `ui:handle-action` changes the state. Specialize the second argument on the
  message the control sends, `(action (eql :start))`. The view is drawn again
  afterwards by itself.
- `ui:shortcut` answers a key that no control took.

State lives in slots. There is no binding, no event bus and no global window.
When something other than an action changes the state, call `ui:invalidate`.

`ui:event-value` is the button's `:value`, the text of a field or the key of a
row. `ui:event-subject` is what the view passed as `:subject`. `ui:event-id` is
the control.

## Choose a control

| For | Use |
| --- | --- |
| Arranging | `ui:row`, `ui:column`, `ui:box`, `ui:split`, `ui:tabs`, `ui:gap` |
| Text and pressing | `ui:label`, `ui:button`, `ui:menu`, `ui:check`, `ui:choice` |
| Typing | `ui:text-field`, `ui:number-field`, `ui:slider` |
| Many things | `ui:table` with sortable columns, `ui:tree`, `ui:thumbnails`, `ui:list-view` for rows you build |
| A question or a form | `ui:dialog`, closed with `ui:close-dialog`. Give its view `:background :panel` |
| Your own drawing | `ui:surface` |
| A picture file | `ui:image` |

`./lge help ui:table ui:dialog` prints what each
takes. Do that before you use one for the first time. Do not draw a list, a
divider or a scroll bar yourself.

- Every control that is pressed or typed in needs an `:id`, a string that is
  unique and stays the same between drawings. Make it from the thing it stands
  for, such as `"open-notes.txt"`, not from its place in a list.
- `:width :grow :height :grow` takes the space that is left. The outermost
  container needs both to fill the window.
- A text field sends its message on Enter. `ui:editing` reads what is typed
  before that.

## Style it

Give controls a `:class` and put the look in one `ui:stylesheet`, given to the
outermost container. The forms are LASS and the properties are CSS names.

```lisp
(defparameter *styles*
  (ui:stylesheet
   '(".row" :height 32 :padding "0 12px" :background-color "transparent" :text-align "left")
   '(".row:hover" :background-color "#ecebe6")
   '(".row.chosen" :background-color "#d6e4ff" :color "#153577")))
```

Classes combine with a space, `:class "row chosen"`. The states are `:hover`,
`:active`, `:focus`, `:focus-visible`, `:disabled`, `:selected` and `:checked`.
Fonts, borders, shadows, gradients, flex, grid and `transition` work. A property
that does not exist is an error when the sheet is made. A label does not take its
container's color, so give one to `"label"` or to its class. Text that does not fit
its control is cut, so look at it. To lay a panel over a drawing, put both in a
`ui:box` and give the panel `:position "absolute"` and `:inset 0`.

## Draw

`(ui:surface FUNCTION :columns 100 :rows 100)` calls FUNCTION to draw in units
of your own, scaled to fit. Inside it use `canvas:box`, `canvas:line`,
`canvas:path`, `canvas:text`, `canvas:image` and `canvas:with-transform`. A color
is `#xRRGGBB`. Later calls cover earlier ones. `:on-pointer` with an `:id` sends
presses and drags in the same units. The system has to depend on
`lisp-graphics/canvas`.

`(canvas:tone :glass 72)` plays a note, and may be called from `core:advance` or
an action. The voices are `:glass`, `:silk`, `:keel`, `:thump`, `:spray` and `:tide`.

## Time

Two methods from `core:` make a window move by itself.

```lisp
(defmethod core:next-wakeup ((self main))
  (if (running self) 0 (call-next-method)))   ; seconds until the next turn

(defmethod core:advance ((self main) seconds)
  (call-next-method)                             ; style transitions need this
  (when (running self) ... (ui:invalidate self)))
```

`seconds` is the time that passed and is not constant. For a game that moves in
steps, add it up and take a step each time there is enough. Return 0 to draw
as fast as the machine can, or `1/10` for a clock that needs no more. Return the
inherited wakeup when nothing moves, so an idle window uses no processor.
`(app:run ... :vsync t)` draws once for each refresh of the display instead.

## Keys

`ui:shortcut` is called with `(:key CODE MODIFIERS)` when a key goes down and
`(:key-up CODE MODIFIERS)` when it is let go. `(app:key-name code)` gives the
name: `"KeyW"`, `"Digit1"`, `"Space"`, `"Enter"`, `"Escape"`, `"Backspace"`,
`"ArrowUp"`. Return true for a key you used. A focused field takes typing, a
focused button takes Space and Enter, a table or tree takes the arrows, Home, End
and Enter once a row was clicked, any other list scrolls with them, and Tab
and F12 belong to the engine. A button that was clicked keeps the focus. If Space
means something in your window, call `(ui:focus self nil)` in the action.

## Files on disk

Pictures, sounds and data that ship with the program are resources. Name them
once with `(resource:register :paper "paper.png" :system "egg")` and use
`:paper` wherever a picture or sound goes. A built program then carries them.
Files that belong to the person using it are read with ordinary Lisp. Handle the
errors: show what went wrong in the window instead of letting it stop.

## Test it

- Test rules by calling them as plain functions.
- `(ui:with-view (host component) ...)` mounts a window without a display.
  Inside it `ui:click`, `ui:bounds`, `ui:send-input` and `ui:computed-style` use
  the same layout and input as the real one.
- To let time pass, make the host with `app:run`, which is headless by default,
  and call `app:drive` with `:seconds` or `:events`.
- Never `sleep` in a test.

Then look at it with `lge look`, as in the `lge` skill.

## Common mistakes

- Changing state inside `ui:view`, or doing slow work there. Read the folder or
  load the file when an action asks for it and keep the result in a slot.
- Reaching for a package below `ui:`, `app:`, `core:` or `canvas:`, such as
  `lisp-graphics/ui/runtime`, or using a symbol with `::`. If something really
  cannot be done from outside, say so. That is a fault in LGE worth reporting.
- Editing the engine to make a project work.
- Leaving out a system. `ui:` comes from `lisp-graphics/ui`, `app:` from
  `lisp-graphics/app`, `core:` from `lisp-graphics/core` and `canvas:` from
  `lisp-graphics/canvas`. Give each a nickname in `package.lisp`.
