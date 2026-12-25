# Lisp Graphics Environment

LGE is a Common Lisp toolkit for applications, games and editors. Run the
same scene in an SDL3 window, in a browser or headlessly. Studio uses the
same controls and scene lifecycle as your application.

## Try it on Linux

From a checkout with GNU Guix, choose a command. The first run compiles
the required Lisp and shaders.

| Command | What to try |
| --- | --- |
| `make application` | Drag a Library row onto the pin target. Press F12 to inspect controls. |
| `make studio-lisp` | [Create an application](#design-an-application), draw a layer, drop a button and edit its Lisp handler. Or choose Scene to play Courtyard with F6. |
| `make studio` | Visit [Studio](http://127.0.0.1:8390/studio) in a browser. |
| `make repl` | Load the [Courtyard example](examples/courtyard/application.lisp) in SBCL. |

Native controls need an SDL GPU driver. Set `LGE_PROJECT` to a JSON file
outside `output/` to keep your work. A missing file opens Courtyard.
Ctrl+S saves the scene. Use one writer per project.

## Design an application

1. Run `make studio-lisp`. Under **Projects**, enter Harbor and click
   **Illustration**. Draw on a Paint layer. **Interface** shows the
   composition in a Picture. **Application** starts without the picture.
2. Select Start on the canvas. In **Style**, choose **Class** and click a
   swatch. Choose **Hover** and enter `#125441` in Fill. Press Enter.
   **This control** changes just the selected ID. Clear a field and press
   Enter to remove that declaration.
3. Open **Lisp → view.lisp**. The `*styles*` parameter contains the rules.
   Change the hover color, press Ctrl+S, then return to **Interface**
   and preview Hover. Studio reads the view without running project code.
4. Drag a Button onto `main`. Under **Layout**, set its Text and Action,
   pressing Enter for each. **Open handler** jumps to its method in
   `actions.lisp` or adds one. Try `(set-text self "title" "Welcome")`
   inside the method. Save, choose **Run Lisp**, then click the button.
   Only run or export code you trust. **Stop** returns to editing.

**Review** compares a teammate's `view.lisp` saved beside yours as
`proposal.lisp`. **Export** builds a standalone SDL executable on Linux.
Visual edits save directly to `view.lisp`.
Keep custom logic in `actions.lisp`. The visual editor understands its
built-in control constructors and literal style rules.

The checkout writes under `output/studio-lisp/projects/harbor/`.
Use [Save a copy](native/studio/SAFETY.md) to keep work elsewhere.
The generated system runs independently of Studio. From a checkout REPL
try the following with `:sdl`, `:browser` or `:headless`.

~~~lisp
(asdf:load-asd (truename "output/studio-lisp/projects/harbor/harbor.ui/harbor.asd"))
(asdf:load-system :harbor)
(lge-project-harbor:run :sdl)
~~~

### One buffer, two ways to edit

**Game code** and **Design → Lisp** use a multiline editor. Select with
the mouse or Shift and arrows, find with Ctrl+F and undo or redo with
Ctrl+Z/Y. In the Design REPL, try these on the open `actions.lisp` buffer.

~~~lisp
(ed:execute (active-buffer) "1,4n")
(ed:execute (active-buffer) ",s/Record/Report/")
(ed:undo (active-buffer))
~~~

The REPL nickname `ed` means [`lisp-graphics/editor`](src/editor.lisp).
Lisp callers can use `lisp-graphics/studio:active-buffer` on the Studio
thread or `ed:open-file` for a separate buffer. `ed:replace-range` takes
zero-based character offsets with an exclusive end. Both interfaces
share selection, undo and explicit saves.

~~~sh
printf '1,5n\nq\n' | sh native/lisp --script tools/studio-lisp.lisp --ed README.md
~~~

Packaged Studio accepts the same `--ed FILE`. Addresses are one-based
and inclusive. Use `.` for the current line, `$` for the last, `p` to
print, `n` to number, `d` to delete and `s/old/new/g` for literal matches.
End input for `a`, `i` or `c` with a dot on its own line. Use `u` to undo,
`w` to write, `q` to quit cleanly and `Q` to discard. The process opens
one existing UTF-8 file and fails on errors or conflicting writes.

## Choose a Lisp and a display

The two rendering backends are SDL3 and the browser. SBCL and Miser are
Common Lisp implementations. Both run the same SDL application system.
Headless mode drives the same scene without opening a display.

~~~sh
make native-play GAME=stage                    # SBCL
make native-play GAME=stage LGE_LISP=miser     # Miser
make miser-package GAME=stage                 # save the application for Linux
~~~

The first Miser build needs the pinned revision in a local Miser checkout
at `../miser` or `MISER_SRC`. The bootstrap builds Miser with libffi under
`output/miser-cl/` and applies dependency ports there. A normal SBCL launch
needs no Miser checkout. The browser server and Studio editor run in SBCL.

The launcher loads `GAME/application` and calls the exported `GAME:MAKE-GAME`
function or instantiates the exported class
`GAME:GAME`. For your own system, set `SYSTEM`, `PACKAGE` and `FACTORY` to an
ASDF system, a package and an exported zero-argument function. Supply the
source directory through `CL_SOURCE_REGISTRY`. Use `PROJECT=path/to/project.json`
for a saved Studio scene. See [native builds](native/miser/README.md).

## Run a scene

Start `sh native/lisp` and run these forms on the main thread. Press Space
to toggle the west gate. Close the window to return to the REPL.

```lisp
(require :asdf)
(asdf:load-system "lisp-graphics/scene")
(load "examples/courtyard/application.lisp")
(lisp-graphics/app:run #'courtyard:make-courtyard :backend :sdl)
```

For the browser, start `./lisp-graphics-sbcl`, evaluate the first three forms
and run the following. Visit [Courtyard](http://127.0.0.1:8391/) and use
`(lisp-graphics/app:stop *host*)` to stop the server.

```lisp
(defparameter *host*
  (lisp-graphics/app:run #'courtyard:make-courtyard :backend :browser :port 8391))
```

See the [ASDF systems](lisp-graphics.asd) and [runnable examples](test/examples).
Run `make check scene-check` for headless tests, `make app-parity` for backend
comparisons and `make studio-lisp-check` for native Studio tests.

## Guix channel

Add LGE to `~/.config/guix/channels.scm`. With the default channels the file is

```scheme
(cons (channel
       (name 'lge)
       (url "https://github.com/bretfh/lge.git")
       (branch "main"))
      %default-channels)
```

Run `guix pull` and install the package you need with `guix install`.
To build directly from a checkout, run

```sh
guix build -L guix sbcl-lisp-graphics sbcl-lisp-graphics-sdl lisp-graphics-embed
```

| Package | Use |
| --- | --- |
| `sbcl-lisp-graphics` | Headless Lisp environment |
| `sbcl-lisp-graphics-sdl` | SBCL applications using `lisp-graphics/app-sdl` |
| `lisp-graphics-embed` | Clients like [Symacs](https://github.com/bretfh/symacs) that own the event loop |

The embedded package installs the scene, viewer and widget sources in
`share/lisp-graphics` and the [SDL3 raster host](native/embed/lge-sdl.h)
in `include` and `lib`. Link with `-llge-sdl -lSDL3 -lcairo`. Drive SDL from
the main thread and draw in logical coordinates between `lge_begin` and
`lge_present`. The [two-window test](native/embed/check.c) covers resizing,
pixel readback and teardown.

The [package source](guix/lge2/packages/embed.scm) pins a Git commit and
recursive hash. Publish the source commit before updating the pin.
The optional Chromium recipe under `contrib/guix` requires Nonguix.
Use `guix build -L contrib/guix cef` separately if needed.
