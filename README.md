# Lisp Graphics Environment

LGE is a Common Lisp toolkit for applications, games and editors. Run the
same scene in an SDL3 window, in a browser or headlessly. Studio uses the
same controls and scene lifecycle as your application.

Working with a coding agent? [AGENTS.md](AGENTS.md) points it at the skills.

## Try it on Linux

From a checkout with GNU Guix, choose a command. The first run compiles
the required Lisp and shaders.

| Command | What to try |
| --- | --- |
| `make application` | Drag a Library row onto the pin target. Press F12 to inspect controls. |
| `make studio-lisp` | [Create or open any system](#design-an-application), design a window, edit its Lisp and run it. Or choose Scene to play Courtyard with F6. |
| `make studio` | Visit [Studio](http://127.0.0.1:8390/) in a browser. |
| `make repl` | Load the [Courtyard example](examples/courtyard/application.lisp) in SBCL. |

Native controls need an SDL GPU driver. Set `LGE_PROJECT` to a JSON file
outside `output/` to keep your work. A missing file opens Courtyard.
Ctrl+S saves the scene. Use one writer per project.

## Design an application

1. Run `make studio-lisp`. Under **Projects**, type a name such as
   `harbor`, check the folder and click **Window**. Studio writes an
   ordinary ASDF system there and opens its window in the designer.
2. Select Start on the canvas. In **Style**, choose **Class** and click a
   swatch. Choose **Hover** and enter `#125441` in Fill. **This control**
   changes just the selected ID. Clear a field to remove that declaration.
3. Drag a Button onto `main`. Under **Layout**, set its Text and Action,
   pressing Enter for each. **Open handler** goes to its method, or adds
   one.
4. **Run** loads the system and calls its `:entry-point`. The window runs
   inside Studio with its own controls and focus. If something fails, the
   button above the REPL goes to the line. **Show** opens one window by
   itself. **Test** runs `asdf:test-system`.
5. **Lisp** lists the system's files, dependencies and entry point. Adding,
   renaming or removing one shows the change to the `.asd` before it is
   saved. **New system** adds a client beside a server.

**Open** takes the name of any system ASDF can find, or a path to an
`.asd`, folder or Lisp file. Opening never runs the project's code. Studio
asks before the first run of a project it did not create.

**Review** compares a teammate's file saved beside yours as
`proposal.lisp`. **Export** builds a standalone SDL executable on Linux.
**Play & export** turns that build into an archive with notices and
checksums. The program installs itself with `--install`.

Press **Help** or F1 on any page to read what it does. The
[manual](docs/Studio.org) has the same text for every page, including
Changes, Checks, Notes and Hand over.

The same calls work from a REPL, with no window needed.

~~~lisp
(asdf:load-system :lisp-graphics/project)
(defvar *harbor* (lisp-graphics/studio:new-project "harbor" :in "~/src/" :template :window))
(lisp-graphics/studio:add-file *harbor* "charts" :template :window)
(lisp-graphics/studio:run *harbor*)
~~~

### One buffer, two ways to edit

**Game code** and **Design → Lisp** use a multiline editor. Select with
the mouse or Shift and arrows, find with Ctrl+F and undo or redo with
Ctrl+Z/Y. In the Design REPL, try these on the open buffer.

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

GitHub runs the same targets on each push: Linux with guix at the commit in
`channels.scm`, macOS with the SBCL that `make FOREIGN=1 sbcl` fetches and the
libraries in `ocicl.csv`. A `v*` tag builds Studio for each and publishes it.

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
