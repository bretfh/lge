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
| `make studio-lisp` | Change Gate A’s speed in Courtyard. Press F6 to play, WASD to walk, E at a switch and F8 to edit. |
| `make studio` | Visit [Studio](http://127.0.0.1:8390/studio) in a browser. |
| `make repl` | Load the [Courtyard example](examples/courtyard/application.lisp) in SBCL. |

Native controls need an SDL GPU driver. Set `LGE_PROJECT` to a JSON file
outside `output/` to keep your work. A missing file opens Courtyard.
Ctrl+S saves the scene. Use one writer per project.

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
