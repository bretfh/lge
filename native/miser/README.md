# Running LGE with Miser

Select the implementation before Lisp starts. Select the display when you
call [APP:RUN](../../src/app.lisp). The same SDL host presents the render
graph and handles the window, input and audio on both implementations.

~~~sh
sh native/lisp
LGE_LISP=miser sh native/lisp -i
~~~

In either REPL, enter the following on the main thread.

~~~lisp
(asdf:load-system "bounce/application")
(lisp-graphics/app:run (lambda () (make-instance 'bounce:bounce))
                       :backend :sdl :title "Bounce")
~~~

For the browser, start the SBCL server environment with
`./lisp-graphics-sbcl` and use `:backend :browser`. A headless run returns a
host for `app:drive` and `app:stop`. The seed reproduces CL random streams
within an implementation. CL implementations can use different algorithms.

## Development

From the engine directory on x86-64 Linux with Guix, Git and Make, set
`MISER_SRC` if your Miser checkout is elsewhere than `../miser`. The checkout
must contain the commit pinned in [bootstrap](bootstrap). The build uses
the full implementation with ASDF, threading, gray streams and libffi.
The [library ports](libraries.patch) adapt dependency sources under
`output/miser-cl/libs/`. They leave the installed packages and Miser checkout
alone. The engine itself loads from this checkout on every launch.

~~~sh
make native-play GAME=orrery
make native-play GAME=orrery LGE_LISP=miser
make miser-repl GAME=orrery
make miser-play PROJECT=examples/courtyard/project.json
CL_SOURCE_REGISTRY=/home/me/sketch/ make native-play GAME=sketch \
    SYSTEM=sketch/application PACKAGE=sketch FACTORY=make-sketch LGE_LISP=miser
~~~

At the Miser REPL after `make miser-repl`, call
`(lisp-graphics/native::start)` to open the selected application.
The optional [network adapter](../network/application.lisp) connects to a
local game server with `native/run PORT live`. It converts incoming frames
to the same Lisp render declarations. Only this adapter needs libsoup.
A normal game needs no server.

## Distribution

~~~sh
make miser-package GAME=stage LGE_DIST=output/release
output/release/stage-guix --self-test
~~~

Use a fresh destination. The launcher loads your ASDF system and resolves
the factory before saving a world. At startup the executable calls that
factory and opens SDL. It embeds the VM and Lisp objects. Read static files
into the image at system load time if you want to ship a single file.
[Stage](../../examples/stage/game.lisp) retains PNG bytes and
[Orrery](../../examples/orrery/game.lisp) retains OBJ text. A file opened
by a runtime callback still needs to exist on the destination.

The Guix executable uses the build profile's library paths. The
`-linux-x86_64` executable uses the system loader. Install SDL3, libffi,
libgcc and a graphics driver supporting GLES 3 for graph applications.
Controls and [Canvas](../canvas/README.md) use SDL GPU, Vulkan, Cairo,
Pango and fonts. No installed Lisp or compiler is needed to run a game.

## Verification

| Command | Coverage |
| --- | --- |
| `make miser-check` | The shared thread tests, example scenes, actual SDL input, readback, audio and context recovery under Miser |
| `make studio-lisp-check` | The same application suites under SBCL, plus Studio |
| `make app-parity` | Application resources and draws through the browser, SDL and headless hosts |
| `make miser-offline-check GAME=stage` | Two executables outside the checkout, including a Linux container |
| `make miser-examples-check` | Six example applications and a Studio mesh project on both targets |
| `make studio-canvas-check` | Studio preview, edits, export, SDL launch and headless replay |
