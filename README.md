# Lisp Graphics Environment

LGE is a Common Lisp toolkit for applications, games and editors. Run the
same scene in an SDL3 window, in a browser or headlessly. Studio uses the
same controls and scene lifecycle as your application.

Working with a coding agent? [AGENTS.md](AGENTS.md) points it at the skills.

## Try it

`./lge` is the one command. Its Lisp libraries come from [ocicl](https://github.com/ocicl/ocicl),
pinned in `ocicl.csv`. SBCL, SDL3, Cairo and Pango come from GNU Guix where there is one. Elsewhere
install them with ocicl, glslang and SPIRV-Cross first. The first run compiles for a few minutes.

~~~sh
./lge new harbor        # start a project in this folder
./lge studio harbor     # open it in Studio
./lge run harbor        # run it
./lge build harbor      # make a program that needs no Lisp
./lge help              # every command, and any call: ./lge help ui:button
~~~

`./lge studio` alone opens the Projects page, and `./lge studio --browser` serves
the same editor at <http://127.0.0.1:8390/>. `./lge lisp` is the SBCL underneath, with
every library on its path.

A project is an ordinary ASDF system in a folder of its own. Scenes, sprites, tile
maps, scores and sounds are files in it that any window or game can use.

## Design an application

1. In **Project → Projects**, type a name such as
   `harbor`, check the folder and click **Window**. Studio writes an
   ordinary ASDF system there and opens its window in the designer.
2. Select Start on the canvas. In **Style**, choose **Class** and click a
   swatch. Choose **Hover** and enter `#125441` in Fill. **This control**
   changes just the selected ID. Clear a field to remove that declaration.
3. Drag a Button onto `main`. Under **Layout**, set its Text and Action,
   pressing Enter for each. **Open handler** goes to its method, or adds
   one.
4. **Run app** loads the system and calls its `:entry-point`. The window runs
   inside Studio with its own controls and focus. If something fails, the
   button above the REPL goes to the line. **Run window** opens one window by
   itself. **Test** runs `asdf:test-system`.
5. **Code → Lisp** lists the system's files, dependencies and entry point. Adding,
   renaming or removing one shows the change to the `.asd` before it is
   saved. **New system** adds a client beside a server.

**Open** takes the name of any system ASDF can find, or a path to an
`.asd`, folder or Lisp file. Opening never runs the project's code. Studio
asks before the first run of a project it did not create.

**Review** compares a teammate's file saved beside yours as
`proposal.lisp`. **Export** builds a program, as `./lge build` does.
**Project → Release** turns that build into an archive with notices and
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

**Code → Lisp** is a multiline editor. Select with the mouse or Shift and arrows, find with Ctrl+F and undo or redo with
Ctrl+Z/Y. In the project console, try these on the open buffer.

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
printf '1,5n\nq\n' | ./lge ed README.md
~~~

Addresses are one-based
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
./lge build harbor              # SBCL
./lge build harbor --miser      # Miser
LGE_LISP=miser ./lge lisp -i    # a Miser REPL
~~~

An SBCL program holds its Lisp. Made in a downloaded Studio, it also has its C libraries
beside it and runs on other Linux systems. Made with `./lge build`, it uses those of the
computer it was built on. A Miser program is smaller, and one of the two it makes runs on any
recent Linux. See [building with Miser](native/miser/README.md).

## Sound

A score is notes and clips in a file. Studio plays it with the engine's own
instruments, or live with [SuperCollider](native/studio/collider.lisp), so a change
is heard while it plays. **Freeze** writes what you hear to a sound file. The game
plays that file and needs no SuperCollider. Set `LGE_SCSYNTH` to use another
`scsynth` than the one from Guix.

## Run a scene

Start `./lge lisp` and run these forms on the main thread. Press Space
to toggle the west gate. Close the window to return to the REPL.

```lisp
(require :asdf)
(asdf:load-system "lisp-graphics/scene")
(load "examples/courtyard/application.lisp")
(lisp-graphics/app:run #'courtyard:make-courtyard :backend :sdl)
```

For the browser, evaluate the first three forms and run the following. Visit [Courtyard](http://127.0.0.1:8391/) and use
`(lisp-graphics/app:stop *host*)` to stop the server.

```lisp
(defparameter *host*
  (lisp-graphics/app:run #'courtyard:make-courtyard :backend :browser :port 8391))
```

See the [ASDF systems](lisp-graphics.asd) and [runnable examples](test/examples).
`./lge check` runs every test and `./lge check engine` one suite, or a test by its
name. `tools/workflow check engine` runs it in a clean Debian, with
[Dagger](https://dagger.io) and `misericorde` in `../misericorde` or `MISERICORDE`. GitHub
runs the same steps on each push, and `./lge check` itself on macOS.
`tools/workflow release VERSION` packages Studio for Linux in one folder with its libraries, and
`tools/workflow try` runs that where nothing else is installed. `sh native/release VERSION` makes the
macOS app, and a `v*` tag publishes both.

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
