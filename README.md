# LGE · Lisp Graphics Environment

Build a game, a drawing tool, or the editor you wish you had. LGE is a
Common Lisp library for interactive programs and **Studio** is an editor
built with it. Run the same application in a desktop window, in a browser,
or headlessly on a clock you control.

![Editing a gate in Studio, playing the scene and replaying the moment it opens](docs/courtyard.gif)

*When the red gate finished opening, how far had the blue gate moved?*
Studio lets you go back to that instant, inspect both gates and try a
different timing.

## Try the scene

Install [ocicl](https://github.com/ocicl/ocicl) and put it on your PATH.
The first run downloads [pinned Lisp libraries](ocicl.csv) and may take a few
minutes to compile. On Guix the launcher supplies the [development environment](manifest.scm).
Elsewhere you'll need SBCL, SDL3, Cairo, Pango, glslang, SPIRV-Cross and a
graphics driver. See the [Linux](.dagger/main.lisp) and
[macOS](.github/mac/action.yml) build environments for details.

From the folder where you keep projects, run

~~~sh
git clone https://github.com/bretfh/lge.git
cd lge
./lge studio examples/courtyard/project.json
~~~

Select **Gate A**, change **Speed** from `1.6` to `0.8` and press Enter.
The inspector should show **1.25 s** to open. Press **F6** to play.
Trigger **Switch A**, then **Switch B**. Pause and select Gate A's
**Opened** event. Try a longer delay between switches. **F8** returns
to the draft, where **Undo** restores the speed.

Drag the arrows beside **Speed** for a live timing preview next to the gate.
Release to apply one edit or press Escape to cancel. Use **Alt+1** through
**Alt+6** to switch workspaces and **F1** for the current page’s guide. Close Studio to return to the shell.

## Make something move

Create a project beside the checkout. The launcher writes a Lisp file
and an ASDF system, which describes the dependencies and entry point.

~~~sh
cd ..
./lge/lge new comet 2d
./lge/lge run comet
~~~

Move the mint square with the arrow keys. Close the window and try
the same move offscreen.

~~~sh
./lge/lge look comet down:right wait:0.5 up:right shot:before.png
~~~

In `comet/comet.lisp`, change `(defparameter *speed* 320)` to
`(defparameter *speed* 640)`. Repeat the command with `shot:after.png`.
The square should travel farther. Run `./lge/lge studio comet` to work
on the same files, or keep using your editor and REPL.

## Find your next step

| I want to… | Try |
| --- | --- |
| Make a desktop tool | [Build a counter](docs/First-window.md) or explore [Files](examples/files/files.lisp) |
| Draw inside a window | [Egg](examples/egg/egg.lisp) combines a canvas, timer and button |
| Make a game | [Snake](examples/snake/snake.lisp) handles turns and collisions |
| Simulate a crowd | [Flock](examples/flock/) uses the entity component system |
| Drive a 3D world from Lisp | [Courtyard](examples/courtyard/application.lisp) runs the scene above |
| Extend Studio | [Register a panel or add project help](.agents/skills/lge-extend/SKILL.md) |

Use `window`, `2d`, `3d`, `illustration`, `console` or `blank` with
`new`. Return to the LGE checkout to search the running system's
documentation.

~~~sh
cd lge
./lge help --guide first
./lge help --tasks pathfinding
./lge help render:sprites
./lge help --json ui:button
./lge help --stable
~~~

At `./lge lisp`, ask the same question from a fresh REPL.

~~~lisp
(asdf:load-system "lisp-graphics/help")
(asdf:load-system "lisp-graphics/ui")
(gethash "example" (lisp-graphics/help:lookup "ui:button"))
~~~

The [compatibility checks](test/compatibility.lisp) cover calls listed by
`--stable`. Other engine calls are experimental. A project can add its own
[tools and help](examples/courtyard/studio.lisp). Try the following command
with the bundled example. Only use `--project` with trusted code. It loads
the project's Studio companion.

~~~sh
./lge help --project examples/courtyard --json --tasks timing
~~~

A coding agent can [choose a workflow](AGENTS.md), inspect public calls
as JSON, drive the program with `look` and replay saved checks with
`test`. Studio's **Hand over** page lets you review work in a private draft.

## Connect to a running project

Start Studio with the local switch enabled and the nREPL port closed.
The same flags work with `./lge run PROJECT`.

```sh
./lge studio examples/courtyard/project.json --repl=off
```

From a second terminal, turn on access and check the process ID. You
and an agent can work in the same Lisp image.

```sh
./lge repl on
./lge repl status
./lge repl eval --session bot '(+ 20 22)'
./lge repl
```

Enter one line at a time. Type `:quit` to detach. For longer forms,
pipe them into `./lge repl eval`. Each session remembers its package.
Definitions and project state are shared. Use `./lge repl interrupt --session bot`
to cancel that session's current evaluation. `./lge repl off` disconnects
clients and lets running forms finish. You can reconnect with `on` without
restarting the project.

**Use this only on a trusted machine.** While enabled, any local process
can evaluate Lisp with your permissions on `127.0.0.1:4011`. There is no
authentication. Omit both launch flags to leave the switch and listener
disabled. Use `--repl` to start listening immediately or `./lge repl serve`
for a standalone Lisp. To run several hosts, pass a different `--port N`
to each host and use its port on every client command.

## Build and share

From the LGE checkout, choose the command for the output you want.
Use trusted projects and a fresh destination for each build.

~~~sh
./lge build ../comet ../comet-build
./lge release ../comet 0.1.0 ../comet-release
~~~

`build` prints the path to an executable. Run it with `--self-test`
to check startup. `release` builds a local archive and checksum and
prints both paths. It never uploads them. No Lisp installation is needed
on the target machine. Command-line builds use native libraries on the
target. For bundled libraries, build in packaged Studio and use **Release**.

Check `MANIFEST.txt` for startup requirements. `COMPONENTS.txt` lists
loaded systems and their declared licenses, plus bundled native libraries.
It can include build tools and missing declarations.

LGE is GPL software. A saved program includes runtime code. Review the
licenses of the runtime, dependencies and assets before distributing a build.

[Contributing](CONTRIBUTING.md) · [Studio manual](docs/Studio.org) · [Guix packages](guix/lge/packages/)
