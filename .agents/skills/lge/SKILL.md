---
name: lge
description: What LGE and LGE Studio are, and how to start, run, test, look at and build a project with them. Use first for any request to make an application, tool or game with LGE, or when unsure where something goes.
---

# LGE from the outside

LGE is a Common Lisp engine for applications and games. Studio is its IDE.
A project is an ordinary ASDF system in its own folder, and the engine is a
library it depends on. Someone can open the same folder in Studio at any time,
so there is nothing to convert or export for it.

Run every command below from the engine's checkout, with absolute project paths.
`native/lisp` starts SBCL through guix with everything loaded. The first run
compiles for a few minutes. Set `SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy`
whenever you run a window yourself, so nothing opens on the person's screen.

## 1. Start the project

```sh
sh native/lisp --non-interactive \
  --eval '(asdf:load-system :lisp-graphics/studio)' \
  --eval '(lisp-graphics/studio:new-project "egg" :in "/home/me/code/" :template :window)'
```

This writes `/home/me/code/egg/` with `egg.asd` and `egg.lisp`. It is what Studio's Projects page does.

| Template | For |
| --- | --- |
| `:window` | Applications, tools, and any game that also has menus or buttons |
| `:2d` | Many moving sprites drawn by the GPU, no controls |
| `:3d` | A 3D scene with actors, edited on Studio's Scene page |
| `:console` | No window |
| `:blank` | An empty system |

Start from `:window` unless there is a reason not to. A board, a chart or a
whole 2D game is drawn inside a window with `ui:surface`.

## 2. Write it

Read the `lge-app` skill. Keep it small. A small game or tool is one
source file, and snake is under 100 lines (`examples/snake/`). Build what was
asked for and stop: no extra modes, settings, animations or helper layers. Split
a file only when it has grown past a few hundred lines.

## 3. Run, press and look

`tools/look.lisp` calls the system's entry point, does the steps in order on a
clock of its own and ends. A two second wait takes no time.

```sh
export CL_SOURCE_REGISTRY=/home/me/code//: SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy
sh native/lisp --script tools/look.lisp egg \
  controls click:start wait:2 shot:/tmp/egg.png key:space
```

| Step | Does |
| --- | --- |
| `controls` | Prints the ID, kind, title, bounds and state of every visible control |
| `click:ID` or `click:X,Y` | Presses a control or a point |
| `key:NAME` | Presses and releases a key, such as `space`, `up`, `w` or `Enter` |
| `down:NAME`, `up:NAME` | Holds a key and lets it go |
| `type:TEXT` | Types into the focused field |
| `wait:SECONDS` | Lets the program run |
| `shot:FILE.png` | Saves what the window shows |

Open the PNG and look at it. A program that passes its tests can still be ugly
or empty. Look at each screen it has, and at an awkward size or a long name.

## 4. Test it

A starter or a toy does not need a test file. Pressing through it with
`tools/look.lisp` is enough. When there are rules worth protecting, add one
`test.lisp` in a `NAME/test` system connected with `:in-order-to`.

```sh
sh native/lisp --non-interactive --eval '(asdf:test-system "egg")'
```

## 5. Give it to the person

- On their screen: `CL_SOURCE_REGISTRY=/home/me/code//: sh native/lisp --eval '(asdf:load-system "egg")' --eval '(egg:start)'`
- In Studio, designer open on it: `LGE_PROJECT=/home/me/code/egg/egg.asd make studio-lisp`
- As one Linux program without a Lisp: see Export in `lge-studio`.

## Where to read

- `sh native/lisp --script tools/help.lisp NAME...` for any call. `ui:` with
  nothing after it lists the package. Packages worth listing: `ui:` `app:`
  `canvas:` `core:` `resource:` `render:` `audio:` `studio:`.
- `src/studio/templates.lisp` has the code of every template.
- `examples/` has finished games and `test/examples/` short programs that are
  run by the tests.
- `docs/Studio.org` says what each page of Studio does.
- `docs/UI.org` is a design proposal. Where it disagrees with help, help is right.

## Done means

It starts from its entry point, you have looked at a picture of every screen, and
its test passes if it has one. Say plainly what you did not check.
