---
name: lge-engine
description: Change LGE itself - the engine under src/ and native/, Studio, its tests, build or release. Skip for a project that only uses LGE.
---

# Change the engine or Studio

The engine is the product. It is never changed to suit one project, and Studio
gets no private way in: it is built from the same `ui:`, `app:` and `studio:`
calls as any other application. When Studio needs something, make it a public
call and use it from there.

## Where things are

| Path | Holds |
| --- | --- |
| `lisp-graphics.asd` | Every system and what it depends on |
| `src/app.lisp`, `src/core.lisp` | Hosts, sessions, the tree of nodes |
| `src/ui.lisp`, `src/ui/` | Controls, layout, style, input |
| `src/canvas.lisp`, `src/render.lisp`, `src/resource.lisp` | Drawing and assets |
| `src/studio/` | What Studio knows about projects, documents, git and checks |
| `src/builder.lisp`, `src/builder/` | Windows read from source and written back |
| `native/application/` | SDL, GPU, Cairo and audio |
| `native/studio/` | Studio's pages and panels |
| `src/client/`, `src/serve/` | The browser side, compiled by JSCL, and its server |

## Write it the way it is written

- Extend with CLOS. Look for the generic function that already dispatches on what
  you have, and add a method or a class. Do not add a parallel function, a flag or
  a `cond` over kinds.
- Use the words already in the code. "color", never the British spelling, except
  where saved files and the client already have it.
- No comments and no explaining prose under `src/`. Exported calls get a short
  docstring that says what they do.
- A file is at most 400 lines, ASCII, and its package is named for its path.
- Common Lisp only. Libraries come through guix and `ocicl.csv`.
- No code that reads old formats unless someone asks.

`test/check.lisp` and `test/documentation.lisp` enforce most of this.

## Check it

| After changing | Run |
| --- | --- |
| Anything | `make check` |
| `src/ui` | `make widget page app-parity` |
| `native/`, `src/studio`, Studio | `make studio-lisp-check studio-ui-check` |
| `src/client`, `src/serve` | `make live client-live widget-live` |
| Exported names or docstrings | `make documentation-check` |

One native test by itself:

```sh
SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy \
  sh native/lisp --script native/test-run.lisp sh native/lisp --script test/designer.lisp
```

Run the ones that cover the change, not all of them. Never delete the compiled
cache to fix a problem, and never stop a process you did not start. GitHub runs
the full set on Linux and macOS for each push.

A control that works in SDL has to work in the browser from the same source. A
bug is fixed with a test that fails without the fix. Say which checks you ran.
