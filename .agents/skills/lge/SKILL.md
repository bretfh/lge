---
name: lge
description: Start or resume a Lisp Graphics Environment project, discover public APIs, choose an ASDF template and verify the first interaction. Use for LGE onboarding or choosing a workflow.
---

# Start with a working program

Use the checkout's `lge` launcher. It resolves the pinned Lisp dependencies
and runs the requested command. Allow time for first compilation. For a
fresh installation see the [README](../../../README.md). Start from the
engine root for the examples below.

## Find the next operation

| Need | Command |
| --- | --- |
| List commands or common tasks | `./lge help` or `./lge help --tasks` |
| Search by topic or browse a package | `./lge help camera` or `./lge help ui:` |
| Inspect the arguments of public calls | `./lge help ui:button ui:handle-action` |
| Browse Studio's built-in guides | `./lge help --guide` or `./lge help --guide first` |
| Find supported calls and systems | `./lge help --stable --json` |
| Read a call from an automated tool | `./lge help --json ui:button` |
| Start a fresh Lisp | `./lge lisp` |
| Attach to a running Studio or project | `./lge repl status`, then `./lge repl --session bot` on an enabled host. See [live debugging](../lge-debug/SKILL.md). |

At the REPL, load the relevant project systems and `lisp-graphics/help`.
Use `(lisp-graphics/help:lookup "ui:button")` for a string-keyed record.
Check the returned status before using a signature. A missing result can
mean the owning system is absent from the image. To document a project’s
own exports, follow [lge-extend](../lge-extend/SKILL.md).

## Open or create

For existing work, read the project's instructions, ASDF systems, entry
point and tests first. Studio and the command line use the same files.
A folder, an explicit `.asd` or a registered system name can identify a
project. Use an explicit file when a folder contains several systems.

For a new project, create it beside the engine in an unused directory.
Pick a name distinct from the example systems.

```sh
lge="$PWD/lge"
(cd .. && "$lge" new lantern window)
"$lge" look ../lantern controls click:start
```

The window template's Start handler prints a greeting. Change the button,
handler or drawing in `lantern.lisp`, then exercise it again.

| Template | Starting point |
| --- | --- |
| `window` | Controls and layout, with room for a custom `ui:surface` |
| `illustration` | A window with editable artwork |
| `2d` | A moving GPU sprite with directional input |
| `3d` | A scene document with a player and floor |
| `console` or `blank` | A terminal program or minimal entry point |

## Prove one interaction

For a known example, exercise the timer and inspect its visible controls.

```sh
./lge look examples/egg controls click:start wait:90 controls
```

The controls listing should change from Start to Pause. For the
actual project, choose a meaningful action, append `shot:PATH.png` with
a fresh output path, and inspect the result. Use `./lge look PROJECT`
with no steps to list input options. Console programs use `./lge run PROJECT`.

Run `./lge test PROJECT` for project checks. Verify that the intended
checks were discovered. Connect a project's test system with ASDF
`:in-order-to` when adding durable tests. Use `./lge run PROJECT` or
`./lge studio PROJECT` for a requested interactive session. See the
[workflow table](../../../AGENTS.md) for specific domains.
