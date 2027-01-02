---
name: lge-debug
description: Reproduce and diagnose LGE application failures, input or rendering discrepancies, replay divergence and frame costs. Use headless Lisp, offscreen SDL and Studio debugging or recording tools.
---

# Reproduce the first wrong result

Record the project, entry point, host, seed, starting data and shortest
input sequence. Work on a copy of persistent state. Use the same project
and asset revisions when comparing hosts. Set `LGE_BACKTRACE=1` on a
failing launcher command for Lisp error details.

## Start at the failing layer

- **Window or input.** Use `./lge look PROJECT controls` from the engine
  checkout. Prefer stable IDs over screen coordinates. Insert `controls`
  before and after the suspect step and `shot:PATH.png` where the screen
  first looks wrong. Inspect the image. Controls alone cannot show clipping,
  a missing model or a drawing error.
- **Timing or rules.** Start a fresh headless host with `app:run`. Drive
  exact events and elapsed time with `app:drive`. At a fixed `:rate` one
  drive can run zero to eight ticks. Compare `app:tick`, `app:elapsed`
  and `app:sample` separately. For multiple viewers, specify `:viewer`.
- **Live state.** In Studio's Running page, pause and step. Use Edit to
  find a control's source. For an error, inspect the stack and variables,
  fix the definition, then choose an applicable restart. Own process
  isolates a program that can interrupt Studio.
- **Performance.** Repeat the same scene and input after warmup. Inspect
  `app:sample-cost` and Studio's Measure view. Separate CPU, allocation
  and rendering costs from presentation and device work. Compare the
  same host, viewport, assets and run length.

## Inspect the running image

Use `./lge repl status` to identify the managed host and check its PID.
For a new host use `./lge run PROJECT --repl=off` or
`./lge studio PROJECT --repl=off`. Only enable access on a trusted machine.
Any local process can run Lisp with your permissions while nREPL is on.

```sh
./lge repl on
./lge repl eval --session bot '(package-name *package*)'
```

Use the same `--port N` throughout if the host chose a custom port.
Pipe longer forms to `./lge repl eval --session bot`. Check its exit status.
Use a unique session name for each agent. It selects a package and an
interrupt target. All sessions share the application state. Use `app:post`
for work on the application thread. To cancel a stuck form, run
`./lge repl interrupt --session bot`. If you enabled access, restore it
with `./lge repl off` when done. That disconnects everyone on this host.

## A small timing regression

At `./lge lisp`, use the bundled Courtyard scene to drive a single press.

```lisp
(asdf:load-system "courtyard")
(in-package #:courtyard)
(let ((host (app:run #'make-courtyard :backend :headless)))
  (unwind-protect
       (let ((gate (world:find-actor (level (app:root host)) "west")))
         (app:drive host :events (list (list :key (app:key-code :space) 0)))
         (loop repeat 3
               do (app:drive host :seconds 1/4)
               collect (round (* 100 (world:state-value gate "amount")))))
    (app:stop host)))
```

The unedited example returns `(40 80 100)`. For your project, assert the
first incorrect observation in the same way. For held input, include a
release. Verify the fix on the host where the fault appeared.

## Keep the evidence

In Running, use Replay and Save as check for a single-window entry point.
Run `./lge test PROJECT` and verify that the check ran. Compare the first
divergent sample, its inputs and the last good state.

For a custom simulation use `./lge help studio/replay:make-adapter`.
Observe detached data. Preserve external inputs and timing. A loaded
recording alone is a capture. Check `studio/replay:capability` before
promising reconstruction. Use `studio/replay:branch` to change input while
keeping the original. Test a checkpoint against a replay from the beginning.
