---
name: lge-game
description: Implement LGE gameplay and simulation, named inputs, progression, save and restore, or repeatable scenarios. Use for game rules, timing and viewer ownership. See lge-2d and lge-3d for presentation.
---

# Prove one playable interaction

Choose one action with a visible consequence. Define what the player can
tell beforehand and when the action becomes irreversible. Exercise the
same rule from input and from a deterministic test. A menu or preview
should be able to ask about a move without spending resources, advancing
randomness or revealing another player's hidden decision.

## Give state an owner

- Have the `app:run` factory create an independent session. For a portable
  scene see `examples/courtyard/application.lisp`. For a simulation with
  many similar entities see `examples/flock/simulation.lisp` and its
  `lisp-graphics/ecs` dependency. Keep rules callable without rendering.
- Bind named actions with `app:bind-action` in `core:enter`. Handle presses
  or releases once in `core:handle-event`. Sample `app:action-held-p` for
  continuous motion. Check focus loss, pause and reconnection for stuck
  keys. Distinguish the current viewer from a persistent player ID.
- Advance shared state once in `core:advance`. Render shared geometry
  in `core:render` and viewer-specific output in `app:render-view`.
  Try independent controls using `test/examples/two-viewers.lisp`.

## Decide how time passes

Inspect `./lge help app:run app:drive`. With `:rate 60`, the host retains
fractional steps and runs at most eight simulation steps per drive. Avoid
a second accumulator for that same simulation. Test a long stall and a
press on a frame too short for a step. Check the edge survives until it is
consumed exactly once. Pause time deliberately during modal choices.

Use a headless host with a known seed. Send real input events with
`app:drive` and advance controlled intervals. Check a rejected action,
a success, a failure and a restart. Use `unwind-protect` and `app:stop`.
Replay a second input path from the same setup. For timeline branching
see `test/examples/replay-gates.lisp`. Give `studio/replay:make-adapter`
detached observations and include the fields whose divergence matters.

## Keep progress recoverable

For versioned JSON inspect `./lge help game:save-game game:load-game`.
Validate the serialized state. Keep transient input and host objects out.
Use an isolated test path, reload in a fresh session and compare the next
steps. Upgrade to a new path. Simulate a failed write and an incompatible
file. Preserve the previous save and tell the player if progress is unsaved.

Finish by playing the actual loop. Test repeated inputs, doing nothing,
a shortcut around the goal and a second attempt. Report which outcomes
were observed directly and which were checked by assertions.
