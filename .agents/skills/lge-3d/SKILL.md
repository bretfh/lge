---
name: lge-3d
description: Build and inspect an LGE 3D scene, level, camera or custom renderer. Use for spatial layout, lighting, reusable scene instances, placement and surface picking. For posing a character use lge-motion.
---

# Build a scene from the player's view

Start a new editable scene with the `3d` template. Compare
`examples/courtyard/project.json` and `examples/courtyard/application.lisp`.
Run `./lge look examples/courtyard key:space wait:0.5` with a fresh
`shot:FILE.png` at the end to see the west gate opening.

## Block out one usable route

1. Set a scale and check it against the player, a doorway and a step.
   Start with one unit per meter. Give the player a visible destination
   and a way to recognize the return path. Use a fitted camera to
   inspect the layout and a player camera to judge distances.
2. Build the ground, large silhouettes and openings before small detail.
   Use separate scenes with Instance nodes for repeated objects. Vary
   orientation, material and spacing. Keep the interaction target clear
   of clutter. Avoid overlapping coplanar faces.
3. Establish the sky, ambient light and shadows. Check silhouettes and
   contact with the ground from the darkest and brightest spots. Add a
   focal color for usable objects and another cue such as shape or motion.
4. Use Studio's Generators for shapes and preview rebuilds before adopting
   them. For a new actor kind inspect `./lge help scene:register-kind` and
   `test/examples/beacon-kind.lisp`. Give fields bounds, units and help.
   Load the trusted definitions before validating the scene in each host.

## Keep play and inspection in agreement

- Inspect `./lge help scene:catalogue scene:validate scene:project-factory`.
  Validate after changing references. A fresh factory instance isolates a
  simulation from the edited document. See `test/examples/headless-project.lisp`.
- Start with the camera rig in `lisp-graphics/render`. Check
  `./lge help camera/rig:tick! camera/rig:follow!`. Supply a wall-distance
  query for the boom. Try backing into a corner, passing a door, orbiting
  and releasing the pointer while the body moves.
- Check `scene:route`, `scene:sees-p` and `scene:clear-distance` after a
  door moves. Compare the result with actual walking and the player's
  view. A route test alone cannot establish reachable interaction.
- For custom draws, use `scene:placement-matrix` for actor transforms.
  `render:draw-surface` needs world points and indices for the displayed
  instance. Retain the frame's inputs, including deformation, so a later
  inspection still picks the right surface.

In Studio, F6 plays the draft and F8 returns to editing. Trigger bypasses
player distance. Verify the route again through normal input in the
application. Inspect a captured player view with its HUD and check the
saved scene after reopening.

## Build and pick jointed triangle models

Load `lisp-graphics/model` for the standalone reader. A jointed model
has named parts, pivots, an RGB tint and a project-defined surface byte
at each vertex. For GLB characters use the [motion skill](../lge-motion/SKILL.md).
For the jointed profile, register the resource with an explicit kind.

```lisp
(resource:register :lantern "models/lantern.model" :kind :jointed-model :system "lantern")
(render:layout "ink" '(pos 3 :f32) '(tint 4 :u8 :normalise t))
(loop for part in (resource:value :lantern)
      collect (cons (model:name part) (geometry:part-mesh part "ink")))
```

The rendering step uses `lisp-graphics/render`. Bind local package nicknames
`model`, `geometry`, `resource` and `render` to their `lisp-graphics/` packages.
Prepare the whole list before replacing live meshes. Register each with
`geometry:submit` and a project-specific name. Use `geometry:indexed-mesh`
for other layouts. Supply conservative bounds for deformed instances.

In a `render:draw-surface` method return
`(geometry:surface :lantern mesh draw :revision revision)` with the same
mesh and revision that were drawn. The standard instance layout uses
`at`, `size` and `turn` as three floats each. Check `geometry:instance-pose`
for the rotation order. Provide a transform or deformation callback
capturing the displayed frame for different shaders.

Keep the previous valid model on a failed read. `model:problem-part` and
`model:problem-face` identify the failure in a `model:invalid-model`
condition. Preserve Studio's `sourceCorners` through topology edits.
`model:decode` accepts an explicit material function for new faces.
See `test/shared-models.lisp` for the fixture, weld and retained-frame check.
