---
name: lge-2d
description: Draw 2D graphics in LGE, build sprite animations and tile maps, or batch many moving objects. Use for canvas coordinates, picking, animation timing and map collision. See lge-app for surrounding controls.
---

# Draw and interact in the same coordinates

## Choose the drawing path

- For a board, diagram or playable view among controls, start with
  `window`, `lisp-graphics/ui` and `lisp-graphics/canvas`. See
  `examples/snake/snake.lisp`. A surface takes a zero-argument drawing
  function. Keep state changes in actions or simulation steps.
- For many moving objects on the GPU, start with `2d` and inspect
  `./lge help render:sprites`. Give each layer a stable name and send
  an empty stream when a previously visible layer empties. Use
  `examples/flock/game.lisp` for a larger simulation.

## Establish the frame

Choose logical units once. This example draws a cell in a 16 by 12 board.

```lisp
(ui:surface (lambda () (canvas:box 2 3 1 1 #xffbe55))
            :id "board" :columns 16 :rows 12 :on-pointer :point)
```

Handle the message through `ui:handle-action`. Pointer coordinates arrive
in surface units. With the default fit, adding your own camera requires
undoing its offset and scale once. Test the four corners after resizing,
including the unused margins. Draw the background first and keep related
shapes under the same `canvas:with-transform`. Check `./lge help ui:surface`
before changing fit or sampling.

## Animate and map

1. In Studio's Art workspace use Sprites to check a silhouette at actual
   size beside the zoomed edit. Set a consistent pivot, inspect neighboring
   frames with Onion and watch the loop seam. Save the source as a named
   resource. For programmatic playback, `sprite:frame-at` takes ticks in
   sixtieths of a second. `canvas:sprite` accepts a clip name for a resource.
2. In Tile maps choose brushes, layers, solids and a spawn. Compare
   `sprite:map-path` in cells with `sprite:map-collision-p` in pixels.
   A four-way path for one cell can lead into a gap narrower than a body.
   Check exact tile edges, a blocked goal and the map boundary.
3. Studio's Play from here supplies `canvas:stage-origin` in map pixels.
   `canvas:stage` uses it by default. Keep sprites, hit tests and the map
   on the same camera. Repaint a wall during play, then undo and verify
   both drawing and collision update.

Capture a frame through `lge look` at the intended display scale. Verify
motion at a second frame rate, including stop and restart. Compare focused
and unfocused input if controls share the window.
