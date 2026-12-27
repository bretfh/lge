---
name: lge-3d
description: Make a 3D scene, level or game in LGE that looks finished - scale, shapes, ground, color, light, camera, and how to judge a picture of it. Use whenever a project made with LGE shows a 3D world, before placing the first object.
---

# A 3D scene that looks finished

Read the `lge` skill for the commands. Here the work is the picture, so its
"keep it small" is about code, not about what is in the scene.

Run `./lge look examples/courtyard shot:/tmp/courtyard.png` and open the picture.
That is the standard. `examples/courtyard/project.json` holds all of it, in
kinds and shapes that Studio can edit. LGE and Studio are enough: do not reach
for Blender. Characters from pictures come from 3dpipeline, which has its own skill.

## What the engine gives you

- Everything in a scene gets one sun, sky light and soft shadows. Declare nothing.
- A `Sky` node fills the background. Give it `fog` 0 and `ambient` 1 for a clear
  day. Without a Sky the background is nearly black.
- `:camera :fit` frames everything. A `Camera` node takes over in a larger world.
- The grid shows only while editing. A scene without a floor floats in nothing.

## Build it in this order

1. **Scale.** One unit is one meter. The Player is 1.2 high and a Gate 2.5.
2. **Ground.** A base larger than the play area, then a second material on it,
   such as paving or a path. Break up any flat area wider than about 3 units.
3. **Big shapes.** Walls, gates, trees. They should read as outlines alone.
4. **One focal object** with detail, such as a well. Keep it off the play route
   and out of the camera's line to anything the player must see.
5. **Small things in groups** where they would gather: barrels by a wall, grass
   at edges, flowers in a bed. Even spacing looks like a mistake.

## Shapes

Boxes are for things that are boxes. Round and tapered things are `Mesh` nodes
whose asset comes from a recipe:

```lisp
(asdf:load-system :lisp-graphics/studio)
(defvar *shapes* (lisp-graphics/provider:connect :shapes))
(lisp-graphics/provider:perform *shapes* "shape/prism"
  '(:radius .62 :top .3 :height .95 :sides 9) nil)
```

| Recipe | Takes | Good for |
| --- | --- | --- |
| `shape/prism` | radius, top, height, sides | Trunks, cones, roofs (4 sides), barrels, grass (3 sides) |
| `shape/ball` | radius, sides, rings | Rocks (6 by 4), leaves, blooms |
| `shape/box` | width, height, depth | A block to edit further in Studio |

Put the result under `asset` in the node. A cypress is four prisms, each
narrower and turned a little. A barrel is two prisms, two hoops and a lid.

Make each thing its own scene and place it with `Instance` nodes. Vary `yaw`,
`colour` and position on every copy, and `scale` where the root is a Mesh.
A Group has no `scale`.

## Color

Pick five or six colors before you start: ground, stone, wood, plants, and one
or two bright ones kept for what the player uses. Vary each copy's brightness by
5 to 15 percent. Avoid pure black, white and full saturation.

## Camera and movement

Do not write a camera. `src/camera/rig.lisp` has one rig for first person, third
person orbit, over the shoulder and chase. It already does smooth zoom, walls
pulling the camera in, and swinging back behind a walking body. Read the top of
that file, then set its numbers.

Do not cut from one clip to another. `src/gl/motion.lisp` has the parts:

| Need | Call |
| --- | --- |
| Change clips without a pop | `transition`, then `inertialize` every frame |
| Attack or cast while the legs run | `joint-mask`, `blend-masked` |
| Lean, breathe, flinch on top of a clip | `additive-delta`, `apply-additive` |
| Feet that do not slide | `foot-lock`, `two-bone` |
| Hands on a weapon | `socket`, `reach` |
| Recoil and sway | `spring` |

Sample the pose at the time of the drawn frame, not of the simulation step. If the
rules run 30 times a second, blend between the last two states when drawing.
Match the walk's playback speed to the ground speed.

## Look, then fix

Take a picture after every stage, not only at the end. Look for:

- Anything that is still a plain box, a bare plane or an exact repeat
- Large empty areas, or a subject that is small in the frame
- Things that float, sink, poke through a roof or hang over an edge
- Two flat surfaces at one height, which flicker. Keep them .01 apart
- Something the player needs hidden behind something else
- Colors so close that shapes merge

Name the three worst faults, fix them and look again. Three rounds is usual.
Compare with the courtyard's picture and say honestly which looks better.

Then play it: press the keys with `lge look` and check that nothing solid
blocks the route.
