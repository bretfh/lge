---
name: lge-motion
description: Author, bind and inspect LGE character animation in Studio or Lisp. Use for skeletons, skinning, clip transitions, additive poses, inverse kinematics, planted feet and held props.
---

# Keep animation attached to the world

## Establish the rig

Use `./lge help scene:load-rig scene:rig-info`. The scene loader accepts
an LGE rig or an indexed GLB with one skin and animation. Keep the returned
kind and look up joint and clip names on that revision. Re-resolve indices
after reimporting. Check the root, scale, rest pose and joint axes before
tuning a clip.

For authored edits use Studio's Scene and Takes tools. Fit the skeleton,
check each parent's motion and inspect joint influences before painting
weights. Save and reopen the rig. Key a joint on the chosen clip and scrub
both sides of the key. Test the extremes of the bend in silhouette.

## Compose a runtime pose

For custom characters, `lisp-graphics/render` supplies the
`lisp-graphics/gl/motion` package. Inspect `./lge help gl/motion:`
and use `test/motion.lisp` for a minimal joint chain.

1. Allocate pose and velocity buffers per moving figure. Sample the local
   pose at the displayed time in seconds. Match travel per stride to the
   ground speed. Keep gameplay contacts on the simulation clock.
2. Call `gl/motion:transition` once with the incoming pose and velocity
   at a clip change. Call `gl/motion:inertialize` on each frame. Its
   return buffer is borrowed. Copy it before retaining or editing it.
3. For an action while walking, use `gl/motion:joint-mask` and
   `gl/motion:blend-masked` above the spine. For a flinch or breathing,
   compute the additive delta against the intended reference pose.
4. Solve contacts after blending. `gl/motion:world-joint` reports a
   position in the figure's space. Keep planted targets fixed in world
   space and transform them back for `gl/motion:two-bone`. Give the
   knee or elbow a stable bend direction. Use `gl/motion:socket` to
   attach a prop and `gl/motion:reach` for the other hand.
5. Build `gl/motion:pose-palette` from the final pose. A recorded frame
   needs the palette and transforms from that frame for later inspection.

## Check a failure in motion

Pause just before contact. Pin the hand to the prop in Takes, move the
prop, and inspect the ghost and motion path. Check the same passage
after changing the clip and compare the frames before, at and after
contact. Look for foot drift, elbow flips, sliding grips, loop pops and
clipping from the gameplay camera. Test a replay from the earlier approach
so stateful springs and locks have the same history.
