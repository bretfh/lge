# LGE

Lisp Graphics Environment is a Common Lisp library for interactive programs.
Studio is the IDE, built with LGE. A person, a REPL and an agent can work
on the same ordinary ASDF project.

## Choose a workflow

Read the relevant skill before writing code. Start with [lge](.agents/skills/lge/SKILL.md)
for setup, templates, public API discovery and the first offscreen run.
For a narrower task, go directly to its skill.

| I want to | Skill |
| --- | --- |
| Make a window, tool, menu or custom control | [lge-app](.agents/skills/lge-app/SKILL.md) |
| Draw on a canvas, animate sprites or edit a tile map | [lge-2d](.agents/skills/lge-2d/SKILL.md) |
| Build and light a 3D world, frame it or inspect a render | [lge-3d](.agents/skills/lge-3d/SKILL.md) |
| Work with rigs, poses, animation and layered motion | [lge-motion](.agents/skills/lge-motion/SKILL.md) |
| Implement game rules, simulation, player input or saves | [lge-game](.agents/skills/lge-game/SKILL.md) |
| Add sound, music, a score or a mixer | [lge-audio](.agents/skills/lge-audio/SKILL.md) |
| Register, generate, reload or package resources | [lge-assets](.agents/skills/lge-assets/SKILL.md) |
| Use Studio, make a reversible edit or handle a handoff | [lge-studio](.agents/skills/lge-studio/SKILL.md) |
| Add a panel, control, node kind, operation or template | [lge-extend](.agents/skills/lge-extend/SKILL.md) |
| Reproduce, inspect, profile or replay a failure | [lge-debug](.agents/skills/lge-debug/SKILL.md) |
| Build, verify or release a project | [lge-deploy](.agents/skills/lge-deploy/SKILL.md) |
| Change LGE or Studio itself, its tests or its packaging | [lge-engine](.agents/skills/lge-engine/SKILL.md) |

## Working agreement

- Keep user projects outside this checkout. Use the project's own ASDF
  dependencies, source files and tests. Never patch the engine for one game.
- From the engine root, use `./lge help` for commands, `./lge help camera`
  for a topic, `./lge help ui:` for exports and `./lge help ui:table` for
  the current signature. Use public help to find calls. Never guess a name.
- Re-read changed files before editing when Studio or another worker is
  active. Preserve unrelated edits. Use offscreen checks for unattended work
  and open visible windows when requested.
- Report what changed, the commands that exercised it, and what remains
  unverified. Include a way to start the result from a fresh process.
