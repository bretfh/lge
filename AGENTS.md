# LGE

LGE (Lisp Graphics Environment) is two things in one repository.

- **The engine**: Common Lisp calls for making windows, controls, 2D and 3D
  games, sound and assets. One application runs in an SDL window, in a browser
  or headlessly from the same source.
- **Studio**: an IDE for any Common Lisp system, in the spirit of Turbo Pascal
  or CLOG Builder. It designs windows, edits Lisp and art, runs, tests and
  exports. Studio is itself an ordinary LGE application.

A project is an ordinary ASDF system in its own folder. It is never inside the
engine and the engine is never edited to suit it.

Read the skill for what you are doing before you write code.

| You want to | Skill |
| --- | --- |
| Know what LGE is, start a project, run it, look at it, build it | [lge](.agents/skills/lge/SKILL.md) |
| Write a window, a tool or a 2D game | [lge-app](.agents/skills/lge-app/SKILL.md) |
| Make a 3D scene, level or game that looks finished | [lge-3d](.agents/skills/lge-3d/SKILL.md) |
| Use Studio, or change a project through it | [lge-studio](.agents/skills/lge-studio/SKILL.md) |
| Change the engine or Studio itself | [lge-engine](.agents/skills/lge-engine/SKILL.md) |

Never guess a call, and do not read the source to find one. `./lge help camera`
searches the whole engine by word. `./lge help ui:table` prints what it takes and does, and
`./lge help ui:` lists a package. `./lge help` lists every command.
