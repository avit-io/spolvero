# Spolvero

A page as a value in a buffer of Emacs, and the least edit that shows it: Emacs Lisp on top of
Sinopia. What it is, with its laws and its limits: `docs/design.org`.

Before changing anything read `.agents/skills/law-first/SKILL.md`, whole: the order of a change.
The words are those of `docs/design.org`.

If nothing has to behave in a new way, `.agents/skills/refactoring/SKILL.md`: in its place.

Nothing in `lisp/` touches a buffer: what changes one is `sinopia-edit-apply`. The code keeps to
the subset of Sinopia's `tools/good-parts.el`, and a test checks it.

Tests: `make test`. Compilation, without warnings: `make compile`. Both want a clone of Sinopia
beside this one, or `SINOPIA=…`.

The skills named in `.agents/external-skills` come from other repositories: do not edit them here.
