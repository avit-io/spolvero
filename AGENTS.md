# Spolvero

The Elm architecture in a buffer of Emacs: an application as a value, its page as a value, and
the least edit that shows it. Emacs Lisp on top of Sinopia. What it is, with its laws and its
limits: `docs/design.org`.

Before changing anything read `.agents/skills/law-first/SKILL.md`, whole: the order of a change.
The words are those of `docs/design.org`.

If nothing has to behave in a new way, `.agents/skills/refactoring/SKILL.md`: in its place.

One file touches Emacs, `lisp/spolvero-shell.el`; the others are functions on values, and what
decides goes there, where a law can say it. The text of a buffer changes in one place,
`sinopia-edit-apply`. The code keeps to the subset of `.agents/skills/good-parts/SKILL.md`: read it
before writing any. Functions, and no macros; a test checks it.

Tests: `make test`. Compilation, without warnings: `make compile`. Both want a clone of Sinopia
beside this one, or `SINOPIA=…`.

The book is `libro/`, and its site is built from it. The answers under its examples are not
typed: after a change that moves one, `make libro` writes them again, and a test says if they
are stale.

The skills named in `.agents/external-skills` come from other repositories: do not edit them here.
