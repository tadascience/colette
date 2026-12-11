# Agent instructions for colette

`colette` is a command line for an AI technical editor and chronicler.
Who Colette is comes from a persona repository named in `colette.toml`;
this repository holds only the tool.

## Build and test

```sh
pixi run test
```

Run with English messages (`LANGUAGE=en`). Tests must not use the
network, the user's `gh` login, or the user's configuration: they use a
fake `gh` and the configuration in `tests/conftest.py`.

## Conventions

- Plain Python, standard library only. Readable over clever: the code
  is meant to be read by people learning Python.
- One module, one job (`src/colette/__init__.py` lists them). Docstrings
  say why, not only what.
- Nothing specific to one organisation in the code: names, accounts,
  repositories and paths come from `colette.toml`.
- Everything here is public.
- `shell.py` is a copy of the same module in `tadascience/rene`. The two
  tools share no code yet; extract it only when both have settled.

## Invariants

- Evidence comes only from the repositories listed in `[sources] repos`.
  The logged-in `gh` account may see private repositories, so there is
  no default of "everything", and private repositories are dropped even
  when a wildcard matches them.
- René's log (`rene log --json`, opt-in with `[sources] rene_log`) is read in
  `rene.py` only for the reviews René *published*, and only through
  structured fields (repository, number, method, who chose it, agents and
  models, URLs): never free text, never unpublished reviews or unposted
  suggestions, and never on a repository outside the sources or not public.
  Nothing else of René's is called. The private day note (`colette note`,
  `days/DATE-rene.md`) is the only place the rest of the log is read: written by
  code, into the memory only, never into evidence, a prompt or a journal.
- Mechanical work (searching, counting, rendering evidence) is done in
  code, not by a model. A model interprets the result.
- The tool reads GitHub and writes to it only through publication, below,
  and the memory push. Publication is a human's decision.
- Colette's own GitHub token is read only in `publish.py`, at publication,
  and reaches `gh` and `git` through their environment. It never reaches a
  model session, a file or a command line. `GhAs` runs `gh` for a short
  list of commands, and refuses the rest. The only place Colette pushes
  to, with that token, is their own fork of the journal. Publication stops unless the token's
  scopes are exactly `public_repo` and the account cannot push upstream.
- The editorial memory (interviews, themes) is private and lives outside
  this repository. Nothing from it is committed here. With `[memory] push`,
  a record is pushed to the memory repository's own `origin`, with the
  human's git credentials and never Colette's token, and only when GitHub
  confirms that repository is private; anything else is refused.

Changes to these invariants need a maintainer's review.
