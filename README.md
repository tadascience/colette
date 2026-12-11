# colette

A command line for an AI technical editor and chronicler.

Colette is a persona: a name, principles, methods and an interview
format, kept in a public repository, for the profession of turning
ongoing work into lasting knowledge. `colette` is the tool that
exercises that profession for one *assignment*: an organisation or
project, its sources, its editorial conventions and its confidentiality
rules, all in `colette.toml`.

The first Colette is tada.science's AI team member, whose persona lives
in [`tadascience/team`](https://github.com/tadascience/team/tree/main/colette).
Another organisation, open-source project or individual contributor
runs its own assignment with the same persona or a fork of it.

**Status:** early. `colette investigate` and `colette interview` exist.
Daily journal entries and retrospectives will be built on them.

## Setup

```sh
git clone https://github.com/tadascience/colette && cd colette
pixi install
ln -s "$PWD/bin/colette" ~/.local/bin/colette   # any directory on your PATH
```

Needs `gh`, logged in, and `codex`, logged in (Colette runs on your Codex
subscription). Then write `~/.config/colette/colette.toml`
(or point `COLETTE_CONFIG` to one):

```toml
[assignment]
organisation = "tada.science"
persona = "tadascience/team"     # repository with the persona
persona_ref = "main"
persona_dir = "colette"          # her directory in it

[author]
github = "romainfrancois"        # whose activity is chronicled
name = "Romain François"         # how they are named in interviews (default: the login)
timezone = "Europe/Paris"        # the calendar of the days

[sources]
# Required. Only these repositories are read: the logged-in gh account
# may see private ones. `owner/*` matches every repository of an owner.
repos = ["tadascience/*", "jupyter-xeus/xeus-r"]

[journal]
path = "~/work/journal"          # a checkout of the journal, read for context

[memory]
path = "~/work/editorial"        # the private editorial memory

[privacy]
forbidden = ['acme/private-repo\b']   # never in published material

[paths]
workspace = "~/.local/share/colette"     # runs and mirrors
codex_home = "~/.config/colette/codex"  # her own Codex home
```

## Use

```sh
colette investigate                    # today, on the author's calendar
colette investigate --date 2026-12-10
```

### Interview

```sh
colette interview                       # a daily interview about today
colette interview --date 2026-12-10 --kind retrospective --focus "the two splits"
colette interview --dry-run             # show the record, do not save it
```

Colette gathers the evidence, reads the previous interviews and recent
journal entries, then talks with you in the terminal, one question at a
time. Each of her turns is a fresh model session given the persona, the
briefing and the transcript so far, so the conversation lives in files, not
in a provider's memory. Start an answer with `/public`, `/internal` or
`/off` to mark it (unmarked is internal), and type `/end` to stop.

An **off-record** answer is withheld before the record is written: the
record only says an answer was given off the record. The raw transcript
stays in the run directory (`workspace/runs/`), outside any repository.
What you say still reaches the model provider during the session.

The record is saved in `[memory] path` as `interviews/DATE-KIND.md`, never
overwriting one, and never committed: read it, correct it, then commit it.
The tool warns when a quotation in the record is not verbatim in the
transcript.

### Investigate

`investigate` lists what the author opened, merged and closed, and
their commits, for one day, with links, as Markdown. It uses no model:
counting is mechanical, and interpretation is Colette's. An issue closure
counts only when the author closed it; closures by others are listed
apart. Days are the author's local calendar days, not UTC.

## Develop

```sh
pixi run test
```
