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

**Status:** early. Only `colette investigate` exists. Interviews, daily
entries and retrospectives will be built on it.

## Setup

```sh
git clone https://github.com/tadascience/colette && cd colette
pixi install
ln -s "$PWD/bin/colette" ~/.local/bin/colette   # any directory on your PATH
```

Needs `gh`, logged in. Then write `~/.config/colette/colette.toml`
(or point `COLETTE_CONFIG` to one):

```toml
[assignment]
organisation = "tada.science"
persona = "tadascience/team"     # repository with the persona
persona_ref = "main"
persona_dir = "colette"          # her directory in it

[author]
github = "romainfrancois"        # whose activity is chronicled
timezone = "Europe/Paris"        # the calendar of the days

[sources]
# Required. Only these repositories are read: the logged-in gh account
# may see private ones. `owner/*` matches every repository of an owner.
repos = ["tadascience/*", "jupyter-xeus/xeus-r"]

[memory]
path = "~/work/editorial"        # the private editorial memory

[privacy]
forbidden = ['acme/private-repo\b']   # never in published material

[paths]
workspace = "~/.local/share/colette"
```

## Use

```sh
colette investigate                    # today, on the author's calendar
colette investigate --date 2026-12-10
```

`investigate` lists what the author opened, merged and closed, and
their commits, for one day, with links, as Markdown. It uses no model:
counting is mechanical, and interpretation is Colette's. An issue closure
counts only when the author closed it; closures by others are listed
apart. Days are the author's local calendar days, not UTC.

## Develop

```sh
pixi run test
```
