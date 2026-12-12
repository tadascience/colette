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

**Status:** early. `colette investigate`, `colette interview` and
`colette daily` exist. Retrospectives, pitches and articles will be built on them.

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
rene_log = true                  # optional: add the reviews René published, and which agents and
                                 # models did them (from `rene log --json`; default false).
                                 # Only published reviews, public repositories, structured fields.

[journal]
path = "~/work/journal"          # a checkout of the journal, read for context
repo = "tadascience/journal"     # its repository on GitHub
pull_request = true              # may Colette open a pull request with a drafted entry?
                                 # false (default): she only shows the draft

[memory]
path = "~/work/editorial"        # the private editorial memory
commit = true                    # commit each new interview record there (default: false).
push = true                      # and push it, but only if origin is a private repository (default: false)

[interview]
default_mark = "public"          # what an unmarked answer is: "internal" (default) or "public".
                                 # /internal and /off still opt out.
after = "daily"                  # once the record is saved: "" (nothing, default) or "daily",
                                 # which then drafts the day's journal entry (needs [journal] path)

[publication]                     # optional: see "Publishing as Colette"
account = "colette-tada"
keychain_service = "tada.colette.github-token"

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

### Progress

Slow steps show that something is happening. On a terminal, a status line
updated in place gives the step, the seconds elapsed and what it is doing now
(which GitHub search, which persona file, which command a model session runs);
when it ends it prints `step: done (12.3s)`. When the output is a pipe or a
log, each step prints two plain lines. A model session prints nothing while
it generates its answer, so there the line is a clock: a long journal prompt
takes one to three minutes.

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
`/off` to mark it (unmarked: `[interview] default_mark`, internal unless the
assignment says otherwise), and type `/end` to stop.

The raw transcript is saved in the run directory after every message, so an
interruption loses nothing you have sent. If the provider reports a problem
(a rate limit, a lost connection), the status line shows it. A turn that
fails, or takes more than two minutes, can be tried again.

An **off-record** answer is withheld before the record is written: the
record only says an answer was given off the record. The raw transcript
stays in the run directory (`workspace/runs/`), outside any repository.
What you say still reaches the model provider during the session.

The record is saved in `[memory] path` as `interviews/DATE-KIND.md`, never
overwriting one. By default it is not committed: read it, correct it, then
commit it. With `[memory] commit = true` it is committed (only the record and
its sidecar, with your git identity). With `push = true` it is pushed too, to
the memory's own `origin` and only after GitHub confirms that repository is
private). With `[interview] after =
"daily"` the journal entry is then drafted, as `colette daily` does. `--no-after`
turns both off for one run.
The tool warns when a quotation in the record is not verbatim in the
transcript.

### René's runs: the private day note

```sh
colette note --date 2026-12-11 --dry-run   # show the note
colette note --date 2026-12-11             # save it in the memory (and commit it, as [memory] says)
```

With `[sources] rene_log = true`, Colette writes `days/DATE-rene.md` in the
private memory: everything René's log says about the day, including what he
did not publish (reviews, assessments made before running code, suggestions
not posted) and the text of his runs. It is written by code, not by a model,
and only into the memory; the public evidence and the journal never see it.
`colette interview` writes it too, so it is committed with the record.

### Daily journal entry

```sh
colette daily --dry-run                 # draft today's entry and show it
colette daily --date 2026-12-10         # a past day; adds to an existing entry
```

Colette drafts the day's entry from the public evidence and from the
interview passages marked `public`, following the journal's own
`AGENTS.md` and `README.md`. Nothing else reaches the journal: not
`internal` passages, not off-record ones, not private repositories.

Colette writes the day's `## summary`. She may revise and reorganise an
existing entry, but every paragraph the author wrote **in the first person**
stays verbatim: it is their own words. At the end of an interview she asks
whether they want to add something to the entry; it goes in, in their words,
only if they started it with `/public`. Counts come from the evidence's
per-repository table, not from the model.

A mechanical check refuses a draft that does not end with a status line,
has no title in the journal's form, leaves a reference unlinked, marks a page
as edited by a person who did not say so, changes or removes a first-person
paragraph of the existing page, or drops an earlier credit from its status
line.

**Whether Colette opens a pull request is the assignment's decision**
(`[journal] pull_request`, default `false`). When it is `true`, she commits
on a branch in a throwaway worktree, with the journal checkout's Git
identity as author and the provider's `Co-authored-by` trailer, pushes it
and opens the pull request. She never merges. The `public` passages are
kept next to each interview record, in `interviews/DATE-KIND.public.json`,
built from the marks typed during the interview; edit that file to clear or
withdraw a passage.

### Publishing as Colette

By default a pull request goes out under the identity of the journal checkout (you).
With `[publication] account`, Colette opens it from **their own GitHub account**, through a fork:

```sh
security add-generic-password -a colette-tada -s tada.colette.github-token -w   # once; paste the token
colette auth                                                                     # checks, publishes nothing
```

The token is a classic token with the `public_repo` scope **only**. The account
has no write access to the organisation's repositories, so GitHub refuses any
push there; the branch goes to `colette-tada/journal` (created on first use) and
the pull request is opened from it. `colette auth`, and every publication,
refuse to go on unless the token belongs to the account, has exactly that
scope, and the account cannot push to the journal. The token is read only at
publication (`COLETTE_GH_TOKEN` overrides the Keychain), reaches `gh` and
`git` through their environment, and `gh` is run only for the few commands the
tool needs: anything else is refused. It never reaches a model session. The
commit's author stays the human, with the provider's `Co-authored-by` trailer.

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
