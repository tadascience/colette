# Colette as an R package: assessment, architecture and plan

Status: proposal, 2026-12-12. Written before the code that follows it on
this branch. The decisions marked **(choice)** were made without review
and are the ones to look at first.

## What exists

| Piece | State | What happens to it |
| --- | --- | --- |
| Python CLI (`investigate`, `interview`, `daily`, `note`, `auth`) | Works, 107 tests | Replaced. Its rules are ported, see below |
| Journal layout: `YYYY/MM/YYYY-MM-DD.md`, `YYYY/MM/index.md`, `YYYY/` | Stable, documented in the journal's README | Adopted as the data model |
| `tools/plot-activity.R` in the journal | Works. Author, colours, workstreams and renamed repositories are hard-coded | Extracted into package functions. Those four become configuration |
| `github-events.csv`, `github-events-by-repo.csv` | Filled in by agents, by hand | Written by the package from collected activity |
| Persona (principles, methods, interview format) | Plain Markdown | Read from a directory named in the configuration. The package ships a short generic one |
| Editorial memory: `interviews/DATE-KIND.md` and `.public.json` | Private repository | Same files, same names |

Worth keeping from the Python code, because each rule was learned from use:

- activity comes only from listed repositories, and only public ones, even when
  a wildcard matches a private one;
- an issue closure counts only when the author closed it;
- days are the author's local calendar days;
- counts are computed, never asked of a model;
- an interview is owned by a file, not by a provider's conversation;
- an off-record answer never reaches the record, and only `public`
  passages reach a draft;
- first-person paragraphs are the author's words, and a check refuses a draft that
  changes them;
- quotations in a record are checked against the transcript.

## Architecture

Three layers. Each only knows the one below it.

```
Shiny app          run_app()
AI tasks           interviews, drafts           (optional: needs ellmer)
Deterministic core journal, entries, activity, graphs, checks, git
```

### Data model

The files are the source of truth; there is no database.

- **journal**: a directory with a `colette.yml`. `journal()` reads it.
- **entry**: one Markdown or Quarto file per day.
- **activity**: a data frame with one row per event (`day`, `time`, `repo`,
  `type`, `number`, `title`, `url`, `actor`). Counts, CSV files, scaffolds and
  model prompts all derive from it.
- **interview**: a JSON file with the turns, saved after each one. That is what
  makes it possible to resume.

### Where things are kept

| What | Where | Why |
| --- | --- | --- |
| Shared settings: author, calendar, sources, workstreams | `colette.yml`, in the journal | Versioned with it, public when it is |
| Private settings: memory, persona, AI provider, forbidden patterns | `tools::R_user_dir("colette", "config")` | A list of private names must not sit in a public repository |
| Unfinished work: transcripts, unsaved text, AI drafts, collected activity | `tools::R_user_dir("colette", "data")` | **(choice)** Outside every repository, so it cannot be committed by accident |

### AI

A provider is one function: `(system, prompt, type) -> list`. The package
supplies one that calls `ellmer::chat()` with the provider and model
named in the private configuration. Tests supply a fake.

Each task is split in two pure functions, one that builds the request and one that
applies the answer. The app can then run the call in between
asynchronously, and everything except the call is tested without a model.

Each interview turn is a new request with the whole transcript **(choice)**. It
costs more tokens than a continued chat, but a resumed interview, or one
continued with another provider, behaves exactly like a new one.

Nothing calls a model unless the user clicks a button that says so. The summary that ends an interview is part of it.

### A day, on one screen

Choosing a day is enough to see it: what is missing is collected from GitHub, which costs nothing and needs no decision. A day
that the files of the journal already passed is kept in the private data only **(choice)**, so that looking at the past does not change its
counts.

The *Day* tab shows one stage at a time, read from the interview (`interview_stage()`): the graph and a button, then one question,
then the summary to agree to, then where the passages go. The rest of the conversation and the graph open in a dialog.

The summary covers what was said for oneself as well as in public, so no other journal gets it. The draft of the journal where the interview was held starts
from it, once it is agreed to (Romain, 2026-12-13). Whether a public journal needs a summary of its own is left for later. It remembers
which answers were off the record when it was made, and is dropped when another one joins them.

### Editing and publishing

- **Saving** writes the file. If the file changed on disk since it was opened,
  saving refuses and says so.
- **Text in the editor** is copied to the private data directory as it is typed,
  so a crash loses nothing.
- **An AI draft** is never written to the journal. It is shown next to the
  current text with the result of the checks, and the user loads it into the editor
  or drops it.
- **Publishing** runs in this order: check, render (when the journal asks for
  it), commit only the named files, fetch, rebase, push. Each step can fail
  without losing anything: a failed render stops before the commit, a
  conflict aborts the rebase and keeps the local commit, and a failed
  push can be retried.
- **"Edited by"** stays a deliberate act: a checkbox when publishing, never
  implied by saving **(choice)**.

Git runs through the `git` command, not `gert` **(choice)**: it follows the user's own
credentials, signing and hooks.

### Package layout

```
R/config.R journal.R entry.R    configuration, files
R/github.R activity.R           collection, counts, CSV files
R/plot.R                        graphs
R/checks.R scaffold.R           checks, a first entry without AI
R/git.R publish.R render.R      publication
R/website.R                     the files that make a public journal a website
R/persona.R ai.R interview.R draft.R memory.R
R/summary.R                     what Colette understood, for the interviewee to agree to
R/app.R app-*.R                 the Shiny application
R/command.R                     the `colette` command, which opens it
inst/persona/                   the generic persona
inst/templates/                 what create_journal() and add_website() write
```

## What the new package does not do (yet)

- Use a Codex subscription. ellmer needs an API key or a local model.
- Read René's log, or write the private day note. That is specific to one
  organisation; it needs a general way to add sources of evidence.
- Open a pull request from Colette's own GitHub account. Publishing is direct, as the
  person who clicks.
- Themes, article ideas, interviews about a month or longer.

The Python tool that did them is no longer kept (2026-12-13).

## Plan

1. Package skeleton, configuration, journal and entries.
2. Activity: collection, counts, CSV files. Check: the counts for past days
   match the journal's.
3. Graphs. Check: the images match the journal's existing ones.
4. Checks, scaffold, git and publication. Check: conflicts and failures,
   against local repositories.
5. AI: provider, interviews, drafts. Check: fakes only.
6. The application. Check: in a real browser.
7. `create_journal()` and a vignette for people outside tada.science.
8. Remove the Python code.

## Invariants that change

`AGENTS.md` lists invariants that need a maintainer's review. This branch
changes these:

| Before | After |
| --- | --- |
| Standard-library Python, no dependencies | R package |
| Writes to GitHub only through a pull request | Pushes to the journal's branch when the user publishes |
| Colette's own token, read at publication | No token of Colette's. The user's git credentials |
| René's log, published reviews only | Not read at all |

The others are kept: listed and public sources only, mechanical work in
code, off-record answers withheld, and a private memory that is pushed only to a
repository confirmed private.
