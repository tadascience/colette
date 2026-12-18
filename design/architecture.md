# How colette is made

One journal, two kinds of pages, the day and the month, and as little else as possible.

## Layers

Each only knows the ones below it.

```
Shiny app           run_app()
AI tasks            interviews, drafts           (optional)
Deterministic core  journal, pages, activity, graphs, checks, Git
```

## Data

The files are the source of truth; there is no database.

- **journal**: a directory with a `colette.yml`. `journal()` reads it.
- **page**: one Markdown or Quarto file per day, `YYYY/MM/YYYY-MM-DD.md`, and one per month, `YYYY/MM/index.md`.
- **activity**: a data frame with one row per event (`day`, `time`, `repo`, `type`, `number`, `title`, `url`, `actor`). Counts, CSV files, graphs, first versions of
  pages and prompts all derive from it.
- **interview**: a JSON file with the turns, saved after each one. That is what makes it possible to resume.

| What | Where | Why |
| --- | --- | --- |
| Settings of the journal: author, calendar, repositories, workstreams | `colette.yml`, in the journal | Versioned with it, public when it is |
| Private settings: persona, AI model, forbidden patterns | `tools::R_user_dir("colette", "config")` | A list of private names must not sit in a public repository |
| Interviews, unsaved text, collected activity, what GitHub last said of the repository | `tools::R_user_dir("colette", "data")` | Outside every repository, so it cannot be committed by accident |

## Public or private

`R/visibility.R` asks GitHub about the repository of the journal, at every place it is fetched from or pushed to. Public as soon as one is. The answer decides:

- **what is collected**, in `collect_activity()` and before anything is made from it. A repository that is private is dropped there when the journal is not, so no graph,
  question, draft or count can know of it. Not on GitHub is the same as public. No answer is an error, and nothing is collected;
- **whether to push**, in `publish_journal()`, asked again each time. Without an answer, the commit stays on the computer.

What GitHub said last is kept, for one reason: to notice a private journal that became public. The collected activity is then deleted, and nothing is pushed or given to a model until the author
calls `accept_public()`. Accepting covers what the files of the journal hold, counts of private repositories included.
What is collected for a private journal is also kept apart from the rest, so that a journal that lost its repository, and is treated as public, does not see it. The history is already visible on GitHub by then: colette says so, and cannot do more.

## AI

A provider is one function: `(system, prompt, fields) -> list`. `R/ai.R` makes one with ellmer, `R/ai-tools.R` with Claude Code or Codex. Tests supply a fake.

Each task is split in two: a function that builds the request, and one that applies the reply. The application runs the call in between without blocking, and
everything except the call is tested without a model. Each turn of an interview is a new request with the whole transcript: it costs more than a continued chat, but an interview that is
resumed, or continued with another provider, behaves like a new one.

The model writes one thing: the summary of a day, or the opening of a month. The rest of the page is made by software, so that counts, links and lists cannot be wrong.

A journal whose website shows ads names their list as `ads.file` in `colette.yml`. The model then also names the ad that fits the page, from that list. The choice is
written under `pages` in the same file when the page is saved, and only that line changes: the pages hold no ads, and a draft that is not kept chooses nothing.

An interview has three questions, or four when the model says that one more is needed. The limit is in code.

## The application

One page at a time, and two steps: the overview, with the day on the left and the interview about it on the right, then writing. The state of a page is read
from its files: an unfinished interview opens on its question, a page with a text opens in the editor, any other on the overview.

- **Text in the editor** is copied to the private data as it is typed, so a crash loses nothing.
- **Saving** refuses when the file changed on disk since it was opened, and shows the difference.
- **A draft** goes in the editor when it replaces nothing. Otherwise it is shown as a difference, for the author to take or leave. It is never saved by itself.
- **Publishing** checks, draws the graphs again, commits, fetches, rebases and pushes. Each step can fail without losing anything: a
  conflict aborts the rebase and keeps the local commit, and a failed push can be retried.
- **"Edited by"** is a deliberate act: a checkbox when publishing, never implied by saving.

Git runs through the `git` command: it follows the user's own credentials, signing and hooks.

## Files

```
R/config.R journal.R period.R     settings, pages
R/visibility.R                    public or private
R/github.R activity.R             collection, counts, CSV files
R/plot.R                          graphs, drawn with rhythm
R/checks.R scaffold.R month.R     checks, and first versions of pages, without AI
R/git.R publish.R website.R       publication
R/persona.R ai.R ai-tools.R       the persona and the models
R/interview.R draft.R             the two AI tasks
R/app.R app-ui.R setup-ai.R       the application
R/preview.R                       a page as HTML
R/command.R create.R              the `colette` command, a new journal
```

## What was removed, and why

Until 13 December 2026, colette opened several journals at once, gave each answer a mark (public, team, me, off the record), sent passages from one journal to the others, kept records of the interviews in
a private repository, wrote yearly overviews, and had a tour. It was more to explain than to use. One journal
needs none of it. The Git history has the code.

- **Marks.** Each answer needed a decision, when the author reads the draft before it is saved anyway.
- **Yearly pages.** Those that exist are kept. The yearly CSV files are too: they are data, and the website and other tools may read them.
- **Rendering with Quarto before publishing.** GitHub does it for the website, and the application has its preview.
- **Graphs of a day in a page.** They show somebody's hours. They stay in the application.

## Known limits

Both need something to change at the very moment colette works, and fixing them needs locks and more code than they are worth (Romain, 2026-12-13).

- **Two colettes on a journal that becomes public.** One may finish writing what it collected while the journal was private just after the author accepted, in the other, that it is
  public. The counts per repository may then name a private one.
- **A remote that changes during a publication.** The visibility is asked of the repository that the remote names, and Git reads the remote again to push.

## What is still complex, and why

- **Protected words** (`R/checks.R`). A journal in the first person has paragraphs by its author and by Colette that look alike. Telling them apart needs a record of what was drafted.
- **Two files of settings.** One is public.
- **Visibility.** Four states rather than two: not knowing is not the same as public.
- **Programs as models** (`R/ai-tools.R`). Claude Code and Codex must be kept from using tools and the person's own instructions.
