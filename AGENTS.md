# Agent instructions for colette

`colette` is an R package: a Shiny application to keep one development journal, the
functions behind it, and an AI editor, Colette, who interviews and drafts. The persona
comes from a directory named in the configuration, or from the generic one in
`inst/persona/`. `design/architecture.md` explains the structure.

## Build and test

```sh
LANGUAGE=en Rscript -e 'devtools::document(); devtools::test()'
LANGUAGE=en Rscript -e 'devtools::check()'
```

Tests must not use the network, the user's GitHub login, the user's configuration or a
real model: `tests/testthat/helper.R` has a temporary journal, a local Git
remote and a fake GitHub, and `custom_ai()` makes a fake model. The test in a browser needs Chrome, and
`NOT_CRAN=true` outside devtools.

## Conventions

- Deterministic work is done in code, not by a model: collecting, counting, drawing, checking, Git.
- The application only calls the package's functions. What it does can be done from a script.
- An AI task is a function that builds a request and one that applies the reply. Only `R/ai.R` calls a model, and `R/ai-tools.R` the programs that do.
  Those programs answer without tools, files or the person's own instructions, and colette never reads or copies their login.
- Nothing specific to one organisation in the code: names, repositories, colours and paths come from the
  configuration.
- Comments say why, not only what. Non-ASCII characters in R code are written as `\u` escapes.
- Everything here is public.

## Scope

One journal, in one GitHub repository. Two kinds of pages: the day and the month. A feature must be worth what it costs to explain and to keep: prefer removing.
Not wanted: several journals, yearly or quarterly reviews, a hosted version, team features, a general framework.

## Invariants

- Activity comes only from the repositories in `sources.repos`. There is no default of "everything".
- GitHub says whether the journal is public, never a setting. Only a private journal reads private repositories, and they are left out when the activity is
  collected, before anything is made from it. A journal that is not on GitHub is treated as public. When GitHub does not answer, nothing is collected.
- A journal is pushed only when GitHub says what it is, asked at each push. It is asked before each model request too. One that was private and is now public is not pushed, nor
  given to a model, until its author accepts it, and the activity collected before is deleted.
- A journal is fetched from and pushed to one repository. Anything else is refused.
- Only a public journal gets a website, and its workflow does nothing in a private repository: GitHub Pages can be read by anybody.
- Work is never lost. A page that changed on disk is not overwritten, typed text is kept as it is typed, and a
  publication that fails leaves a file or a local commit. Nothing is ever pushed by force.
- A draft is never written to the journal by itself, never replaces a text without being asked, and cannot be used when it changes the author's own words
  or contains a quotation that nobody said.
- An interview stays in a file on this computer, outside the journal. It is sent to the model that the person chose, and nowhere else.
- What was said later is never told as known at the time.
- What matches `privacy.forbidden` is not pushed: pages, earlier local commits and messages are checked.
- The hours of somebody's day are theirs. The graph of a day stays in the application unless the journal's `graphs.days` says otherwise,
  which is never the default, and a model is given no hours.
- A page says that a person edited it only when that person said so.
- Colette writes as "I" only in a journal with `editorial.voice: first`, and the status line still says who drafted the page. A paragraph
  is taken for Colette's only when it is, word for word, one that they drafted. Anything else in the first person is the author's.
- A model is called only when the user asks for it. The draft that follows an interview is part of it.
- The application listens on this computer only.

Changes to the scope and to these invariants need a maintainer's review.
