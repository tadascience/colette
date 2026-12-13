# Agent instructions for colette

`colette` is an R package: a Shiny application to keep a development journal, the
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

## Invariants

- Activity comes only from the repositories in `sources.repos`. There is no default of "everything". Only a journal with
  `visibility: private` reads private ones: any other keeps those that GitHub says are public, and an unknown visibility is an error.
- A journal that declares its `visibility` is pushed only when GitHub confirms it.
- Only a journal declared public gets a website, and its workflow does nothing in a private repository: GitHub Pages can be read by anybody.
- Nothing about a public journal uses anything from a private one, even when both are open: each server function is given one
  journal, and a private journal's interview records have their own directory in the memory. The one way out is a passage of an
  interview that the person chose for that journal.
- Only a private journal holds the interview of several. Colette suggests what goes where, and the person decides. A passage is
  verbatim, and never goes further than its mark: public answers to any journal, team ones to private journals only,
  those for the person themselves nowhere else, and off-record ones nowhere at all.
- Work is never lost. A page that changed on disk is not overwritten, typed text is kept as it is typed, and a
  publication that fails leaves a file or a local commit. Nothing is ever pushed by force.
- A draft is never written to the journal by itself, and cannot be used when it changes the author's own words
  or contains a quotation that nobody said.
- Nothing said off the record is written down, in a record, a passage or a draft. Besides the agreed summary, below, drafts are given only the interview
  passages whose mark allows it (public, or team in a private journal) or, when an interview serves several journals, those that the person chose for this one.
- Private settings, transcripts and records stay outside the journal. The memory is pushed only to a repository that
  GitHub confirms is private.
- What matches `privacy.forbidden` is not pushed: pages, earlier local commits and messages are checked.
- The hours of somebody's day are theirs to show. The graph of a day reaches the journal only when the author adds it to a
  page, and a draft is given no hours.
- A page says that a person edited it only when that person said so.
- Colette writes as "I" only in a journal with `editorial.voice: first`, and the status line still says who drafted the page. A paragraph
  is taken for Colette's only when it is, word for word, one that they drafted. Anything else in the first person is the author's.
- A model is called only when the user asks for it. The summary at the end of an interview, and the sorting that follows it, are part of the interview.
- The summary of an interview goes in its private record and, once agreed to, in the drafts of the day in the journal where the interview was
  held, whatever the marks of the answers it was made from. No other journal gets it. The person is told so before they agree. It is never quoted as their words, and is dropped when an answer that was on
  the record when it was made is taken off.
- The graph of a day in several journals is shown in the private journal that holds their interview, and never written to a file of any.
- The application listens on this computer only.

Changes to these invariants need a maintainer's review.
