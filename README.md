# colette, by tada.science <img src="man/figures/logo.svg" align="right" height="139" alt="" />

**An AI-assisted editorial workspace.**

Keep a development journal, with help from an AI editor.

colette is an R package with a Shiny application for a journal kept as Markdown
files in a Git repository. It collects your public GitHub activity, draws graphs of
it, helps you write and preview a page per day, and publishes them.

Colette is also who helps you write: an AI technical editor who can interview you about
a day and suggest a summary. You decide what goes in. Everything else works without AI.

**Status:** early. It is made for [tada.science's journal](https://github.com/tadascience/journal) first,
and meant to be useful for yours.

## Start

```r
pak::pak("tadascience/colette")

library(colette)
create_journal("~/journal", github = "ada", repos = c("ada/engine", "lab/*"), name = "Ada Lovelace")
run_app("~/journal")
```

`vignette("journal", package = "colette")` goes through a day, the settings, interviews, and
publishing.

## What to expect

- **Your files are the source of truth.** Markdown, CSV and PNG files in your repository, and no database.
- **Software does what software can.** Collecting, counting, drawing, checking and publishing use no AI.
- **AI suggests, you decide.** A draft is shown next to your text and never saved for you. One that
  changes your own words is refused.
- **Publishing cannot lose your work.** A failed render, a conflict or a network error leaves your text in its
  file or in a local commit.
- **A website, if you want one.** `add_website()` puts a public journal on GitHub Pages, with a search and an RSS feed.
- **Private things stay out of the journal.** Interview records, transcripts and private settings are kept elsewhere.
  Only the repositories that you list are read, and only the public ones.
- **A private journal, if you want one.** It may read private repositories, and is pushed only to a repository that GitHub says is
  private. The application opens it next to the public one, and neither sees the other.
- **One interview, several journals.** Yours and your organisation's, public and private: Colette suggests what goes where, word for
  word, and you decide.

## The Python command line

Colette started as a Python command line. It is kept on the [`python`](https://github.com/tadascience/colette/tree/python) branch, with fixes only, until interviews
in R can do without a paid API. Running with a Codex subscription, reading René's log and opening
pull requests from Colette's own account are not in the R package. [The proposal](design/architecture.md) says
what changed and why.

## Develop

```r
devtools::test()
devtools::check()
```
