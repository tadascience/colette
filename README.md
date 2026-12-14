# colette, by tada.science <img src="man/figures/logo.svg" align="right" height="139" alt="" />

**An AI-assisted editorial workspace.**

Keep a development journal, with help from an AI editor.

colette is an R package with a Shiny application for a journal kept as Markdown
files in a Git repository. It collects your GitHub activity, draws graphs of
it with [rhythm](https://tada.science/rhythm/), helps you write a page per day and a review per month, and publishes them.

Colette is also who helps you write: an AI technical editor who can interview you about
a day or a month and suggest a draft. You decide what goes in. Everything else works without AI.

**Status:** early. It is made for [tada.science's journal](https://github.com/tadascience/journal) first,
and meant to be useful for yours.

## Start

```r
pak::pak("tadascience/colette")

library(colette)
create_journal("~/journal", github = "ada", repos = c("ada/engine", "lab/*"), name = "Ada Lovelace")
run_app("~/journal")
```

Or from a terminal, after `colette::install_command()`:

```sh
colette ~/journal   # the first time
colette             # afterwards
```

`vignette("journal", package = "colette")` goes through a day, the settings, interviews, and
publishing.

## What to expect

- **One journal.** In one GitHub repository, with two kinds of pages: the day and the month.
- **About ten minutes a day.** Open it: what happened on GitHub is there. Answer three or four questions, edit the draft, publish.
- **Your files are the source of truth.** Markdown, CSV and PNG files in your repository, and no database.
- **Software does what software can.** Collecting, counting, drawing, checking and publishing use no AI.
- **AI suggests, you decide.** A draft is never saved for you. It is shown next to your text when there is one, and one that
  changes your own words is refused.
- **Publishing cannot lose your work.** A conflict or a network error leaves your text in its file or in a local commit.
- **What is private stays private.** GitHub says whether the journal's repository is public. If it is, only public repositories are
  read. Only those that you list are, in any case. Interviews are kept in a file on your computer.
- **A website, if you want one.** `add_website()` puts a public journal on GitHub Pages, with a search and an RSS feed.

## Develop

```r
devtools::test()
devtools::check()
```
