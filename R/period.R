# A period names a page of the journal: a day "2026-12-11", a month "2026-12"
# or a year "2026".

parse_period <- function(period) {
  period <- if (inherits(period, "Date")) format(period, "%Y-%m-%d") else as.character(period)
  bad <- function() {
    cli::cli_abort(c(
      "{.val {period}} is not a period.",
      i = "Use a day {.val 2026-12-11}, a month {.val 2026-12} or a year {.val 2026}."
    ), call = NULL)
  }
  if (length(period) != 1L || is.na(period)) bad()
  year <- substr(period, 1, 4)
  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", period)) {
    first <- as.Date(period, format = "%Y-%m-%d")
    if (is.na(first)) bad()
    kind <- "day"
    last <- first
  } else if (grepl("^[0-9]{4}-(0[1-9]|1[0-2])$", period)) {
    kind <- "month"
    first <- as.Date(paste0(period, "-01"))
    last <- seq(first, by = "month", length.out = 2L)[2] - 1
  } else if (grepl("^[0-9]{4}$", period)) {
    kind <- "year"
    first <- as.Date(paste0(year, "-01-01"))
    last <- as.Date(paste0(year, "-12-31"))
  } else {
    bad()
  }
  list(id = period, kind = kind, year = year, first = first, last = last)
}

month_of <- function(date) format(as.Date(date), "%Y-%m")

# Month names come from `month.name`, not from the locale: the journal's titles are in English.
period_title <- function(period) {
  p <- parse_period(period)
  month <- month.name[as.integer(format(p$first, "%m"))]
  switch(p$kind,
    day = paste(as.integer(format(p$first, "%d")), month, p$year),
    month = paste(month, p$year),
    year = p$year
  )
}

# The period of the same kind before or after.
step_period <- function(period, by) {
  p <- parse_period(period)
  first <- seq(p$first, by = paste(by, p$kind), length.out = 2L)[2]
  period_at(first, p$kind)
}

# The period of some kind that a date is in.
period_at <- function(date, kind) {
  switch(kind, day = format(as.Date(date)), month = month_of(date), year = format(as.Date(date), "%Y"))
}

period_folder <- function(period) {
  p <- parse_period(period)
  switch(p$kind,
    day = file.path(p$year, format(p$first, "%m")),
    month = file.path(p$year, format(p$first, "%m")),
    year = p$year
  )
}
