## OVER TIME ----
## Analyses along the Time role: the period axis they share, and the
## Vocabulary, Sentiment and Keyness views built on it.

## Time values ----

## Date formats tried on a text column, day-first before month-first so that
## an ambiguous "05/01/2020" reads as 5 January.
timeDateFormats <- c(
  "%Y-%m-%d", "%Y/%m/%d", "%d/%m/%Y", "%m/%d/%Y", "%d-%m-%Y", "%d.%m.%Y",
  "%Y-%m-%d %H:%M:%S", "%Y-%m-%dT%H:%M:%S", "%Y-%m-%d %H:%M", "%d/%m/%Y %H:%M"
)

## Read a column as time: a Date/POSIXct or a number as it is; a text column
## as numbers when every value is one (a year imported from Excel, where every
## column is text), else as dates when one format reads at least `min_share` of
## the distinct values. NULL when the column cannot be ordered in time.
timeValues <- function(x, min_share = 0.95) {
  if (inherits(x, c("Date", "POSIXct", "POSIXlt")) || is.numeric(x)) {
    return(x)
  }
  if (is.factor(x)) {
    x <- as.character(x)
  }
  if (!is.character(x)) {
    return(NULL)
  }
  v <- trimws(x)
  v[v == ""] <- NA
  u <- unique(v[!is.na(v)])
  if (length(u) == 0) {
    return(NULL)
  }

  num <- suppressWarnings(as.numeric(u))
  if (!anyNA(num)) {
    return(num[match(v, u)])
  }

  ## strptime() ignores trailing characters and reads "05" as year 5, so a
  ## value counts as parsed only if it prints back to itself (leading zeros
  ## aside).
  unpad <- function(s) gsub("(^|[^0-9])0+([0-9])", "\\1\\2", s)
  best <- NULL
  best_share <- 0
  best_parsed <- NULL
  for (f in timeDateFormats) {
    d <- as.POSIXct(u, format = f, tz = "UTC")
    ok <- !is.na(d) & unpad(format(d, f)) == unpad(u)
    share <- mean(ok)
    if (share > best_share) {
      best <- f
      best_share <- share
      d[!ok] <- NA
      best_parsed <- d
    }
  }
  if (best_share < min_share) {
    return(NULL)
  }
  if (!grepl("%H", best, fixed = TRUE)) {
    best_parsed <- as.Date(best_parsed)
  }
  best_parsed[match(v, u)]
}

isDateTime <- function(x) inherits(x, c("Date", "POSIXct", "POSIXlt"))

## Period keys of a date column that sort as plain strings.
aggregateTimeVar <- function(date_values, aggregation) {
  switch(
    aggregation,
    ## as.character() on a POSIXct keeps the clock time, so "Day" produced
    ## one period per second instead of one per day
    "day" = format(date_values, "%Y-%m-%d"),
    "week" = format(date_values, "%Y-W%V"),
    "month" = format(date_values, "%Y-%m"),
    "quarter" = paste0(format(date_values, "%Y"), "-", quarters(date_values)),
    "year" = format(date_values, "%Y"),
    as.character(date_values)
  )
}
