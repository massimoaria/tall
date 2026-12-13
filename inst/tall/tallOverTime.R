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

## Period axis ----

## Cut the sorted keys (with `w` documents each) into exactly `n` contiguous,
## non-empty groups whose largest group is as small as possible. Returns the
## group index of every key.
balancedCuts <- function(w, n) {
  m <- length(w)
  if (n >= m) {
    return(seq_len(m))
  }
  ## fewest groups when no group may exceed `cap`
  groups_needed <- function(cap) {
    g <- 1
    cur <- 0
    for (x in w) {
      if (cur + x > cap) {
        g <- g + 1
        cur <- x
      } else {
        cur <- cur + x
      }
    }
    g
  }
  lo <- max(w)
  hi <- sum(w)
  while (lo < hi) {
    mid <- (lo + hi) %/% 2
    if (groups_needed(mid) <= n) hi <- mid else lo <- mid + 1
  }
  cap <- lo

  ## fill greedily under `cap`, and close a group early once the keys left
  ## are just enough for one group each
  grp <- integer(m)
  k <- 1
  cur <- 0
  for (i in seq_len(m)) {
    keys_left <- m - i + 1
    groups_after <- n - k
    if (cur > 0 && (cur + w[i] > cap || keys_left == groups_after)) {
      k <- k + 1
      cur <- 0
    }
    grp[i] <- k
    cur <- cur + w[i]
  }
  grp
}

timeKeyLabel <- function(x) {
  if (is.numeric(x)) {
    ifelse(
      !is.na(x) & x == round(x),
      formatC(x, format = "d", big.mark = ""),
      format(x, trim = TRUE, scientific = FALSE)
    )
  } else {
    as.character(x)
  }
}

## The periods of the selected documents along the Time role: the Date
## aggregation (`time_agg`) when there is one, otherwise the numeric values.
## nPeriods = 0 keeps one period per value up to `autoKeepMax` values, and
## makes `autoPeriods` balanced groups beyond; a positive nPeriods asks for that
## many groups (never more than there are values).
overTimePeriods <- function(
  dfTag,
  timeVar,
  nPeriods = 0,
  autoKeepMax = 30,
  autoPeriods = 10
) {
  if (is.null(timeVar) || length(timeVar) == 0 || timeVar == "") {
    stop(
      "This analysis needs a Time variable. Assign one in Features > Feature Roles: a date, or a numeric column such as a year.",
      call. = FALSE
    )
  }
  docs <- dfTag %>%
    dplyr::filter(docSelected) %>%
    dplyr::group_by(doc_id) %>%
    dplyr::slice_head(n = 1) %>%
    dplyr::ungroup()

  if ("time_agg" %in% names(docs)) {
    source <- "time_agg"
    key <- as.character(docs$time_agg)
    key[!is.na(key) & key == ""] <- NA
  } else {
    if (!timeVar %in% names(docs)) {
      stop("The Time variable \"", timeVar, "\" is not in the data.", call. = FALSE)
    }
    vals <- timeValues(docs[[timeVar]])
    if (is.null(vals)) {
      stop(
        "\"", timeVar, "\" is in the Time role but is neither a date nor a number, so it cannot be ordered. Assign a date or a numeric column.",
        call. = FALSE
      )
    }
    if (isDateTime(vals)) {
      source <- "date"
      key <- aggregateTimeVar(vals, "year")
    } else {
      source <- "numeric"
      key <- as.numeric(vals)
    }
  }

  dated <- !is.na(key)
  n_undated <- sum(!dated)
  if (!any(dated)) {
    stop(
      "No selected document has a value for the Time variable, so there is no axis to place them on.",
      call. = FALSE
    )
  }

  keys <- sort(unique(key[dated]))
  w <- as.numeric(table(factor(key[dated], levels = keys)))
  m <- length(keys)
  n <- if (is.null(nPeriods) || is.na(nPeriods) || nPeriods <= 0) {
    if (m <= autoKeepMax) m else autoPeriods
  } else {
    min(as.integer(nPeriods), m)
  }
  grp <- balancedCuts(w, n)
  labels <- timeKeyLabel(keys)
  period_labels <- vapply(
    split(labels, grp),
    function(l) if (length(l) == 1) l else paste0(l[1], "–", l[length(l)]),
    character(1)
  )

  key_period <- period_labels[grp]
  doc_period <- key_period[match(key[dated], keys)]

  list(
    docs = tibble::tibble(
      doc_id = docs$doc_id[dated],
      period = factor(doc_period, levels = period_labels)
    ),
    periods = tibble::tibble(
      Period = factor(period_labels, levels = period_labels),
      Documents = as.integer(tapply(w, grp, sum))
    ),
    source = source,
    time_var = timeVar,
    bucketed = n < m,
    n_values = m,
    n_undated = n_undated
  )
}

## One line describing the axis, for the top of every Over Time view.
overTimeAxisSummary <- function(axis) {
  src <- switch(
    axis$source,
    time_agg = "the Time role's date aggregation",
    date = paste0("the years of \"", axis$time_var, "\""),
    paste0("the numeric variable \"", axis$time_var, "\"")
  )
  txt <- paste0(nrow(axis$periods), " periods from ", src)
  if (axis$bucketed) {
    txt <- paste0(txt, ", grouped from ", axis$n_values, " distinct values")
  }
  if (axis$n_undated > 0) {
    txt <- paste0(
      txt, " · ", axis$n_undated,
      " documents have no time value and are left out"
    )
  }
  txt
}

## The rows of the selected documents that have a period, with the period
## in `.period` (a name no user feature is likely to have).
overTimeRows <- function(dfTag, axis) {
  x <- dfTag %>% dplyr::filter(docSelected)
  x$.period <- axis$docs$period[match(x$doc_id, axis$docs$doc_id)]
  x[!is.na(x$.period), , drop = FALSE]
}

## Vocabulary over Time ----

## Overview statistics shown per period: label = valueBoxesIndices() name.
overTimeVocabMetrics <- c(
  "Documents" = "nDoc",
  "Sentences" = "nSentences",
  "Tokens" = "nTokens",
  "Types" = "nDictionary",
  "Lemmas" = "nLemmas",
  "Doc avg length (tokens)" = "avgDocLengthTokens",
  "Sent avg length (tokens)" = "avgSentLengthTokens",
  "TTR (%)" = "TTR",
  "Hapax (%)" = "hapax",
  "Guiraud index" = "guiraud",
  "Lexical density (%)" = "lexical_density",
  "Nominal ratio" = "nominal_ratio",
  "Gini index" = "gini_index",
  "Yule's K" = "yule_k"
)

## The Overview statistics computed on each period's own documents.
overTimeVocabulary <- function(dfTag, axis) {
  x <- overTimeRows(dfTag, axis)
  rows <- lapply(levels(axis$docs$period), function(p) {
    slice <- x[x$.period == p, , drop = FALSE]
    vb <- if (nrow(slice) > 0) suppressWarnings(valueBoxesIndices(slice)) else list()
    vals <- lapply(overTimeVocabMetrics, function(k) {
      v <- vb[[k]]
      if (is.null(v) || length(v) == 0) NA_real_ else as.numeric(v)
    })
    tibble::as_tibble(c(list(Period = p), vals))
  })
  out <- dplyr::bind_rows(rows)
  out$Period <- factor(out$Period, levels = levels(axis$docs$period))
  out
}

## Lexical richness measures that fall as a text grows.
overTimeLengthSensitive <- c("TTR (%)", "Hapax (%)", "Guiraud index")

overTimeVocabPlot <- function(df, metric = "Tokens") {
  subtitle <- if (metric %in% overTimeLengthSensitive) {
    "falls as a text grows: read it against Tokens before calling a change in it a change in the corpus"
  } else {
    ""
  }
  plotly::plot_ly(
    x = df$Period,
    y = df[[metric]],
    type = "scatter",
    mode = "lines+markers",
    fill = "tozeroy",
    fillcolor = "rgba(79,121,66,0.12)",
    line = list(color = "#4F7942", width = 2.5),
    marker = list(color = "#4F7942", size = 8),
    hovertemplate = paste0("%{x}<br>", metric, ": %{y}<extra></extra>")
  ) %>%
    plotly::layout(
      title = list(
        text = paste0(
          "<b>", metric, " by period</b>",
          if (nzchar(subtitle)) paste0("<br><sup>", subtitle, "</sup>") else ""
        ),
        x = 0.02
      ),
      xaxis = list(title = "Period", type = "category"),
      yaxis = list(title = metric, rangemode = "normal"),
      plot_bgcolor = "white",
      margin = list(t = 70)
    ) %>%
    plotly::config(displaylogo = FALSE)
}
