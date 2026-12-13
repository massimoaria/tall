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

## Sentiment over Time ----

overTimePolarityClasses <- c(
  "Very Negative", "Negative", "Neutral", "Positive", "Very Positive"
)

## Polarity Detection run once on the documents that have a period (row order
## matters to txt_sentiment, so the rows are filtered, never joined), then
## summarised per period; and the NRC emotions summed per period, with shares
## taken within each period.
overTimeSentiment <- function(
  dfTag,
  axis,
  language = "english",
  lexicon_model = "huliu"
) {
  x <- overTimeRows(dfTag, axis)
  sent <- sentimentAnalysis(x, language = language, lexicon_model = lexicon_model)
  if (!is.list(sent)) {
    stop("There is no polarity lexicon for this language.", call. = FALSE)
  }
  docs <- sent$sent_overall %>%
    dplyr::select(doc_id, sentiment_polarity, doc_pol_clas) %>%
    dplyr::mutate(
      Period = axis$docs$period[match(doc_id, axis$docs$doc_id)],
      scored = doc_id %in% sent$sent_data$doc_id
    ) %>%
    dplyr::filter(!is.na(Period))

  classes <- docs %>%
    dplyr::mutate(Class = factor(as.character(doc_pol_clas), levels = overTimePolarityClasses)) %>%
    dplyr::count(Period, Class, name = "Documents", .drop = FALSE) %>%
    dplyr::filter(!is.na(Class)) %>%
    dplyr::group_by(Period) %>%
    dplyr::mutate(Share = if (sum(Documents) > 0) 100 * Documents / sum(Documents) else 0) %>%
    dplyr::ungroup()

  periods <- docs %>%
    dplyr::group_by(Period, .drop = FALSE) %>%
    dplyr::summarise(
      Documents = dplyr::n(),
      `Scored documents` = sum(scored),
      `Mean polarity` = mean(sentiment_polarity, na.rm = TRUE),
      `Median polarity` = stats::median(sentiment_polarity, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::left_join(
      classes %>%
        dplyr::mutate(Class = paste(Class, "%")) %>%
        dplyr::select(Period, Class, Share) %>%
        tidyr::pivot_wider(names_from = Class, values_from = Share),
      by = "Period"
    )

  emotion_names <- names(emotion_colors())
  emotions <- tibble::tibble(
    Period = factor(character(0), levels = levels(axis$docs$period)),
    Emotion = character(0),
    Count = numeric(0),
    Share = numeric(0)
  )
  emotion_note <- NULL
  emo <- emotionAnalysis(x, language = language)
  if (is.list(emo)) {
    emotions <- emo$doc_emotions %>%
      dplyr::mutate(Period = axis$docs$period[match(doc_id, axis$docs$doc_id)]) %>%
      dplyr::filter(!is.na(Period)) %>%
      tidyr::pivot_longer(dplyr::all_of(emotion_names), names_to = "Emotion", values_to = "Count") %>%
      dplyr::group_by(Period, Emotion, .drop = FALSE) %>%
      dplyr::summarise(Count = sum(Count), .groups = "drop") %>%
      tidyr::complete(Period, Emotion = emotion_names, fill = list(Count = 0)) %>%
      dplyr::filter(!is.na(Emotion)) %>%
      dplyr::group_by(Period) %>%
      dplyr::mutate(Share = if (sum(Count) > 0) 100 * Count / sum(Count) else 0) %>%
      dplyr::ungroup()
  } else {
    emotion_note <- "No emotion lexicon is available for this language, or no lemma of the corpus is in it: only the polarity is shown."
  }

  list(
    periods = periods,
    classes = classes,
    emotions = emotions,
    emotion_note = emotion_note
  )
}

overTimePolarityPlot <- function(periods, stat = "Mean polarity") {
  plotly::plot_ly(
    x = periods$Period,
    y = periods[[stat]],
    type = "scatter",
    mode = "lines+markers",
    line = list(color = "#4F7942", width = 2.5),
    marker = list(color = "#4F7942", size = 8),
    hovertemplate = paste0("%{x}<br>", stat, ": %{y:.3f}<extra></extra>")
  ) %>%
    plotly::layout(
      title = list(
        text = paste0(
          "<b>", stat, " by period</b><br><sup>each document's score is squashed into (-1, 1), ",
          "so long documents saturate: read a change as more positive documents, not as stronger feeling</sup>"
        ),
        x = 0.02
      ),
      xaxis = list(title = "Period", type = "category"),
      yaxis = list(title = stat, range = c(-1, 1), zeroline = FALSE),
      shapes = list(list(
        type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 0, y1 = 0,
        line = list(dash = "dash", color = "#999999", width = 1)
      )),
      plot_bgcolor = "white",
      margin = list(t = 80)
    ) %>%
    plotly::config(displaylogo = FALSE)
}

overTimeClassesPlot <- function(classes) {
  cols <- stats::setNames(polarity_colors(), overTimePolarityClasses)
  p <- plotly::plot_ly()
  for (cl in overTimePolarityClasses) {
    d <- classes[classes$Class == cl, ]
    p <- p %>%
      plotly::add_bars(
        x = d$Period, y = d$Share, name = cl,
        marker = list(color = cols[[cl]], line = list(color = "#888888", width = 0.5)),
        customdata = d$Documents,
        hovertemplate = paste0(cl, ": %{y:.1f}% (%{customdata} docs)<extra></extra>")
      )
  }
  p %>%
    plotly::layout(
      barmode = "stack",
      title = list(text = "<b>Documents by polarity class</b>", x = 0.02),
      xaxis = list(title = "Period", type = "category"),
      yaxis = list(title = "% of documents", range = c(0, 100)),
      plot_bgcolor = "white"
    ) %>%
    plotly::config(displaylogo = FALSE)
}

overTimeEmotionPlot <- function(emotions, value = "Share") {
  cols <- emotion_colors()
  title <- if (value == "Share") {
    "<b>Emotion mix</b><br><sup>share of each emotion within the period</sup>"
  } else {
    "<b>Emotional lemmas</b><br><sup>raw counts grow with the size of the period</sup>"
  }
  p <- plotly::plot_ly()
  for (em in names(cols)) {
    d <- emotions[emotions$Emotion == em, ]
    p <- p %>%
      plotly::add_trace(
        x = d$Period, y = d[[value]], name = em,
        type = "scatter", mode = "lines", stackgroup = "one",
        line = list(color = cols[[em]], width = 0.5),
        fillcolor = cols[[em]],
        hovertemplate = paste0(em, ": %{y:.1f}<extra></extra>")
      )
  }
  p %>%
    plotly::layout(
      title = list(text = title, x = 0.02),
      xaxis = list(title = "Period", type = "category"),
      yaxis = list(title = if (value == "Share") "% of emotional lemmas" else "Count"),
      plot_bgcolor = "white",
      margin = list(t = 70)
    ) %>%
    plotly::config(displaylogo = FALSE)
}

## Keyness over Time ----

## Periods with fewer documents than this get a warning: their keyness
## stands on very little text.
overTimeThinDocs <- 5

## Each period against the previous one, or against the rest of the corpus,
## with the two-corpus keyness (no new statistic). The trajectory gives the
## frequency per 1000 tokens of the periods' top keywords in every period,
## which compares across periods; G2 does not, under "previous" each period
## has a different baseline.
overTimeKeyness <- function(
  dfTag,
  axis,
  mode = c("previous", "rest"),
  N = 1000,
  min.char = 3,
  upos_list = keynessTwoCorpusUpos,
  term = "lemma",
  correction = c("bonferroni", "classic"),
  top_n = 10
) {
  mode <- match.arg(mode)
  correction <- match.arg(correction)
  x <- overTimeRows(dfTag, axis)
  P <- levels(axis$docs$period)
  in_upos <- x$upos %in% upos_list

  comparisons <- list()
  for (i in seq_along(P)) {
    if (mode == "previous" && i == 1) {
      next
    }
    target <- x$.period == P[i]
    other <- if (mode == "previous") x$.period == P[i - 1] else !target
    if (!any(target & in_upos) || !any(other & in_upos)) {
      next
    }
    y <- x[target | other, , drop = FALSE]
    y$keyness_group <- ifelse(y$.period == P[i], 1, 2)
    ## fisher.test() rounds the rescaled counts of the comparison and
    ## warns about it, as in the Keyness
    res <- tryCatch(
      suppressWarnings(suppressMessages(tall_keyness_analysis(
        y,
        approach = "two_corpus",
        N = N,
        min.char = min.char,
        upos_list = upos_list,
        term = term,
        correction = correction
      )))$results,
      error = function(e) NULL
    )
    if (is.null(res) || nrow(res) == 0) {
      next
    }
    comparisons[[P[i]]] <- tibble::tibble(
      Period = P[i],
      `Compared with` = if (mode == "previous") P[i - 1] else "rest of corpus",
      res
    )
  }

  keyness <- dplyr::bind_rows(comparisons)
  compared <- if (mode == "previous") P[-1] else P
  shape <- tibble::tibble(
    Period = compared,
    `Compared with` = if (mode == "previous") P[-length(P)] else rep("rest of corpus", length(compared)),
    Documents = axis$periods$Documents[match(compared, axis$periods$Period)],
    Tokens = as.integer(vapply(compared, function(p) sum(x$.period == p & in_upos), numeric(1))),
    Keywords = as.integer(vapply(compared, function(p) {
      if (nrow(keyness) == 0) 0 else sum(keyness$Period == p & keyness$type == "type")
    }, numeric(1))),
    `Anti-keywords` = as.integer(vapply(compared, function(p) {
      if (nrow(keyness) == 0) 0 else sum(keyness$Period == p & keyness$type == "antitype")
    }, numeric(1)))
  )

  ## followed terms: each period's top keywords, in order of appearance
  focus <- if (nrow(keyness) == 0) {
    character(0)
  } else {
    keyness %>%
      dplyr::filter(type == "type") %>%
      dplyr::group_by(Period) %>%
      dplyr::slice_max(G2, n = top_n, with_ties = FALSE) %>%
      dplyr::ungroup() %>%
      dplyr::arrange(factor(Period, levels = P), -G2) %>%
      dplyr::pull(token) %>%
      unique()
  }

  universe <- x[in_upos, , drop = FALSE]
  universe$.term <- tolower(universe[[term]])
  period_tokens <- table(factor(universe$.period, levels = P))
  counts <- universe[universe$.term %in% focus, , drop = FALSE] %>%
    dplyr::count(Period = factor(.period, levels = P), token = .term, name = "Occurrences")
  trajectory <- tidyr::expand_grid(
    Period = factor(P, levels = P),
    token = focus
  ) %>%
    dplyr::left_join(counts, by = c("Period", "token")) %>%
    dplyr::mutate(
      Occurrences = ifelse(is.na(Occurrences), 0L, Occurrences),
      `Frequency per 1000` = ifelse(
        as.numeric(period_tokens[as.character(Period)]) > 0,
        1000 * Occurrences / as.numeric(period_tokens[as.character(Period)]),
        0
      )
    ) %>%
    dplyr::select(Period, token, `Frequency per 1000`, Occurrences)

  if (nrow(keyness) > 0) {
    keyness$Period <- factor(keyness$Period, levels = P)
  }
  shape$Period <- factor(shape$Period, levels = P)

  list(
    keyness = keyness,
    trajectory = trajectory,
    shape = shape,
    focus = focus,
    mode = mode,
    correction = correction,
    first_period = if (mode == "previous") P[1] else NULL,
    thin = as.character(shape$Period[shape$Documents < overTimeThinDocs])
  )
}

## Terms ranked by their highest G2 anywhere on the axis.
overTimePeakTerms <- function(keyness, focus, n) {
  if (length(focus) == 0) {
    return(character(0))
  }
  peak <- keyness %>%
    dplyr::filter(token %in% focus) %>%
    dplyr::group_by(token) %>%
    dplyr::summarise(peak = max(G2), .groups = "drop") %>%
    dplyr::arrange(-peak)
  utils::head(peak$token, n)
}

overTimeTrajectoryPlot <- function(res, n_words = 10) {
  terms <- overTimePeakTerms(res$keyness, res$focus, n_words)
  d <- res$trajectory[res$trajectory$token %in% terms, ]
  cols <- grDevices::hcl.colors(max(length(terms), 1), palette = "Dark 3")
  p <- plotly::plot_ly()
  for (k in seq_along(terms)) {
    dk <- d[d$token == terms[k], ]
    p <- p %>%
      plotly::add_bars(
        x = dk$Period, y = dk$`Frequency per 1000`, name = terms[k],
        marker = list(color = cols[k]),
        customdata = dk$Occurrences,
        hovertemplate = paste0(terms[k], ": %{y:.2f} per 1000 (%{customdata})<extra></extra>")
      )
  }
  p %>%
    plotly::layout(
      barmode = "stack",
      title = list(
        text = "<b>Keyword trajectories</b><br><sup>frequency per 1000 tokens: comparable across periods, which G² is not</sup>",
        x = 0.02
      ),
      xaxis = list(title = "Period", type = "category"),
      yaxis = list(title = "Frequency per 1000 tokens"),
      plot_bgcolor = "white",
      margin = list(t = 70)
    ) %>%
    plotly::config(displaylogo = FALSE)
}

overTimeKeynessHeatmap <- function(res, top_n = 10) {
  terms <- utils::head(res$focus, top_n * 6)
  periods <- levels(res$shape$Period)[levels(res$shape$Period) %in% as.character(res$shape$Period)]
  m <- matrix(0, nrow = length(terms), ncol = length(periods), dimnames = list(terms, periods))
  k <- res$keyness[res$keyness$token %in% terms, ]
  if (nrow(k) > 0) {
    m[cbind(match(k$token, terms), match(as.character(k$Period), periods))] <- k$G2
  }
  lim <- max(abs(m), 1)
  plotly::plot_ly(
    x = periods,
    y = terms,
    z = m,
    type = "heatmap",
    zmin = -lim,
    zmax = lim,
    colorscale = list(c(0, "#B2182B"), c(0.5, "#F7F7F7"), c(1, "#2166AC")),
    colorbar = list(title = "G²"),
    hovertemplate = "%{y}<br>%{x}: G² %{z:.1f}<extra></extra>"
  ) %>%
    plotly::layout(
      title = list(
        text = "<b>Keyness by period (G²)</b><br><sup>blue = keyword, red = anti-keyword of the period</sup>",
        x = 0.02
      ),
      xaxis = list(title = "Period", type = "category"),
      yaxis = list(title = "", autorange = "reversed", type = "category"),
      margin = list(t = 70)
    ) %>%
    plotly::config(displaylogo = FALSE)
}

## Thematic Evolution ----
## The framework of Aria et al. (2026b, Journal of Informetrics) and of
## "Science Mapping Analysis" (sec. 8.3): a thematic map per period, a fuzzy
## affiliation of the documents to its themes, and lineages between the themes
## of consecutive periods. The Louvain is the Thematic Map's own (unweighted);
## PageRank inside each theme is weighted by the cosine link strength.

teDamping <- 0.85

## PageRank of a theme's terms on the subgraph induced by the theme. A term
## gets at least the baseline (1 - d) / |K|; a theme without internal links
## gives every term the baseline. Named by term, not renormalised.
teClusterPagerank <- function(terms, edges, damping = teDamping) {
  terms <- sort(unique(terms))
  baseline <- (1 - damping) / length(terms)
  e <- edges[edges$a %in% terms & edges$b %in% terms & edges$a != edges$b, , drop = FALSE]
  if (nrow(e) == 0) {
    return(stats::setNames(rep(baseline, length(terms)), terms))
  }
  g <- igraph::graph_from_data_frame(
    data.frame(from = e$a, to = e$b),
    directed = FALSE,
    vertices = data.frame(name = terms)
  )
  pr <- igraph::page_rank(g, damping = damping, weights = e$w, directed = FALSE)$vector
  pr <- pmax(pr[terms], baseline)
  stats::setNames(as.numeric(pr), terms)
}

## Fuzzy affiliation of each document to the themes (rows sum to 1):
## s_ih = sum over the document's distinct terms k in theme h of PR_k / freq_k;
## a document touching no theme is spread uniformly.
teFuzzyMembership <- function(pr_list, freq, doc_terms) {
  nt <- length(pr_list)
  u <- matrix(0, nrow = length(doc_terms), ncol = nt, dimnames = list(names(doc_terms), NULL))
  for (i in seq_along(doc_terms)) {
    s <- vapply(pr_list, function(pr) {
      k <- intersect(doc_terms[[i]], names(pr))
      k <- k[!is.na(freq[k]) & freq[k] > 0]
      if (length(k) == 0) 0 else sum(pr[k] / freq[k])
    }, numeric(1))
    u[i, ] <- if (sum(s) > 0) s / sum(s) else rep(1 / nt, nt)
  }
  u
}

## Lineage from theme A to theme B (PageRank vectors named by term):
## weighted inclusion I_w (the share of A's PageRank on the shared terms,
## asymmetric on purpose), mutual importance Omega, and L = a I_w + (1-a) Omega.
teLineage <- function(prA, prB, alpha = 0.5) {
  S <- intersect(names(prA), names(prB))
  totA <- sum(prA)
  totB <- sum(prB)
  if (length(S) == 0 || totA <= 0 || totB <= 0) {
    return(c(Iw = 0, Omega = 0, L = 0))
  }
  Iw <- sum(prA[S]) / totA
  Omega <- sqrt(sum(prA[S] * prB[S]) / (totA * totB))
  c(Iw = Iw, Omega = Omega, L = alpha * Iw + (1 - alpha) * Omega)
}

## Dual threshold on one source theme's lineages: keep a target when L > 0 and
## (L >= theta OR it is among the k strongest). Ties keep target order.
teDualThreshold <- function(L, theta = 0.10, k = 2) {
  ord <- order(-L, seq_along(L))
  top <- utils::head(ord[L[ord] > 0], k)
  keep <- which(L > 0 & (L >= theta | seq_along(L) %in% top))
  data.frame(
    index = keep,
    reason = ifelse(
      L[keep] >= theta & keep %in% top, "both",
      ifelse(L[keep] >= theta, "absolute", "top-k")
    ),
    stringsAsFactors = FALSE
  )
}

## Evolution pattern of each theme from its links: as a target (periods
## 2..T) Emergence / Continuation / Merging by in-degree, as a source
## (periods 1..T-1) Disappearance / Continuation / Splitting by out-degree.
## A theme in a middle period carries both roles.
teClassify <- function(ids, order, n_periods, from, to) {
  vapply(seq_along(ids), function(i) {
    roles <- character(0)
    if (order[i] > 1) {
      indeg <- sum(to == ids[i])
      roles <- c(roles, if (indeg == 0) "Emergence" else if (indeg == 1) "Continuation" else "Merging")
    }
    if (order[i] < n_periods) {
      outdeg <- sum(from == ids[i])
      roles <- c(roles, if (outdeg == 0) "Disappearance" else if (outdeg == 1) "Continuation" else "Splitting")
    }
    paste(unique(roles), collapse = " / ")
  }, character(1))
}

## Maximal pathways: from each theme with successors and no predecessor to
## the themes with no successor. Strength = product of L along the path.
tePathways <- function(from, to, L, sizes, labels = names(sizes)) {
  empty <- tibble::tibble(Pathway = character(0), Length = integer(0),
                          Strength = numeric(0), `Cumulative size` = numeric(0))
  if (length(from) == 0) {
    return(empty)
  }
  starts <- setdiff(unique(from), unique(to))
  out <- list()
  walk <- function(path, strength) {
    last <- path[length(path)]
    nxt <- which(from == last)
    if (length(nxt) == 0) {
      out[[length(out) + 1]] <<- list(path = path, strength = strength)
      return(invisible())
    }
    for (j in nxt) walk(c(path, to[j]), strength * L[j])
  }
  for (s in starts) walk(s, 1)
  res <- tibble::tibble(
    Pathway = vapply(out, function(p) paste(labels[match(p$path, names(sizes))], collapse = " → "), character(1)),
    Length = vapply(out, function(p) length(p$path), integer(1)),
    Strength = vapply(out, function(p) p$strength, numeric(1)),
    `Cumulative size` = vapply(out, function(p) sum(sizes[p$path]), numeric(1))
  )
  res[order(-res$Strength, -res$Length), ]
}

## The thematic map of one period and its themes: the Thematic Map's own
## partition; terms below min_freq leave their theme (no re-clustering).
tePeriodModel <- function(slice, term, n_terms, min_freq, n_label_terms, seed) {
  ## A period without a map is reported, with the reason when the map failed
  ## (an error here is not "too little text" and must not read as such)
  tm <- tryCatch(
    suppressWarnings(suppressMessages(tallThematicmap(
      slice, term = term, group = "doc_id", n = n_terms, seed = seed
    ))),
    error = function(e) e
  )
  if (inherits(tm, "error")) {
    return(list(error = conditionMessage(tm)))
  }
  if (is.null(tm) || !is.data.frame(tm$net$nodes) || nrow(tm$net$nodes) == 0) {
    return(NULL)
  }
  nodes <- tm$net$nodes[tm$net$nodes$value >= min_freq, , drop = FALSE]
  if (nrow(nodes) == 0) {
    return(NULL)
  }
  freq <- stats::setNames(nodes$value, nodes$label)
  edges <- data.frame(a = tm$net$edges$term_from, b = tm$net$edges$term_to, w = tm$net$edges$sC)
  edges <- edges[edges$a %in% nodes$label & edges$b %in% nodes$label, , drop = FALSE]

  cids <- sort(unique(nodes$group))
  pr_list <- lapply(cids, function(h) teClusterPagerank(nodes$label[nodes$group == h], edges))
  labels <- vapply(pr_list, function(pr) {
    o <- order(-pr, names(pr))
    paste(utils::head(names(pr)[o], n_label_terms), collapse = "; ")
  }, character(1))

  kept <- slice[slice[[term]] %in% nodes$label, , drop = FALSE]
  docs <- unique(slice$doc_id)
  doc_terms <- lapply(stats::setNames(docs, docs), function(d) unique(kept[[term]][kept$doc_id == d]))
  u <- teFuzzyMembership(pr_list, freq, doc_terms)

  list(
    cids = cids,
    labels = labels,
    pr = pr_list,
    size = colSums(u),
    n_docs = length(docs),
    tm = tm
  )
}

## Thematic evolution along the period axis. Only consecutive periods (among
## those that produced a thematic map) are compared.
thematicEvolution <- function(
  dfTag,
  axis,
  term = "lemma",
  n_terms = 250,
  min_freq = 5,
  n_label_terms = 3,
  alpha = 0.5,
  theta = 0.10,
  top_k = 2,
  seed = 1234
) {
  P <- levels(axis$docs$period)
  if (length(P) < 2) {
    stop(
      "Thematic evolution needs at least two periods: there is nothing to evolve between one. Raise Periods, or check the Time variable.",
      call. = FALSE
    )
  }
  x <- overTimeRows(dfTag, axis)
  models <- list()
  failed <- character(0)
  for (p in P) {
    m <- tePeriodModel(x[x$.period == p, , drop = FALSE], term, n_terms, min_freq, n_label_terms, seed)
    if (!is.null(m$error)) {
      failed[p] <- m$error
    } else if (!is.null(m)) {
      models[[p]] <- m
    }
  }
  empty <- setdiff(P, names(models))
  if (length(models) < 2) {
    stop(
      "Fewer than two periods produced a thematic map",
      if (length(empty) > 0) paste0(" (empty: ", paste(empty, collapse = ", "), ")") else "",
      if (length(failed) > 0) {
        paste0(". The map failed for ", paste0(names(failed), ": ", failed, collapse = "; "))
      } else {
        ". The periods may hold too little text, or Min term frequency may be too high for them"
      },
      ".",
      call. = FALSE
    )
  }
  used <- names(models)
  T <- length(used)

  themes <- dplyr::bind_rows(lapply(seq_len(T), function(o) {
    m <- models[[o]]
    tibble::tibble(
      Period = used[o],
      Theme = m$labels,
      `Fuzzy size` = as.numeric(m$size),
      Terms = vapply(m$pr, length, integer(1)),
      `Total PageRank` = vapply(m$pr, sum, numeric(1)),
      node_id = paste0(o, ":", m$cids),
      order = o
    )
  }))

  cand <- list()
  for (o in seq_len(T - 1)) {
    A <- models[[o]]
    B <- models[[o + 1]]
    for (i in seq_along(A$cids)) {
      lin <- t(vapply(B$pr, function(prB) teLineage(A$pr[[i]], prB, alpha), numeric(3)))
      kept <- teDualThreshold(lin[, "L"], theta, top_k)
      cand[[length(cand) + 1]] <- tibble::tibble(
        `From period` = used[o],
        `To period` = used[o + 1],
        Source = A$labels[i],
        Target = B$labels,
        source_id = paste0(o, ":", A$cids[i]),
        target_id = paste0(o + 1, ":", B$cids),
        `Weighted inclusion` = lin[, "Iw"],
        `Mutual importance` = lin[, "Omega"],
        `Lineage strength` = lin[, "L"],
        Retained = seq_along(B$cids) %in% kept$index,
        `Retained by` = ifelse(
          seq_along(B$cids) %in% kept$index,
          kept$reason[match(seq_along(B$cids), kept$index)],
          ""
        )
      )
    }
  }
  candidates <- dplyr::bind_rows(cand)
  links <- candidates[candidates$Retained, , drop = FALSE]

  themes$Pattern <- teClassify(themes$node_id, themes$order, T, links$source_id, links$target_id)
  ps <- themes$Pattern[match(links$source_id, themes$node_id)]
  pt <- themes$Pattern[match(links$target_id, themes$node_id)]
  links$Pattern <- ifelse(ps == pt, ps, paste(ps, "→", pt))

  sizes <- stats::setNames(themes$`Fuzzy size`, themes$node_id)
  pathways <- tePathways(links$source_id, links$target_id, links$`Lineage strength`,
                         sizes, labels = themes$Theme)

  nonzero <- candidates$`Lineage strength`[candidates$`Lineage strength` > 0]
  list(
    themes = themes,
    lineages = links %>% dplyr::select(-Retained),
    candidates = candidates %>% dplyr::select(-source_id, -target_id),
    pathways = pathways,
    maps = lapply(models, function(m) m$tm),
    periods = used,
    empty = empty,
    failed = failed,
    n_docs = vapply(models, function(m) m$n_docs, numeric(1)),
    n_candidates = length(nonzero),
    n_retained = nrow(links),
    theta_percentile = if (length(nonzero) > 0) 100 * mean(nonzero < theta) else NA_real_,
    alpha = alpha,
    theta = theta,
    single_transition = T == 2
  )
}

## Sankey of the retained lineages: blocks sized by the flows they carry,
## links as wide as the lineage strength, one colour per theme.
teSankeyPlot <- function(res) {
  th <- res$themes
  T <- length(res$periods)
  cols <- rep(colorlist(), length.out = nrow(th))
  y <- stats::ave(seq_len(nrow(th)), th$order, FUN = function(i) (seq_along(i) - 0.5) / length(i))
  xpos <- if (T > 1) (th$order - 1) / (T - 1) else rep(0.5, nrow(th))
  xpos <- pmin(pmax(xpos, 0.001), 0.999)
  l <- res$lineages[res$lineages$`Lineage strength` > 0, ]
  src <- match(l$source_id, th$node_id) - 1
  tgt <- match(l$target_id, th$node_id) - 1
  hex_alpha <- function(col, a) {
    rgb <- grDevices::col2rgb(col)
    sprintf("rgba(%d,%d,%d,%.2f)", rgb[1, ], rgb[2, ], rgb[3, ], a)
  }
  headers <- lapply(seq_len(T), function(o) {
    list(
      x = if (T > 1) (o - 1) / (T - 1) else 0.5, y = 1.06, xref = "paper", yref = "paper",
      text = paste0("<b>", res$periods[o], "</b>"), showarrow = FALSE,
      xanchor = if (o == 1) "left" else if (o == T) "right" else "center"
    )
  })
  plotly::plot_ly(
    type = "sankey",
    arrangement = "fixed",
    node = list(
      label = th$Theme,
      x = xpos,
      y = y,
      color = cols,
      pad = 12,
      thickness = 18,
      line = list(color = "white", width = 0.5),
      customdata = paste0(
        th$Period, "<br>Fuzzy size ", round(th$`Fuzzy size`, 1), " documents<br>", th$Pattern
      ),
      hovertemplate = "<b>%{label}</b><br>%{customdata}<extra></extra>"
    ),
    link = list(
      source = src,
      target = tgt,
      value = l$`Lineage strength`,
      color = hex_alpha(cols[src + 1], 0.45),
      customdata = paste0(
        "L ", round(l$`Lineage strength`, 3),
        " · I<sub>w</sub> ", round(l$`Weighted inclusion`, 3),
        " · Ω ", round(l$`Mutual importance`, 3),
        "<br>kept by ", l$`Retained by`
      ),
      hovertemplate = "%{source.label} → %{target.label}<br>%{customdata}<extra></extra>"
    )
  ) %>%
    plotly::layout(
      annotations = headers,
      margin = list(t = 60, l = 20, r = 20),
      font = list(size = 12)
    ) %>%
    plotly::config(displaylogo = FALSE)
}
