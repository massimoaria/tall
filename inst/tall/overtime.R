## OVER TIME UI ----

## Title row shared by the Over Time views: run, export and report buttons
## and the options dropdown, as in the other analyses.
overTimeHeader <- function(title, icon_name, prefix, options) {
  bttn <- function(tip, def, id) {
    div(
      title = tip,
      column(1, do.call("actionButton", c(def, list(inputId = id))))
    )
  }
  fluidRow(
    column(
      8,
      h2(
        icon(icon_name),
        strong(title),
        style = "color: #4F7942; text-align: center; margin-bottom: 20px;"
      )
    ),
    bttn(t_run, run_bttn, paste0(prefix, "Run")),
    bttn(t_export, export_bttn, paste0(prefix, "Export")),
    bttn(t_report, report_bttn, paste0(prefix, "Report")),
    div(
      column(
        1,
        do.call(
          dropdown,
          c(
            list(h4(strong("Options: ")), br()),
            options,
            list(
              style = "gradient",
              right = TRUE,
              animate = TRUE,
              circle = TRUE,
              tooltip = tooltipOptions(title = "Options"),
              icon = icon("sliders", lib = "font-awesome"),
              width = "300px"
            )
          )
        )
      ),
      style = style_opt
    )
  )
}

overTimePeriodsInput <- function(id) {
  tagList(
    numericInput(
      inputId = id,
      label = "Periods:",
      value = 0,
      min = 0,
      max = 30,
      step = 1
    ),
    helpText(
      "0 = one period per value of the Time variable while there are at most 30, ",
      "otherwise 10 periods holding similar numbers of documents."
    )
  )
}

## The TALL AI tab of a view: `id` is the stem of its htmlOutput.
overTimeAITab <- function(id) {
  tabPanel(
    title = "TALL AI", icon = icon("robot"),
    br(),
    fluidPage(fluidRow(column(
      12,
      br(),
      shinycssloaders::withSpinner(
        htmlOutput(paste0(id, "_GeminiUI")),
        caption = HTML("<br><strong>Thinking...</strong>"),
        image = "ai_small2.gif",
        color = "#4F7942"
      )
    )))
  )
}

overTimeInfoTab <- function(html) {
  tabPanel(
    title = "Info & References",
    icon = icon("circle-info"),
    br(),
    fluidPage(fluidRow(
      column(1),
      column(
        10,
        div(
          style = "padding: 30px; background: white; border-radius: 8px;
                   box-shadow: 0 2px 4px rgba(0,0,0,0.05); margin-top: 20px;",
          HTML(html)
        )
      ),
      column(1)
    ))
  )
}

overTimeSpinner <- function(x) {
  shinycssloaders::withSpinner(
    x,
    color = getOption("spinner.color", default = "#4F7942")
  )
}

overTimeUI <- function() {
  vocabulary <- tabItem(
    tabName = "ot_vocabulary",
    fluidPage(
      overTimeHeader(
        "Vocabulary over Time",
        "clock-rotate-left",
        "otVocab",
        list(
          div(
            class = "config-section",
            div(class = "config-section-header", icon("gear"), "Main Configuration"),
            overTimePeriodsInput("otVocabPeriods"),
            selectInput(
              inputId = "otVocabMetric",
              label = "Metric:",
              choices = names(overTimeVocabMetrics),
              selected = "Tokens"
            )
          )
        )
      ),
      fluidRow(column(12, uiOutput("otVocabSummary"))),
      fluidRow(
        tabsetPanel(
          type = "tabs",
          tabPanel(
            title = "Plot",
            icon = icon("chart-line"),
            br(),
            overTimeSpinner(plotlyOutput("otVocabPlot", height = "70vh", width = "95%"))
          ),
          tabPanel(
            title = "Table",
            icon = icon("table"),
            br(),
            overTimeSpinner(DT::DTOutput("otVocabTable"))
          ),
          overTimeAITab("otVocab"),
          overTimeInfoTab(infoTexts$overtime)
        )
      )
    )
  )

  sentiment <- tabItem(
    tabName = "ot_sentiment",
    fluidPage(
      overTimeHeader(
        "Sentiment over Time",
        "clock-rotate-left",
        "otSent",
        list(
          div(
            class = "config-section",
            div(class = "config-section-header", icon("gear"), "Main Configuration"),
            overTimePeriodsInput("otSentPeriods"),
            uiOutput("otSentLexicon"),
            selectInput(
              inputId = "otSentStat",
              label = "Polarity:",
              choices = c("Mean polarity", "Median polarity"),
              selected = "Mean polarity"
            ),
            selectInput(
              inputId = "otSentEmotionValue",
              label = "Emotions as:",
              choices = c("Share" = "Share", "Count" = "Count"),
              selected = "Share"
            )
          )
        )
      ),
      fluidRow(column(12, uiOutput("otSentSummary"))),
      fluidRow(
        tabsetPanel(
          type = "tabs",
          tabPanel(
            title = "Polarity",
            icon = icon("chart-line"),
            br(),
            overTimeSpinner(plotlyOutput("otSentPolarityPlot", height = "70vh", width = "95%"))
          ),
          tabPanel(
            title = "Polarity Classes",
            icon = icon("chart-column"),
            br(),
            overTimeSpinner(plotlyOutput("otSentClassesPlot", height = "70vh", width = "95%"))
          ),
          tabPanel(
            title = "Emotions",
            icon = icon("face-smile"),
            br(),
            uiOutput("otSentEmotionNote"),
            overTimeSpinner(plotlyOutput("otSentEmotionPlot", height = "70vh", width = "95%"))
          ),
          tabPanel(
            title = "Table",
            icon = icon("table"),
            br(),
            overTimeSpinner(DT::DTOutput("otSentTable")),
            br(),
            overTimeSpinner(DT::DTOutput("otSentEmotionTable"))
          ),
          overTimeAITab("otSent"),
          overTimeInfoTab(infoTexts$overtime)
        )
      )
    )
  )

  keyness <- tabItem(
    tabName = "ot_keyness",
    fluidPage(
      overTimeHeader(
        "Keyness over Time",
        "clock-rotate-left",
        "otKey",
        list(
          div(
            class = "config-section",
            div(class = "config-section-header", icon("gear"), "Main Configuration"),
            overTimePeriodsInput("otKeyPeriods"),
            selectInput(
              inputId = "otKeyMode",
              label = "Compare each period with:",
              choices = c(
                "Previous period" = "previous",
                "Rest of corpus" = "rest"
              ),
              selected = "previous"
            ),
            selectInput(
              inputId = "otKeyCorrection",
              label = "Significance Correction:",
              choices = c(
                "Bonferroni (p \u00d7 n)" = "bonferroni",
                "TALL classic (p / n)" = "classic"
              ),
              selected = "bonferroni"
            ),
            numericInput(
              inputId = "otKeyN",
              label = "Max Number of Terms:",
              value = 1000, min = 100, max = 10000, step = 100
            ),
            numericInput(
              inputId = "otKeyMinChar",
              label = "Min Character Length:",
              value = 3, min = 1, max = 10, step = 1
            ),
            numericInput(
              inputId = "otKeyTopN",
              label = "Keywords followed per period:",
              value = 10, min = 1, max = 30, step = 1
            )
          ),
          tags$details(
            class = "advanced-section",
            tags$summary(div(
              class = "params-section-header",
              style = "display: flex; justify-content: space-between; align-items: center;",
              div(icon("eye"), " Graphical Parameters"),
              icon("chevron-down", style = "font-size: 12px;")
            )),
            div(
              style = "margin-top: 10px;",
              numericInput(
                inputId = "otKeyNwords",
                label = "Words in the trajectory:",
                value = 10, min = 1, max = 25, step = 1
              )
            )
          )
        )
      ),
      fluidRow(column(12, uiOutput("otKeySummary"))),
      fluidRow(
        tabsetPanel(
          type = "tabs",
          tabPanel(
            title = "Trajectory",
            icon = icon("chart-column"),
            br(),
            overTimeSpinner(plotlyOutput("otKeyTrajectoryPlot", height = "70vh", width = "95%"))
          ),
          tabPanel(
            title = "Heatmap",
            icon = icon("table-cells"),
            br(),
            overTimeSpinner(plotlyOutput("otKeyHeatmap", height = "75vh", width = "95%"))
          ),
          tabPanel(
            title = "Keyness",
            icon = icon("table"),
            br(),
            overTimeSpinner(DT::DTOutput("otKeyTable"))
          ),
          tabPanel(
            title = "Periods",
            icon = icon("list"),
            br(),
            overTimeSpinner(DT::DTOutput("otKeyShapeTable"))
          ),
          overTimeAITab("otKey"),
          overTimeInfoTab(infoTexts$overtime)
        )
      )
    )
  )

  evolution <- tabItem(
    tabName = "ot_evolution",
    fluidPage(
      overTimeHeader(
        "Thematic Evolution",
        "clock-rotate-left",
        "otEvo",
        list(
          div(
            class = "config-section",
            div(class = "config-section-header", icon("gear"), "Main Configuration"),
            numericInput("otEvoPeriods", "Periods:", value = 2, min = 2, max = 10, step = 1),
            numericInput("otEvoAlpha", "Coverage vs. importance (\u03b1):", value = 0.5, min = 0, max = 1, step = 0.05),
            numericInput("otEvoTheta", "Min lineage strength (\u03b8):", value = 0.10, min = 0, max = 1, step = 0.01),
            numericInput("otEvoTopK", "Successors per theme (k):", value = 2, min = 1, max = 5, step = 1),
            numericInput("otEvoNTerms", "Terms per period:", value = 250, min = 20, max = 1000, step = 10),
            numericInput("otEvoMinFreq", "Min term frequency:", value = 5, min = 1, max = 50, step = 1),
            numericInput("otEvoNLabel", "Words per theme:", value = 3, min = 1, max = 8, step = 1)
          )
        )
      ),
      fluidRow(column(12, uiOutput("otEvoSummary"))),
      fluidRow(
        tabsetPanel(
          type = "tabs",
          tabPanel(
            title = "Evolution",
            icon = icon("diagram-project"),
            br(),
            overTimeSpinner(plotlyOutput("otEvoSankey", height = "75vh", width = "95%"))
          ),
          tabPanel(title = "Themes", icon = icon("table"), br(), overTimeSpinner(DT::DTOutput("otEvoThemes"))),
          tabPanel(title = "Lineages", icon = icon("table"), br(), overTimeSpinner(DT::DTOutput("otEvoLineages"))),
          tabPanel(title = "Pathways", icon = icon("route"), br(), overTimeSpinner(DT::DTOutput("otEvoPathways"))),
          tabPanel(
            title = "Strategic Diagram",
            icon = icon("map"),
            br(),
            uiOutput("otEvoMapPeriodUI"),
            overTimeSpinner(plotlyOutput("otEvoMap", height = "70vh", width = "95%"))
          ),
          tabPanel(
            title = "Network",
            icon = icon("circle-nodes"),
            br(),
            uiOutput("otEvoNetPeriodUI"),
            overTimeSpinner(visNetworkOutput("otEvoNet", height = "70vh"))
          ),
          tabPanel(title = "All Candidates", icon = icon("list"), br(), overTimeSpinner(DT::DTOutput("otEvoCandidates"))),
          overTimeAITab("otEvo"),
          overTimeInfoTab(infoTexts$overtime)
        )
      )
    )
  )

  list(vocabulary = vocabulary, sentiment = sentiment, keyness = keyness, evolution = evolution)
}

## OVER TIME SERVER ----

overTimeServer <- function(input, output, session, values) {
  ## Time is a property of the documents: when Groups has re-keyed the
  ## corpus, go back to the original documents.
  overTimeData <- function() backToOriginalGroups(values$dfTag)

  ## The period axis, or NULL after telling the user why there is none.
  overTimeAxis <- function(nPeriods) {
    tryCatch(
      overTimePeriods(overTimeData(), values$timeVariable, nPeriods),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 10)
        NULL
      }
    )
  }

  axisSummary <- function(axis) {
    div(
      style = "text-align: center; color: #666; margin-bottom: 10px;",
      icon("clock"),
      overTimeAxisSummary(axis)
    )
  }

  addToReport <- function(list_df, plots, sheetname, title, ai = NULL) {
    ## the TALL AI interpretation first, when one was asked
    if (!is.null(ai) && !identical(ai, "\u231b Thinking...")) {
      list_df <- c(list(string_to_sentence_df(ai)), list_df)
    }
    res <- addDataScreenWb(list_df, wb = values$wb, sheetname = sheetname)
    owd <- setwd(tempdir())
    on.exit(setwd(owd))
    for (i in seq_along(plots)) {
      file <- plot2png(
        plots[[i]],
        filename = paste0(sheetname, i, ".png"),
        type = "plotly",
        dpi = values$report_dpi,
        height = values$h
      )
      values$list_file <- rbind(
        values$list_file,
        c(sheetname = res$sheetname, file, res$col)
      )
    }
    popUp(title = title, type = "success")
    values$myChoices <- sheets(values$wb)
  }

  exportPlots <- function(plots, stem) {
    for (i in seq_along(plots)) {
      file <- destFolder(
        paste0(stem, i, "-", sys.time(), ".png"),
        values$wdTall
      )
      plot2png(plots[[i]], filename = file, type = "plotly", dpi = values$dpi, height = values$h)
    }
    popUp(title = "Saved in your working folder", type = "saved")
  }

  ## Vocabulary over Time ----
  ## TALL AI box of each view (the prompt and the dispatch are in tallAI.R)
  aiBox <- function(field) {
    values$gemini_model_parameters <- geminiParameterPrompt(values, input$sidebarmenu, input)
    geminiOutput(title = "", content = values[[field]], values)
  }
  output$otVocab_GeminiUI <- renderUI(aiBox("otVocabGemini"))
  output$otSent_GeminiUI <- renderUI(aiBox("otSentGemini"))
  output$otKey_GeminiUI <- renderUI(aiBox("otKeyGemini"))
  output$otEvo_GeminiUI <- renderUI(aiBox("otEvoGemini"))

  observeEvent(input$otVocabRun, {
    req(values$dfTag)
    axis <- overTimeAxis(input$otVocabPeriods)
    if (is.null(axis)) {
      return()
    }
    values$otVocabGemini <- NULL # a new run makes the previous interpretation stale
    values$otVocab <- list(
      axis = axis,
      table = overTimeVocabulary(overTimeData(), axis)
    )
  })

  output$otVocabSummary <- renderUI({
    req(values$otVocab)
    axisSummary(values$otVocab$axis)
  })

  output$otVocabPlot <- renderPlotly({
    req(values$otVocab, input$otVocabMetric)
    vocabPlot()
  })

  output$otVocabTable <- renderDT(server = FALSE, {
    req(values$otVocab)
    DTformat(
      values$otVocab$table,
      size = "100%",
      filename = "VocabularyOverTime",
      left = 1,
      numeric = 2:ncol(values$otVocab$table),
      round = 2,
      filter = "none"
    )
  })

  vocabPlot <- function() {
    overTimeVocabPlot(values$otVocab$table, input$otVocabMetric)
  }

  observeEvent(input$otVocabExport, {
    req(values$otVocab)
    exportPlots(list(vocabPlot()), "VocabularyOverTime")
  })

  observeEvent(input$otVocabReport, {
    if (is.null(values$otVocab)) {
      popUp(type = "error")
      return()
    }
    addToReport(
      list(values$otVocab$table),
      list(vocabPlot()),
      "VocabularyOverTime",
      "Vocabulary over Time",
      ai = values$otVocabGemini
    )
  })

  ## Sentiment over Time ----
  output$otSentLexicon <- renderUI({
    if (identical(values$language, "english")) {
      selectInput(
        inputId = "otSentLexiconModel",
        label = "Select lexicon:",
        choices = c("huliu", "loughran_mcdonald", "nrc"),
        selected = "huliu"
      )
    }
  })

  observeEvent(input$otSentRun, {
    req(values$dfTag)
    axis <- overTimeAxis(input$otSentPeriods)
    if (is.null(axis)) {
      return()
    }
    lexicon <- if (is.null(input$otSentLexiconModel)) "huliu" else input$otSentLexiconModel
    res <- tryCatch(
      withProgress(message = "Sentiment over Time...", value = 0.5, {
        overTimeSentiment(
          overTimeData(),
          axis,
          language = values$language,
          lexicon_model = lexicon
        )
      }),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 10)
        NULL
      }
    )
    if (is.null(res)) {
      return()
    }
    res$axis <- axis
    values$otSentGemini <- NULL # a new run makes the previous interpretation stale
    values$otSent <- res
  })

  output$otSentSummary <- renderUI({
    req(values$otSent)
    axisSummary(values$otSent$axis)
  })

  sentPlots <- function() {
    res <- values$otSent
    plots <- list(
      overTimePolarityPlot(res$periods, input$otSentStat),
      overTimeClassesPlot(res$classes)
    )
    if (nrow(res$emotions) > 0) {
      plots <- c(plots, list(overTimeEmotionPlot(res$emotions, input$otSentEmotionValue)))
    }
    plots
  }

  output$otSentPolarityPlot <- renderPlotly({
    req(values$otSent, input$otSentStat)
    overTimePolarityPlot(values$otSent$periods, input$otSentStat)
  })

  output$otSentClassesPlot <- renderPlotly({
    req(values$otSent)
    overTimeClassesPlot(values$otSent$classes)
  })

  output$otSentEmotionNote <- renderUI({
    req(values$otSent)
    if (!is.null(values$otSent$emotion_note)) {
      div(
        style = "text-align: center; color: #856404; background: #fff3cd; padding: 8px; border-radius: 4px; margin: 0 40px 10px;",
        icon("triangle-exclamation"),
        values$otSent$emotion_note
      )
    }
  })

  output$otSentEmotionPlot <- renderPlotly({
    req(values$otSent, nrow(values$otSent$emotions) > 0, input$otSentEmotionValue)
    overTimeEmotionPlot(values$otSent$emotions, input$otSentEmotionValue)
  })

  output$otSentTable <- renderDT(server = FALSE, {
    req(values$otSent)
    DTformat(
      values$otSent$periods,
      size = "100%",
      filename = "SentimentOverTime",
      left = 1,
      numeric = 2:ncol(values$otSent$periods),
      round = 3,
      filter = "none"
    )
  })

  output$otSentEmotionTable <- renderDT(server = FALSE, {
    req(values$otSent, nrow(values$otSent$emotions) > 0)
    DTformat(
      values$otSent$emotions,
      size = "100%",
      filename = "EmotionsOverTime",
      left = 1:2,
      numeric = 3:4,
      round = 2
    )
  })

  observeEvent(input$otSentExport, {
    req(values$otSent)
    exportPlots(sentPlots(), "SentimentOverTime")
  })

  observeEvent(input$otSentReport, {
    if (is.null(values$otSent)) {
      popUp(type = "error")
      return()
    }
    list_df <- list(values$otSent$periods)
    if (nrow(values$otSent$emotions) > 0) {
      list_df <- c(list_df, list(values$otSent$emotions))
    }
    addToReport(list_df, sentPlots(), "SentimentOverTime", "Sentiment over Time", ai = values$otSentGemini)
  })

  ## Keyness over Time ----
  observeEvent(input$otKeyRun, {
    req(values$dfTag)
    axis <- overTimeAxis(input$otKeyPeriods)
    if (is.null(axis)) {
      return()
    }
    data <- overTimeData()
    upos <- intersect(
      LemmaSelection(data) %>%
        dplyr::filter(docSelected) %>%
        dplyr::distinct(upos) %>%
        dplyr::pull(upos),
      keynessTwoCorpusUpos
    )
    if (length(upos) == 0) {
      showNotification("Error: No valid PoS Tag selected.", type = "error", duration = 10)
      return()
    }
    res <- withProgress(message = "Keyness over Time...", value = 0.5, {
      overTimeKeyness(
        data,
        axis,
        mode = input$otKeyMode,
        N = input$otKeyN,
        min.char = input$otKeyMinChar,
        upos_list = upos,
        term = values$generalTerm,
        correction = input$otKeyCorrection,
        top_n = input$otKeyTopN
      )
    })
    res$axis <- axis
    res$top_n <- input$otKeyTopN
    values$otKeyGemini <- NULL # a new run makes the previous interpretation stale
    values$otKey <- res
    if (nrow(res$keyness) == 0) {
      msg <- if (nrow(axis$periods) < 2) {
        "The axis has a single period, so there is nothing to compare it with."
      } else {
        paste0(
          nrow(res$shape), " periods were compared, but no term reached significance in any of them. ",
          if (res$correction == "bonferroni") "Bonferroni is strict on small periods. " else "",
          "Fewer, larger periods usually help."
        )
      }
      showNotification(msg, type = "warning", duration = 15)
    }
  })

  output$otKeySummary <- renderUI({
    req(values$otKey)
    res <- values$otKey
    line <- paste0(
      overTimeAxisSummary(res$axis),
      " \u00b7 ",
      if (res$mode == "previous") "each period against the one before it" else "each period against the rest of the corpus",
      if (!is.null(res$first_period)) paste0(" \u00b7 \"", res$first_period, "\" has nothing before it and is not compared") else ""
    )
    tagList(
      div(style = "text-align: center; color: #666; margin-bottom: 10px;", icon("clock"), line),
      if (length(res$thin) > 0) {
        div(
          style = "text-align: center; color: #856404; background: #fff3cd; padding: 8px; border-radius: 4px; margin: 0 40px 10px;",
          icon("triangle-exclamation"),
          paste0(
            "Period(s) ", paste0("\"", res$thin, "\"", collapse = ", "),
            " hold fewer than ", overTimeThinDocs,
            " documents: their keyness stands on very little text, and the significance stars do not say so."
          )
        )
      }
    )
  })

  keyPlots <- function() {
    list(
      overTimeTrajectoryPlot(values$otKey, input$otKeyNwords),
      overTimeKeynessHeatmap(values$otKey, values$otKey$top_n)
    )
  }

  output$otKeyTrajectoryPlot <- renderPlotly({
    req(values$otKey, nrow(values$otKey$keyness) > 0, input$otKeyNwords)
    overTimeTrajectoryPlot(values$otKey, input$otKeyNwords)
  })

  output$otKeyHeatmap <- renderPlotly({
    req(values$otKey, nrow(values$otKey$keyness) > 0)
    overTimeKeynessHeatmap(values$otKey, values$otKey$top_n)
  })

  output$otKeyTable <- renderDT(server = FALSE, {
    req(values$otKey, nrow(values$otKey$keyness) > 0)
    k <- values$otKey$keyness
    DTformat(
      k,
      size = "100%",
      filename = "KeynessOverTime",
      left = 1:5,
      numeric = which(vapply(k, is.numeric, logical(1))),
      round = 3
    )
  })

  output$otKeyShapeTable <- renderDT(server = FALSE, {
    req(values$otKey)
    DTformat(
      values$otKey$shape,
      size = "100%",
      filename = "KeynessOverTimePeriods",
      left = 1:2,
      filter = "none",
      round = 0
    )
  })

  observeEvent(input$otKeyExport, {
    req(values$otKey, nrow(values$otKey$keyness) > 0)
    exportPlots(keyPlots(), "KeynessOverTime")
  })

  observeEvent(input$otKeyReport, {
    if (is.null(values$otKey) || nrow(values$otKey$keyness) == 0) {
      popUp(type = "error")
      return()
    }
    addToReport(
      list(values$otKey$shape, values$otKey$keyness),
      keyPlots(),
      "KeynessOverTime",
      "Keyness over Time",
      ai = values$otKeyGemini
    )
  })

  ## Thematic Evolution ----
  observeEvent(input$otEvoRun, {
    req(values$dfTag)
    axis <- overTimeAxis(max(2, input$otEvoPeriods))
    if (is.null(axis)) {
      return()
    }
    res <- tryCatch(
      withProgress(message = "Thematic Evolution...", value = 0.5, {
        thematicEvolution(
          overTimeData(),
          axis,
          term = values$generalTerm,
          n_terms = input$otEvoNTerms,
          min_freq = input$otEvoMinFreq,
          n_label_terms = input$otEvoNLabel,
          alpha = input$otEvoAlpha,
          theta = input$otEvoTheta,
          top_k = input$otEvoTopK,
          seed = values$random_seed
        )
      }),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 12)
        NULL
      }
    )
    if (is.null(res)) {
      return()
    }
    res$axis <- axis
    values$otEvoGemini <- NULL # a new run makes the previous interpretation stale
    values$otEvo <- res
  })

  output$otEvoSummary <- renderUI({
    req(values$otEvo)
    res <- values$otEvo
    line1 <- paste0(
      nrow(res$themes), " themes across ", length(res$periods), " periods \u00b7 ",
      res$n_retained, " of ", res$n_candidates, " possible lineages kept \u00b7 \u03b1 = ", res$alpha
    )
    line2 <- if (!is.na(res$theta_percentile)) {
      paste0(
        "\u03b8 = ", res$theta, " is the ", round(res$theta_percentile), "th percentile of this corpus's lineage strengths ",
        "(the paper's 0.10 was the 25th of its own corpus): treat it as a starting point, not as a constant."
      )
    }
    line3 <- if (res$single_transition) {
      "With two periods there is one transition, so every pathway has length 2. Raise Periods to make the pathways informative."
    }
    line4 <- if (length(res$empty) > 0) {
      paste0(
        "No thematic map for: ", paste(res$empty, collapse = ", "), ".",
        if (length(res$failed) > 0) paste0(" Error: ", paste0(names(res$failed), ": ", res$failed, collapse = "; ")) else ""
      )
    }
    div(
      style = "text-align: center; color: #666; margin-bottom: 10px;",
      div(icon("clock"), overTimeAxisSummary(res$axis)),
      div(line1),
      if (!is.null(line2)) div(style = "font-size: 12px;", line2),
      if (!is.null(line3)) div(style = "font-size: 12px; color: #856404;", line3),
      if (!is.null(line4)) div(style = "font-size: 12px; color: #856404;", line4)
    )
  })

  output$otEvoSankey <- renderPlotly({
    req(values$otEvo)
    teSankeyPlot(values$otEvo)
  })

  evoTable <- function(df, filename, digits = 3) {
    DTformat(
      df,
      size = "100%",
      filename = filename,
      left = which(!vapply(df, is.numeric, logical(1))),
      numeric = which(vapply(df, is.double, logical(1))),
      round = digits
    )
  }

  output$otEvoThemes <- renderDT(server = FALSE, {
    req(values$otEvo)
    evoTable(values$otEvo$themes %>% dplyr::select(-node_id, -order), "ThematicEvolutionThemes")
  })

  output$otEvoLineages <- renderDT(server = FALSE, {
    req(values$otEvo)
    evoTable(values$otEvo$lineages %>% dplyr::select(-source_id, -target_id), "ThematicEvolutionLineages")
  })

  output$otEvoPathways <- renderDT(server = FALSE, {
    req(values$otEvo)
    evoTable(values$otEvo$pathways, "ThematicEvolutionPathways")
  })

  output$otEvoCandidates <- renderDT(server = FALSE, {
    req(values$otEvo)
    evoTable(values$otEvo$candidates, "ThematicEvolutionCandidates")
  })

  output$otEvoMapPeriodUI <- renderUI({
    req(values$otEvo)
    selectInput("otEvoMapPeriod", "Period:", choices = values$otEvo$periods, width = "250px")
  })

  output$otEvoNetPeriodUI <- renderUI({
    req(values$otEvo)
    selectInput("otEvoNetPeriod", "Period:", choices = values$otEvo$periods, width = "250px")
  })

  output$otEvoMap <- renderPlotly({
    req(values$otEvo, input$otEvoMapPeriod %in% values$otEvo$periods)
    plotTM(values$otEvo$maps[[input$otEvoMapPeriod]]$df, size = 0.5)
  })

  output$otEvoNet <- renderVisNetwork({
    req(values$otEvo, input$otEvoNetPeriod %in% values$otEvo$periods)
    m <- values$otEvo$maps[[input$otEvoNetPeriod]]
    net2vis(nodes = m$net$nodes, edges = m$net$edges, click = FALSE, noOverlap = TRUE)
  })

  observeEvent(input$otEvoExport, {
    req(values$otEvo)
    exportPlots(list(teSankeyPlot(values$otEvo)), "ThematicEvolution")
  })

  observeEvent(input$otEvoReport, {
    if (is.null(values$otEvo)) {
      popUp(type = "error")
      return()
    }
    res <- values$otEvo
    addToReport(
      list(
        res$themes %>% dplyr::select(-node_id, -order),
        res$lineages %>% dplyr::select(-source_id, -target_id),
        res$pathways
      ),
      list(teSankeyPlot(res)),
      "ThematicEvolution",
      "Thematic Evolution",
      ai = values$otEvoGemini
    )
  })
}
