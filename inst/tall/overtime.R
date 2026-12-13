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
          overTimeInfoTab(infoTexts$overtime)
        )
      )
    )
  )

  list(vocabulary = vocabulary, sentiment = sentiment)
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

  addToReport <- function(list_df, plots, sheetname, title) {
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
  observeEvent(input$otVocabRun, {
    req(values$dfTag)
    axis <- overTimeAxis(input$otVocabPeriods)
    if (is.null(axis)) {
      return()
    }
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
      "Vocabulary over Time"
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
    addToReport(list_df, sentPlots(), "SentimentOverTime", "Sentiment over Time")
  })
}
