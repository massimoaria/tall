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

  list(vocabulary = vocabulary)
}

## OVER TIME SERVER ----

overTimeServer <- function(input, output, session, values) {
  ## The period axis, or NULL after telling the user why there is none.
  overTimeAxis <- function(nPeriods) {
    tryCatch(
      overTimePeriods(values$dfTag, values$timeVariable, nPeriods),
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
      table = overTimeVocabulary(values$dfTag, axis)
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
}
