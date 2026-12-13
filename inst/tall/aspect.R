## ASPECT SENTIMENT UI ----

aspectUI <- function() {
  tabItem(
    tabName = "d_aspect",
    fluidPage(
      overTimeHeader(
        "Aspect Sentiment",
        "comments",
        "aspect",
        list(
          div(
            class = "config-section",
            div(class = "config-section-header", icon("gear"), "Main Configuration"),
            uiOutput("aspectLexicon"),
            numericInput("aspectN", "Aspects:", value = 20, min = 1, max = 200, step = 1),
            textInput("aspectUser", "Also include (optional):", value = "", placeholder = "e.g. wifi, parking"),
            helpText("Nouns separated by commas or semicolons, added when an opinion is linked to them.")
          )
        )
      ),
      fluidRow(column(12, uiOutput("aspectSummaryLine"))),
      fluidRow(
        tabsetPanel(
          type = "tabs",
          tabPanel(
            title = "Aspects",
            icon = icon("chart-bar"),
            br(),
            overTimeSpinner(plotlyOutput("aspectPlot", height = "75vh", width = "95%"))
          ),
          tabPanel(title = "Table", icon = icon("table"), br(), overTimeSpinner(DT::DTOutput("aspectTable"))),
          tabPanel(
            title = "Detail",
            icon = icon("magnifying-glass"),
            br(),
            fluidRow(
              column(4, uiOutput("aspectPickUI")),
              column(8, uiOutput("aspectStats"))
            ),
            fluidRow(
              column(6, plotlyOutput("aspectPosPlot", height = "45vh")),
              column(6, plotlyOutput("aspectNegPlot", height = "45vh"))
            ),
            br(),
            DT::DTOutput("aspectSentences")
          ),
          tabPanel(title = "Pairs", icon = icon("table"), br(), overTimeSpinner(DT::DTOutput("aspectPairs"))),
          tabPanel(title = "Occurrences", icon = icon("list"), br(), overTimeSpinner(DT::DTOutput("aspectOccurrences"))),
          overTimeAITab("aspect"),
          overTimeInfoTab(infoTexts$aspectsentiment)
        )
      )
    )
  )
}

## ASPECT SENTIMENT SERVER ----

aspectServer <- function(input, output, session, values) {
  output$aspectLexicon <- renderUI({
    if (identical(values$language, "english")) {
      selectInput(
        "aspectLexiconModel", "Select lexicon:",
        choices = c("Hu & Liu" = "huliu", "Loughran-McDonald" = "loughran_mcdonald", "NRC" = "nrc"),
        selected = "huliu"
      )
    }
  })

  observeEvent(input$aspectRun, {
    req(values$dfTag)
    lexicon <- if (is.null(input$aspectLexiconModel)) "huliu" else input$aspectLexiconModel
    user <- unlist(strsplit(input$aspectUser, "[,;]"))
    res <- tryCatch(
      withProgress(message = "Aspect Sentiment...", value = 0.5, {
        aspectSentiment(
          backToOriginalGroups(values$dfTag),
          language = values$language,
          lexicon_model = lexicon,
          term = values$generalTerm,
          n_aspects = input$aspectN,
          user_aspects = user
        )
      }),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 12)
        NULL
      }
    )
    values$aspectGemini <- NULL # a new run makes the previous interpretation stale
    values$aspectSent <- res
  })

  output$aspectSummaryLine <- renderUI({
    req(values$aspectSent)
    a <- values$aspectSent
    txt <- paste0(
      nrow(a$aspects), " aspects · ", sum(a$aspects$opinions), " opinions in ",
      length(unique(a$occurrences$doc_id)), " documents"
    )
    if (length(a$missing) > 0) {
      txt <- paste0(
        txt, " · not found with an opinion: ", paste(a$missing, collapse = ", "),
        " (a compound counts once it is a multi-word)"
      )
    }
    div(style = "text-align: center; color: #666; margin-bottom: 10px;", txt)
  })

  output$aspectPlot <- renderPlotly({
    req(values$aspectSent)
    aspectBarPlot(values$aspectSent$aspects)
  })

  aspectLabels <- function(df) {
    dplyr::rename(df, dplyr::any_of(c(
      Aspect = "aspect", Mentions = "mentions", Documents = "documents",
      Opinions = "opinions", Positive = "positive", Negative = "negative",
      "Net score" = "score", "Top positive words" = "top_positive",
      "Top negative words" = "top_negative", Opinion = "opinion",
      Polarity = "polarity", Count = "n", Negated = "negated", Link = "rule",
      "Aspect token" = "aspect_token", "Opinion token" = "opinion_token",
      Sentence = "sentence"
    )))
  }

  output$aspectTable <- renderDT(server = FALSE, {
    req(values$aspectSent)
    df <- aspectLabels(values$aspectSent$aspects)
    DTformat(df, size = "100%", filename = "AspectSentiment", left = 1,
             numeric = which(names(df) == "Net score"), round = 2)
  })

  output$aspectPairs <- renderDT(server = FALSE, {
    req(values$aspectSent)
    DTformat(aspectLabels(values$aspectSent$pairs), size = "100%", filename = "AspectPairs", left = 1:2)
  })

  output$aspectOccurrences <- renderDT(server = FALSE, {
    req(values$aspectSent)
    DTformat(aspectLabels(values$aspectSent$occurrences), size = "100%", filename = "AspectOccurrences", left = 1:7)
  })

  output$aspectPickUI <- renderUI({
    req(values$aspectSent)
    selectInput("aspectPick", "Aspect:", choices = values$aspectSent$aspects$aspect)
  })

  output$aspectStats <- renderUI({
    req(values$aspectSent, input$aspectPick)
    a <- values$aspectSent$aspects[values$aspectSent$aspects$aspect == input$aspectPick, ]
    req(nrow(a) == 1)
    div(
      style = "padding-top: 30px; color: #444;",
      paste0(
        a$mentions, " mentions · ", a$opinions, " opinions in ", a$documents, " documents · ",
        a$positive, " positive, ", a$negative, " negative · net score ",
        if (is.na(a$score)) "—" else formatC(a$score, format = "f", digits = 2)
      )
    )
  })

  output$aspectPosPlot <- renderPlotly({
    req(values$aspectSent, input$aspectPick)
    aspectOpinionPlot(values$aspectSent$pairs, input$aspectPick, TRUE)
  })

  output$aspectNegPlot <- renderPlotly({
    req(values$aspectSent, input$aspectPick)
    aspectOpinionPlot(values$aspectSent$pairs, input$aspectPick, FALSE)
  })

  output$aspect_GeminiUI <- renderUI({
    values$gemini_model_parameters <- geminiParameterPrompt(values, input$sidebarmenu, input)
    geminiOutput(title = "", content = values$aspectGemini, values)
  })

  output$aspectSentences <- renderDT(server = FALSE, {
    req(values$aspectSent, input$aspectPick)
    occ <- values$aspectSent$occurrences[values$aspectSent$occurrences$aspect == input$aspectPick, ]
    ## doc ids open the text with the aspect highlighted: a multiword aspect
    ## as written, a single noun on the analysis term
    q <- list(
      query = input$aspectPick,
      term = if (grepl("[[:space:]_]", input$aspectPick)) "token" else values$generalTerm
    )
    isolate(values$docReaderQueries$aspectSentences <- q)
    df <- data.frame(
      doc_id = occ$doc_id,
      Opinion = occ$opinion,
      Polarity = ifelse(occ$polarity > 0, "positive", "negative"),
      Sentence = occ$sentence
    )
    DTformat(df, size = "100%", filename = paste0("aspect_", input$aspectPick), left = 1:4)
  })

  observeEvent(input$aspectExport, {
    req(values$aspectSent)
    file <- destFolder(paste0("AspectSentiment-", sys.time(), ".png"), values$wdTall)
    plot2png(aspectBarPlot(values$aspectSent$aspects), filename = file, type = "plotly",
             dpi = values$dpi, height = values$h)
    popUp(title = "Saved in your working folder", type = "saved")
  })

  observeEvent(input$aspectReport, {
    if (is.null(values$aspectSent)) {
      popUp(type = "error")
      return()
    }
    a <- values$aspectSent
    list_df <- list(aspectLabels(a$aspects), aspectLabels(a$pairs), aspectLabels(a$occurrences), a$doc_aspects)
    if (!is.null(values$aspectGemini) && !identical(values$aspectGemini, "\u231b Thinking...")) {
      list_df <- c(list(string_to_sentence_df(values$aspectGemini)), list_df)
    }
    res <- addDataScreenWb(
      list_df,
      wb = values$wb,
      sheetname = "AspectSentiment"
    )
    owd <- setwd(tempdir())
    on.exit(setwd(owd))
    file <- plot2png(aspectBarPlot(a$aspects), filename = "AspectSentiment.png", type = "plotly",
                     dpi = values$report_dpi, height = values$h)
    values$list_file <- rbind(values$list_file, c(sheetname = res$sheetname, file, res$col))
    popUp(title = "Aspect Sentiment", type = "success")
    values$myChoices <- sheets(values$wb)
  })
}
