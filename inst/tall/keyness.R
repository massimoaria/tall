## Keyness Analysis UI ----

keynessUI <- function() {
  tabItem(
    tabName = "keyness",
    fluidPage(
      fluidRow(
        column(
          8,
          h2(icon("key"), strong("Keyness Analysis"), style = "color: #4F7942; text-align: center; margin-bottom: 20px;")
        ),
        div(
          title = t_run,
          column(
            1,
            do.call(
              "actionButton",
              c(
                run_bttn,
                list(
                  inputId = "run_keyness"
                )
              )
            )
          )
        ),
        div(
          title = t_export,
          column(
            1,
            do.call(
              "actionButton",
              c(
                export_bttn,
                list(
                  inputId = "keynessExport"
                )
              )
            )
          )
        ),
        div(
          title = t_report,
          column(
            1,
            do.call(
              "actionButton",
              c(
                report_bttn,
                list(
                  inputId = "keynessReport"
                )
              )
            )
          )
        ),
        div(
          column(
            1,
            dropdown(
              h4(strong("Options: ")),
              br(),

              # Main Configuration
              div(
                class = "config-section",
                div(
                  class = "config-section-header",
                  icon("gear"),
                  "Main Configuration"
                ),
                selectInput(
                  inputId = "keyness_approach",
                  label = "Analysis Approach:",
                  choices = c(
                    "Reference Corpus" = "reference_corpus",
                    "Two Corpus Comparison" = "two_corpus"
                  ),
                  selected = "reference_corpus"
                ),
                conditionalPanel(
                  condition = "input.keyness_approach == 'two_corpus'",
                  uiOutput("keyness_group_warning")
                ),
                numericInput(
                  inputId = "keyness_n",
                  label = "Max Number of Terms:",
                  value = 1000,
                  min = 100,
                  max = 10000,
                  step = 100
                ),
                numericInput(
                  inputId = "keyness_minchar",
                  label = "Min Character Length:",
                  value = 3,
                  min = 1,
                  max = 10,
                  step = 1
                ),
                selectInput(
                  inputId = "keyness_measure",
                  label = "Keyness Measure:",
                  choices = c(
                    "G2" = "G2",
                    "LogOddsRatio" = "LogOddsRatio",
                    "Phi" = "phi",
                    "Delta P" = "DeltaP"
                  ),
                  selected = "G2"
                ),
                selectInput(
                  inputId = "keyness_correction",
                  label = "Significance Correction:",
                  choices = c(
                    "Bonferroni (p \u00d7 n)" = "bonferroni",
                    "TALL classic (p / n)" = "classic"
                  ),
                  selected = "bonferroni"
                ),
                helpText(
                  "Only which terms are kept, and their stars, change: G2 and the ranking do not. ",
                  "Bonferroni multiplies p by the number of terms; ",
                  "'TALL classic' divides it, as earlier versions did, and keeps far more terms."
                )
                # ,
                # checkboxGroupInput(
                #   inputId = "keyness_upos",
                #   label = "POS Tags:",
                #   choices = c("NOUN", "VERB", "ADJ", "ADV"),
                #   selected = c("NOUN", "VERB"),
                #   inline = FALSE
                # )
              ),
              # Graphical Parameters Section
              tags$details(
                class = "advanced-section",
                tags$summary(
                  div(
                    class = "params-section-header",
                    style = "display: flex; justify-content: space-between; align-items: center;",
                    div(
                      icon("eye"),
                      " Graphical Parameters"
                    ),
                    icon(
                      "chevron-down",
                      style = "font-size: 12px;"
                    )
                  )
                ),
                div(
                  style = "margin-top: 10px;",
                  h4("Bar Plot:"),
                  numericInput(
                    "Keyness_Nbarplot",
                    label = "N. of Words",
                    value = 10,
                    min = 1,
                    max = 20,
                    step = 1
                  )
                ),
                div(
                  style = "margin-top: 10px;",
                  h4("Wordcloud:"),
                  fluidRow(
                    column(
                      6,
                      numericInput(
                        "Keyness_Nwc",
                        label = "N. of Words",
                        value = 50,
                        min = 10,
                        step = 1,
                        max = 200
                      )
                    ),
                    column(
                      6,
                      numericInput(
                        "Keyness_size",
                        label = "Label Size",
                        value = 100,
                        min = 10,
                        step = 1,
                        max = 200
                      )
                    )
                  )
                ),
                div(
                  style = "margin-top: 10px;",
                  h4("Frequency Context:"),
                  fluidRow(
                    column(
                      6,
                      numericInput(
                        "Keyness_freq_words",
                        label = "N. of Words",
                        value = 20,
                        min = 1,
                        step = 1,
                        max = 100
                      )
                    ),
                    column(
                      6,
                      numericInput(
                        "Keyness_label_spacing",
                        label = "Label spacing",
                        value = 0.15,
                        min = 0,
                        step = 0.01,
                        max = 1
                      )
                    )
                  )
                )
              ),
              style = "gradient",
              right = TRUE,
              animate = TRUE,
              circle = TRUE,
              tooltip = tooltipOptions(title = "Options"),
              icon = icon("sliders", lib = "font-awesome"),
              width = "300px"
            )
          ),
          style = style_opt
        )
      ),
      fluidRow(
        tabsetPanel(
          type = "tabs",

          tabPanel(
            br(),
            title = "Plot",
            icon = icon("chart-column"),

            shinycssloaders::withSpinner(
              plotlyOutput(
                outputId = "keyness_barplot_plotly",
                height = "75vh",
                width = "95.0%"
              ),
              color = getOption("spinner.color", default = "#4F7942")
            )
          ),
          tabPanel(
            br(),
            title = "WordCloud",
            icon = icon("cloud"),
            # Use renderUI to dynamically create wordcloud containers
            fluidRow(
              conditionalPanel(
                condition = "input.keyness_approach == 'reference_corpus'",
                h4(
                  "Target Corpus: High Keyness Words",
                  align = "center",
                  style = "color: #4F7942; margin-bottom: 20px;"
                )
              ),
              shinycssloaders::withSpinner(
                plotOutput(
                  outputId = "keyness_wordcloud_plot",
                  height = "600px",
                  width = "100%"
                ),
                color = getOption("spinner.color", default = "#4F7942")
              )
            )
          ),
          tabPanel(
            br(),
            title = "Frequency Context Plot",
            icon = icon("chart-line"),
            conditionalPanel(
              condition = "input.keyness_approach == 'reference_corpus'",
              shinycssloaders::withSpinner(
                plotlyOutput(
                  outputId = "keyness_frequency_plotly",
                  height = "80vh",
                  width = "95.0%"
                ),
                color = getOption("spinner.color", default = "#4F7942")
              )
            ),
            conditionalPanel(
              condition = "input.keyness_approach == 'two_corpus'",
              div(
                style = "padding: 50px; text-align: center;",
                h4(
                  "Frequency Context Plot is only available for Reference Corpus approach"
                ),
                p(
                  "This plot compares your corpus against a general reference corpus.",
                  style = "color: #666; margin-top: 20px;"
                )
              )
            )
          ),
          tabPanel(
            title = "Table",
            icon = icon("table"),
            br(),
            shinycssloaders::withSpinner(
              DT::DTOutput("keyness_table"),
              color = getOption("spinner.color", default = "#4F7942")
            ),
            align = "center"
          ),
          tabPanel(
            title = "Info & References",
            icon = icon("circle-info"),
            br(),
            fluidPage(
              fluidRow(
                column(1),
                column(
                  10,
                  div(
                    style = "padding: 30px; background: white; border-radius: 8px;
                         box-shadow: 0 2px 4px rgba(0,0,0,0.05); margin-top: 20px;",
                    HTML(infoTexts$keyness)
                  )
                ),
                column(1)
              )
            )
          )
        )
      )
    )
  )
}

## PoS tags compared in the two-corpus keyness (also used by Keyness over Time)
keynessTwoCorpusUpos <- c(
  "ADJ",
  "ADP",
  "ADV",
  "AUX",
  "CCONJ",
  "DET",
  "EMAIL",
  "EMOJI",
  "HASH",
  "INTJ",
  "IP_ADDRESS",
  "MENTION",
  "MULTIWORD",
  "NOUN",
  "NUM",
  "PRON",
  "PROPN",
  "PUNCT",
  "SCONJ",
  "SYM",
  "TO_REMOVE",
  "URL",
  "VERB"
)

## Keyness Analysis Server ----

keynessServer <- function(input, output, session, values) {
  # Reactive counter to force re-rendering
  render_counter <- reactiveVal(0)

  # Check if keyness_group exists when two_corpus approach is selected
  output$keyness_group_warning <- renderUI({
    req(input$keyness_approach == "two_corpus")

    if (!"keyness_group" %in% names(values$dfTag)) {
      div(
        style = "padding: 10px; background-color: #fff3cd; border: 1px solid #ffc107;
                 border-radius: 4px; margin: 10px 0;",
        icon("exclamation-triangle", style = "color: #856404;"),
        span(
          style = "color: #856404; margin-left: 5px;",
          strong("Warning:"),
          " The 'keyness_group' variable is not defined. Please define it in the Feature Roles menu before running the analysis."
        )
      )
    }
  })

  # Keyness Analysis
  keyness_results <- eventReactive(
    input$run_keyness,
    {
      # Get approach
      approach <- input$keyness_approach

      available_upos <- LemmaSelection(values$dfTag) %>%
        dplyr::filter(docSelected) %>%
        distinct(upos) %>%
        pull(upos)

      if (approach == "reference_corpus") {
        upos <- intersect(
          available_upos,
          c("NOUN", "VERB", "ADJ", "ADV")
        )
      } else {
        upos <- intersect(available_upos, keynessTwoCorpusUpos)
      }

      # Increment counter to force re-rendering
      render_counter(render_counter() + 1)

      # Check if keyness_group exists for two_corpus approach
      if (
        approach == "two_corpus" && !"keyness_group" %in% names(values$dfTag)
      ) {
        showNotification(
          "Error: 'keyness_group' variable not found. Please define it in Feature Roles menu.",
          type = "error",
          duration = 10
        )
        return(NULL)
      }

      # The document filter can leave one of the two groups empty
      if (approach == "two_corpus") {
        groups_left <- values$dfTag %>%
          dplyr::filter(docSelected, !is.na(keyness_group)) %>%
          dplyr::distinct(keyness_group) %>%
          dplyr::pull(keyness_group)
        if (!all(c(1, 2) %in% groups_left)) {
          showNotification(
            "Error: with the current document filter, one of the two keyness groups has no documents.",
            type = "error",
            duration = 10
          )
          return(NULL)
        }
      }

      if (length(upos) == 0) {
        showNotification(
          "Error: No valid PoS Tag selected.",
          type = "error",
          duration = 10
        )
        return(NULL)
      }

      withProgress(message = 'Running Keyness Analysis...', value = 0, {
        incProgress(0.3, detail = "Calculating frequencies...")

        # Run keyness analysis with selected approach
        results <- tall_keyness_analysis(
          dfTag = values$dfTag %>% dplyr::filter(docSelected),
          approach = approach,
          language = values$language,
          N = input$keyness_n,
          min.char = input$keyness_minchar,
          upos_list = upos,
          term = ifelse(
            approach == "reference_corpus",
            "token",
            values$generalTerm
          ),
          correction = if (is.null(input$keyness_correction)) {
            "bonferroni"
          } else {
            input$keyness_correction
          }
        )

        # No significant term is a result, not an error: say so instead of
        # letting the plots and the word cloud fail on an empty table
        if (nrow(results$results) == 0) {
          showNotification(keynessEmptyMessage(values$dfTag, approach, results$correction), type = "warning", duration = 20)
          values$keyness_results <- NULL
          return(NULL)
        }

        incProgress(0.7, detail = "Generating plots...")
        if (is.null(input$keyness_measure)) {
          measure = "G2"
        } else {
          measure = input$keyness_measure
        }
        if (is.null(input$Keyness_Nbarplot)) {
          Nbarplot = 10
        } else {
          Nbarplot = input$Keyness_Nbarplot
        }

        # Generate bar plot with approach parameter
        results <- c(
          results,
          plot_tall_keyness(
            results$results,
            measure = measure,
            N = Nbarplot,
            approach = approach
          )
        )

        # Generate frequency context plot only for reference_corpus approach
        if (approach == "reference_corpus") {
          plot_frequency <- frequency_context_analysis(
            results$results,
            top_n = input$Keyness_freq_words,
            g2_threshold = quantile(results$results$G2, 0.95),
            label_spacing = input$Keyness_label_spacing
          )

          results <- c(
            results,
            plot_frequency
          )
        }

        if (is.null(input$Keyness_Nwc)) {
          Nwc = 100
        } else {
          Nwc = input$Keyness_Nwc
        }

        # Generate wordcloud(s) based on approach
        if (approach == "reference_corpus") {
          # Single wordcloud for reference corpus approach
          data_target <- results$results %>%
            ungroup() %>%
            select(token, all_of(measure)) %>%
            arrange(desc(.data[[measure]])) %>%
            slice_head(n = Nwc) %>%
            rename(word = token, freq = all_of(measure))
          results <- c(
            results,
            wc_data = list(data_target)
          )
          set.seed(values$random_seed)
          values$keyness_wordcloud_plot <- wordcloud(
            data_target,
            shape = "circle",
            rot_per = 0.2,
            eccentricity = 1.3,
            colors = sample(colorlist(), nrow(data_target), replace = T),
            seed = values$random_seed,
            max_size = input$Keyness_size
          )
        } else if (approach == "two_corpus") {
          # For two corpus: create static wordcloud data

          # Try to split by measure sign first
          data_positive <- results$results %>%
            ungroup() %>%
            filter(.data[[measure]] > 0) %>%
            select(token, all_of(measure)) %>%
            arrange(desc(.data[[measure]])) %>%
            slice_head(n = Nwc)

          data_negative <- results$results %>%
            ungroup() %>%
            filter(.data[[measure]] < 0) %>%
            select(token, all_of(measure)) %>%
            arrange(.data[[measure]]) %>%
            slice_head(n = Nwc) %>%
            mutate(across(all_of(measure), abs))

          # Fallback: if one corpus is empty, split top/bottom
          if (nrow(data_positive) == 0 || nrow(data_negative) == 0) {
            all_data <- results$results %>%
              ungroup() %>%
              select(token, all_of(measure)) %>%
              arrange(desc(.data[[measure]]))

            half_n <- min(Nwc, ceiling(nrow(all_data) / 2))

            data_positive <- all_data %>%
              slice_head(n = half_n)

            data_negative <- all_data %>%
              slice_tail(n = half_n) %>%
              mutate(across(all_of(measure), abs))
          }

          # Prepare final data frames
          data_corpus1 <- data_positive %>%
            rename(word = token, freq = all_of(measure)) %>%
            mutate(Corpus = "Corpus 1")

          data_corpus2 <- data_negative %>%
            rename(word = token, freq = all_of(measure)) %>%
            mutate(Corpus = "Corpus 2")

          results <- c(
            results,
            wc1_data = list(data_corpus1),
            wc2_data = list(data_corpus2)
          )

          values$keyness_wordcloud_plot <- wordcloud(
            bind_rows(
              data_corpus1,
              data_corpus2
            ),
            shape = "circle",
            rot_per = 0.2,
            eccentricity = 1.3,
            colors = c("#4575B4", "#D73027"),
            seed = values$random_seed,
            max_size = input$Keyness_size * 0.7,
            facet_by = "Corpus",
            facet_ncol = 2
          )
        }

        # Format results table
        results$results <- results$results %>%
          rename(Word = token, Obs_Freq = O11, Exp_Freq = O12) %>%
          select(
            Word,
            Sig_corrected,
            Obs_Freq,
            Exp_Freq,
            ptw_target,
            ptw_ref,
            G2,
            RDF,
            RateRatio,
            OddsRatio,
            LogOddsRatio,
            phi,
            MI,
            PMI,
            DeltaP
          ) %>%
          mutate(
            G2 = round(G2, 3),
            RDF = round(RDF, 3),
            RateRatio = round(RateRatio, 3),
            OddsRatio = round(OddsRatio, 3),
            LogOddsRatio = round(LogOddsRatio, 3),
            phi = round(phi, 3),
            MI = round(MI, 3),
            PMI = round(PMI, 3),
            DeltaP = round(DeltaP, 3)
          )

        ## Two corpora: the raw frequency in each group and per 1000 tokens
        ## (comparable across groups of different size); with a reference
        ## list, the observed and expected frequencies.
        results$results <- if (approach == "two_corpus") {
          results$results %>%
            dplyr::mutate(ptw_target = round(ptw_target, 3), ptw_ref = round(ptw_ref, 3)) %>%
            dplyr::rename(
              Freq_Group1 = Obs_Freq, Freq_Group2 = Exp_Freq,
              Per1000_Group1 = ptw_target, Per1000_Group2 = ptw_ref
            )
        } else {
          results$results %>% dplyr::select(-ptw_target, -ptw_ref)
        }
      })
      values$keyness_results <- results
    },
    ignoreNULL = TRUE
  )

  # Keyness Table Output
  output$keyness_table <- DT::renderDT({
    req(keyness_results())
    DTformat(values$keyness_results$results)
  })

  # Keyness Bar Plot plotly
  output$keyness_barplot_plotly <- plotly::renderPlotly({
    req(keyness_results())
    values$keyness_results$plot_plotly_bar
  })

  output$keyness_frequency_plotly <- plotly::renderPlotly({
    req(keyness_results())
    req(input$keyness_approach == "reference_corpus")
    values$keyness_results$plot_frequency
  })

  output$keyness_wordcloud_plot <- renderPlot(
    {
      req(keyness_results())
      req(input$keyness_approach %in% c("reference_corpus", "two_corpus"))

      if (input$keyness_approach == "reference_corpus") {
        req(values$keyness_results$wc_data)
        nrowdata <- nrow(values$keyness_results$wc_data)
      } else if (input$keyness_approach == "two_corpus") {
        req(values$keyness_results$wc1_data)
        nrowdata <- nrow(values$keyness_results$wc1_data) +
          nrow(values$keyness_results$wc2_data)
      }

      if (nrowdata == 0) {
        plot.new()
        text(
          0.5,
          0.5,
          "No keywords found for Target Corpus",
          cex = 1.5,
          col = "gray"
        )
        return()
      }

      # Use wordcloud package for static plot
      tryCatch(
        {
          values$keyness_wordcloud_plot
        },
        error = function(e) {
          plot.new()
          text(
            0.5,
            0.5,
            paste("Error rendering Corpus :\n", e$message),
            cex = 1,
            col = "red"
          )
        }
      )
    },
    bg = "white"
  )

  ## Report
  observeEvent(input$keynessReport, {
    req(keyness_results())
    if (!is.null(values$keyness_results)) {
      list_df <- list(values$keyness_results$results)

      if (input$keyness_approach == "reference_corpus") {
        list_plot <- list(
          values$keyness_results$plot_ggplot_bar,
          values$keyness_wordcloud_plot,
          values$keyness_results$ggplot_frequency
        )
      } else {
        list_plot <- list(
          values$keyness_results$plot_ggplot_bar,
          values$keyness_wordcloud_plot
        )
      }
      wb <- addSheetToReport(
        list_df,
        list_plot,
        sheetname = "Keyness",
        wb = values$wb,
        dpi = values$report_dpi
      )
      values$wb <- wb
      popUp(
        title = paste0("Keyness Analysis"),
        type = "success"
      )
      values$myChoices <- sheets(values$wb)
    } else {
      popUp(type = "error")
    }
  })

  ## Export Images
  observeEvent(
    eventExpr = {
      input$keynessExport
    },
    handlerExpr = {
      req(keyness_results())
      file1 <- paste("BarPlot-", sys.time(), ".png", sep = "")
      file1 <- destFolder(file1, values$wdTall)
      ggsave(
        filename = file1,
        plot = values$keyness_results$plot_ggplot_bar,
        dpi = values$dpi,
        height = values$h,
        width = values$h * values$aspect,
        bg = "transparent"
      )
      file2 <- paste("WordCloud-", sys.time(), ".png", sep = "")
      file2 <- destFolder(file2, values$wdTall)
      ggsave(
        filename = file2,
        plot = values$keyness_wordcloud_plot,
        dpi = values$dpi,
        height = values$h,
        width = values$h * values$aspect,
        bg = "transparent"
      )
      if (input$keyness_approach == "reference_corpus") {
        file3 <- paste("FrequencyPlot-", sys.time(), ".png", sep = "")
        file3 <- destFolder(file3, values$wdTall)
        ggsave(
          filename = file3,
          plot = values$keyness_results$ggplot_frequency,
          dpi = values$dpi,
          height = values$h,
          width = values$h * values$aspect,
          bg = "transparent"
        )
      }

      popUp(title = "Saved in your working folder", type = "saved")
    }
  )
}


## Keyness Analysis Function ----

## Why a keyness run returned no term, and what to try.
keynessEmptyMessage <- function(dfTag, approach, correction) {
  corr <- if (is.null(correction) || correction == "none") "" else paste0(" with the ", tools::toTitleCase(correction), " correction")
  sizes <- ""
  if (approach == "two_corpus" && "keyness_group" %in% names(dfTag)) {
    d <- dfTag[dfTag$docSelected & !is.na(dfTag$keyness_group), c("doc_id", "keyness_group")]
    d <- d[!duplicated(d$doc_id), ]
    sizes <- paste0(
      " (Group 1: ", sum(d$keyness_group == 1), " documents, Group 2: ",
      sum(d$keyness_group == 2), " documents)"
    )
  }
  paste0(
    "No term is significantly ", if (approach == "two_corpus") "different between the two groups" else "key",
    corr, sizes, ". Try a less strict correction, a lower minimum length, or larger groups."
  )
}

tall_keyness_analysis <- function(
  dfTag,
  approach = c("reference_corpus", "two_corpus"),
  language = "english",
  N = 2000,
  min.char = 3,
  upos_list = c("NOUN", "VERB"),
  term = "token",
  correction = c("bonferroni", "classic")
) {
  # Match the approach argument
  approach <- match.arg(approach)
  correction <- match.arg(correction)

  # ============================================================================
  # APPROACH 1: REFERENCE CORPUS (original implementation)
  # Compare target corpus against a reference word frequency list
  # ============================================================================
  if (approach == "reference_corpus") {
    # Load word frequency list for the specified language
    word_frequency <- tall_load_wordlist(language = language)

    # Calculate observed frequencies by filtering and aggregating tokens
    x <- dfTag %>%
      dplyr::filter(upos %in% upos_list) %>%
      mutate(token = tolower(token)) %>%
      dplyr::group_by(token) %>%
      dplyr::summarise(n = n()) %>%
      ungroup() %>%
      dplyr::filter(nchar(token) > min.char) %>%
      slice_max(order_by = n, n = N) %>%
      rename(obsFreq = n) %>%
      as_tibble()

    # Calculate total number of words (excluding numbers and punctuation)
    total_words <- nrow(
      dfTag %>%
        dplyr::filter(!upos %in% c("NUM", "PUNCT"))
    )

    # Calculate expected frequencies based on reference corpus
    df <- word_frequency %>%
      as_tibble() %>%
      mutate(token = tolower(token)) %>%
      group_by(token) %>%
      summarise(rel_freq = sum(rel_freq, na.rm = T)) %>%
      ungroup() %>%
      mutate(expFreq = round(rel_freq * total_words, 0))

    # Create frequency table by joining observed and expected frequencies
    freq_table <- x %>%
      left_join(df, by = c("token")) %>%
      select(token, obsFreq, expFreq) %>%
      distinct() %>%
      ungroup() %>%
      # replace NA in expFreq with 1
      dplyr::mutate(
        expFreq = ifelse(is.na(expFreq), 1, expFreq)
      )
  } else if (approach == "two_corpus") {
    # ============================================================================
    # APPROACH 2: TWO CORPUS COMPARISON
    # Compare corpus 1 against corpus 2 to identify distinctive features
    # ============================================================================
    # Check if keyness_group column exists
    if (!"keyness_group" %in% names(dfTag)) {
      stop(
        "Error: dfTag must contain a 'keyness_group' column with values 1 and 2 for two-corpus comparison."
      )
    }

    # Check if keyness_group has exactly two groups (1 and 2) and remove NAs
    groups <- unique(dfTag %>% drop_na(keyness_group) %>% pull(keyness_group))
    if (!all(c(1, 2) %in% groups) || length(groups) != 2) {
      stop(
        "Error: 'keyness_group' must contain exactly two groups with values 1 and 2."
      )
    }

    # Calculate total number of tokens in each corpus (filtered by upos)
    n_tokens_corpus1 <- dfTag %>%
      dplyr::filter(keyness_group == 1 & upos %in% upos_list) %>%
      nrow()

    n_tokens_corpus2 <- dfTag %>%
      dplyr::filter(keyness_group == 2 & upos %in% upos_list) %>%
      nrow()

    # The 2x2 tables use the raw counts and the two corpus sizes: the
    # expected frequencies account for the different sizes. (Scaling corpus 2
    # to the size of corpus 1 changed the sample the tests see, so swapping
    # the groups changed which terms were significant.)
    corpus_sizes <- c(n_tokens_corpus1, n_tokens_corpus2)

    # Calculate frequencies for corpus 1
    freq_corpus1 <- dfTag %>%
      dplyr::filter(keyness_group == 1 & upos %in% upos_list) %>%
      dplyr::rename(term_col = all_of(term)) %>%
      mutate(term_col = tolower(term_col)) %>%
      dplyr::group_by(term_col) %>%
      dplyr::summarise(obsFreq = n()) %>%
      ungroup() %>%
      dplyr::filter(nchar(term_col) > min.char) %>%
      dplyr::rename(token = term_col)

    # Calculate frequencies for corpus 2
    freq_corpus2 <- dfTag %>%
      dplyr::filter(keyness_group == 2 & upos %in% upos_list) %>%
      dplyr::rename(term_col = all_of(term)) %>%
      mutate(term_col = tolower(term_col)) %>%
      dplyr::group_by(term_col) %>%
      dplyr::summarise(expFreq_raw = n()) %>%
      ungroup() %>%
      dplyr::filter(nchar(term_col) > min.char) %>%
      dplyr::rename(token = term_col) %>%
      dplyr::mutate(expFreq = expFreq_raw)

    # Join the two frequency tables
    # Keep all tokens from both corpora
    freq_table <- freq_corpus1 %>%
      full_join(freq_corpus2 %>% select(token, expFreq), by = "token") %>%
      # A term absent from one corpus has frequency 0 there (the measures
      # below guard their logarithms and ratios)
      dplyr::mutate(
        obsFreq = ifelse(is.na(obsFreq), 0, obsFreq),
        expFreq = ifelse(is.na(expFreq), 0, expFreq)
      ) %>%
      # Select top N tokens by sum of frequencies
      dplyr::mutate(total_freq = obsFreq + expFreq) %>%
      slice_max(order_by = total_freq, n = N) %>%
      select(token, obsFreq, expFreq)
  }

  # ============================================================================
  # COMMON CALCULATIONS FOR BOTH APPROACHES
  # Calculate contingency table statistics and keyness measures
  # ============================================================================

  # Column totals: the two corpus sizes when both are known (two corpora),
  # otherwise the totals of the terms compared
  if (!exists("corpus_sizes", inherits = FALSE)) {
    corpus_sizes <- c(sum(freq_table$obsFreq), sum(freq_table$expFreq))
  }

  # Calculate contingency table statistics
  stats_tb2 <- freq_table %>%
    dplyr::mutate(
      C1 = corpus_sizes[1],
      C2 = corpus_sizes[2],
      N = C1 + C2
    ) %>%
    dplyr::mutate(
      R1 = obsFreq + expFreq,
      R2 = N - R1,
      # raw counts, 0 included, treated alike in the two corpora (G2 and the
      # ratios carry their own small constants; MI and PMI are undefined at 0)
      O11 = obsFreq,
      O12 = expFreq,
      O21 = C1 - O11,
      O22 = C2 - O12,
      E11 = (R1 * C1) / N,
      E12 = (R1 * C2) / N,
      E21 = (R2 * C1) / N,
      E22 = (R2 * C2) / N
    ) %>%
    dplyr::select(-obsFreq, -expFreq)

  # Calculate association measures and keyness statistics
  assoc_tb3 <- stats_tb2 %>%
    dplyr::mutate(
      Rws = nrow(.),
      # Fisher's exact test (vectorized with mapply)
      p = mapply(function(a, b, c, d) {
        fisher.test(matrix(round(c(a, b, c, d)), ncol = 2, byrow = TRUE))$p.value
      }, O11, O12, O21, O22),
      # Per thousand word frequencies
      ptw_target = O11 / C1 * 1000,
      ptw_ref = O12 / C2 * 1000,
      # Chi-square statistic
      X2 = (O11 - E11)^2 / E11 +
        (O12 - E12)^2 / E12 +
        (O21 - E21)^2 / E21 +
        (O22 - E22)^2 / E22,
      # Keyness measures
      phi = sqrt(X2 / N),
      MI = ifelse(O11 > 0, log2(O11 / E11), NA_real_),
      t.score = (O11 - E11) / sqrt(O11),
      PMI = ifelse(O11 > 0, log2((O11 / N) / (((O11 + O12) / N) * ((O11 + O21) / N))), NA_real_),
      DeltaP = (O11 / R1) - (O21 / R2),
      LogOddsRatio = log(
        ((O11 + 0.5) * (O22 + 0.5)) / ((O12 + 0.5) * (O21 + 0.5))
      ),
      G2 = 2 *
        ((O11 + 0.001) *
          log((O11 + 0.001) / E11) +
          (O12 + 0.001) * log((O12 + 0.001) / E12) +
          O21 * log(O21 / E21) +
          O22 * log(O22 / E22)),
      # Traditional keyness measures
      RateRatio = ((O11 + 0.001) / (C1 * 1000)) / ((O12 + 0.001) / (C2 * 1000)),
      RateDifference = (O11 / (C1 * 1000)) - (O12 / (C2 * 1000)),
      DifferenceCoefficient = RateDifference /
        ((O11 / (C1 * 1000)) + (O12 / (C2 * 1000))),
      OddsRatio = ((O11 + 0.5) * (O22 + 0.5)) / ((O12 + 0.5) * (O21 + 0.5)),
      LLR = ifelse(O11 > 0, 2 * (O11 * log(O11 / E11)), 0),
      RDF = abs((O11 / C1) - (O12 / C2)),
      PDiff = abs(ptw_target - ptw_ref) / ((ptw_target + ptw_ref) / 2) * 100,
      SignedDKL = ifelse(O11 > 0, O11 * log(O11 / ((O11 + O12) / 2)), 0) -
        ifelse(O12 > 0, O12 * log(O12 / ((O11 + O12) / 2)), 0)
    ) %>%
    # Significance corrected for the number of terms tested. "classic" is
    # the p / n of earlier versions (the inverse of a Bonferroni correction,
    # so more permissive than the raw p); "bonferroni" is min(p * n, 1).
    dplyr::mutate(
      p_adj = if (correction == "bonferroni") pmin(p * Rws, 1) else p / Rws,
      Sig_corrected = dplyr::case_when(
        p_adj > .05 ~ "n.s.",
        p_adj > .01 ~ "p < .05*",
        p_adj > .001 ~ "p < .01**",
        p_adj <= .001 ~ "p < .001***",
        T ~ "N.A."
      )
    ) %>%
    # Round p-value and determine type/antitype
    dplyr::mutate(
      p = round(p, 5),
      type = ifelse(E11 > O11, "antitype", "type"),
      phi = ifelse(E11 > O11, -phi, phi),
      G2 = ifelse(E11 > O11, -G2, G2)
    ) %>%
    # Filter out non-significant results
    dplyr::filter(Sig_corrected != "n.s.") %>%
    # Arrange by G2 statistic
    dplyr::arrange(-G2) %>%
    # Remove superfluous columns
    dplyr::select(
      -any_of(c(
        "TermCoocFreq",
        "AllFreq",
        "NRows",
        "R1",
        "R2",
        "C1",
        "C2",
        "E12",
        "E21",
        "E22",
        "upp",
        "low",
        "op",
        "t.score",
        "z.score",
        "Rws",
        "p_adj"
      ))
    ) %>%
    # Relocate important columns to the front
    dplyr::relocate(any_of(c(
      "token",
      "type",
      "Sig_corrected",
      "O11",
      "O12",
      "ptw_target",
      "ptw_ref",
      "G2",
      "RDF",
      "RateRatio",
      "RateDifference",
      "DifferenceCoefficient",
      "LLR",
      "SignedDKL",
      "PDiff",
      "LogOddsRatio",
      "MI",
      "PMI",
      "phi",
      "X2",
      "OddsRatio",
      "DeltaP",
      "p",
      "E11",
      "O21",
      "O22"
    )))

  # Return results with approach information
  return(list(
    results = assoc_tb3,
    approach = approach,
    correction = correction,
    corpus1_size = if (approach == "two_corpus") n_tokens_corpus1 else NULL,
    corpus2_size = if (approach == "two_corpus") n_tokens_corpus2 else NULL
  ))
}

### Keyness Wordlist Functions ----
tall_download_wordlist <- function(
  language,
  file_dir = NULL,
  overwrite = TRUE
) {
  filename <- paste0(language, "_word_frequency.keyness")

  if (is.null(file_dir)) {
    file_dir <- paste0(homeFolder(), "/tall/language_models")
  }

  url <- file.path(
    "https://raw.githubusercontent.com/massimoaria/tall.language.models/main/word.frequency.data",
    filename
  )
  to <- file.path(file_dir, filename)
  download_failed <- FALSE
  download_message <- "OK"
  dl <- suppressWarnings(try(
    utils::download.file(url = url, destfile = to, mode = "wb"),
    silent = TRUE
  ))
  if (inherits(dl, "try-error")) {
    download_failed <- TRUE
    download_message <- as.character(dl)
  } else if (inherits(dl, "integer") && dl != 0) {
    download_failed <- TRUE
    download_message <- "Download failed. Please check internet connectivity"
  }
  if (download_failed) {
    message("Something went wrong")
    message(download_message)
  } else {
    message(sprintf("Downloading finished, model stored at '%s'", to))
  }

  return(list(
    download_failed = download_failed,
    download_message = download_message,
    file_wordlist = to
  ))
}

tall_load_wordlist <- function(
  language,
  file_dir = NULL
) {
  wordlist_path <- paste0(homeFolder(), "/tall/language_models/")
  if (!dir.exists(wordlist_path)) {
    dir.create(wordlist_path, recursive = TRUE)
  }

  filename <- paste0(language, "_word_frequency.keyness")

  file_path <- file.path(wordlist_path, filename)

  if (!file.exists(file_path)) {
    message(sprintf(
      "Wordlist for language '%s' not found locally. Downloading...",
      language
    ))
    info <- tall_download_wordlist(
      language = language,
      file_dir = file_dir,
      overwrite = FALSE
    )
    if (info$download_failed) {
      return(NULL)
    }
  }

  load(file_path)

  return(word_frequency)
}


### Keyness Plotting Function ----
plot_tall_keyness <- function(
  assoc_tb3,
  measure = "G2",
  N = 10,
  approach = "reference_corpus"
) {
  # Get top N and bottom N keywords. With fewer than 2N terms the two halves
  # would share rows (drawn twice, as doubled bars): cut where they meet.
  sorted <- assoc_tb3 %>%
    dplyr::ungroup() %>%
    dplyr::arrange(desc(.data[[measure]]))
  n_terms <- nrow(sorted)
  n_top <- min(N, n_terms)
  top <- sorted %>% dplyr::slice_head(n = n_top)
  bot <- sorted %>% dplyr::slice_tail(n = min(N, n_terms - n_top))

  names(top)[which(names(top) %in% measure)] <- "Measure"
  names(bot)[which(names(bot) %in% measure)] <- "Measure"

  combined_data <- rbind(top, bot)

  # Define plot title based on approach
  if (approach == "two_corpus") {
    plot_title <- paste0("Top ", N, " keywords for Corpus 1 vs Corpus 2")
  } else {
    plot_title <- paste0("Top ", N, " keywords for Target vs Reference Corpus")
  }

  # Create ggplot bar plot for top/bottom keywords
  plot_gg_bar <- combined_data %>%
    ggplot(aes(
      x = reorder(token, Measure, mean),
      y = Measure,
      label = Measure,
      fill = type
    )) +
    geom_bar(stat = "identity") +
    geom_text(
      aes(
        y = Measure / 2,
        label = round(Measure, 1)
      ),
      color = "white",
      size = 3
    ) +
    coord_flip() +
    theme_bw() +
    theme(legend.position = "none") +
    scale_fill_manual(values = c("antitype" = "#D73027", "type" = "#4575B4")) +
    labs(
      title = plot_title,
      x = "Keyword",
      y = paste0("Keyness (", measure, ")")
    )

  # Create plotly bar plot
  combined_data <- combined_data %>%
    dplyr::mutate(
      token = reorder(token, Measure, mean),
      color = ifelse(type == "antitype", "#D73027", "#4575B4")
    )

  plot_plotly_bar <- plotly::plot_ly(
    data = combined_data,
    y = ~token,
    x = ~Measure,
    type = "bar",
    orientation = "h",
    marker = list(color = ~color),
    text = ~ round(Measure, 1),
    textposition = "inside",
    textfont = list(color = "white", size = 12)
  ) %>%
    plotly::layout(
      title = plot_title,
      xaxis = list(title = paste0("Keyness (", measure, ")")),
      yaxis = list(
        title = "Keyword",
        tickmode = "linear",
        categoryorder = "trace",
        autorange = "reversed"
      ),
      showlegend = FALSE,
      margin = list(l = 100)
    )

  # Return results
  return(list(
    plot_ggplot_bar = plot_gg_bar,
    plot_plotly_bar = plot_plotly_bar
  ))
}

### Frequency Plotting Function ----

#' Identify and Visualize Frequency Context in Keyness Results
#'
#' This function analyzes keyness results to identify specialized terminology
#' (high keyness, low frequency) versus fundamental stylistic/thematic differences
#' (high keyness, high frequency).
#'
#' @param keyness_results A data frame containing keyness analysis results with
#'        columns: Word, G2, Obs_Freq (observed frequency in target corpus)
#' @param top_n Number of top high-frequency and low-frequency words to select (default: 15)
#' @param g2_threshold Minimum G2 score to consider (default: 10.83, p < 0.001)
#' @param title Plot title (default: "Frequency Context Analysis")
#' @param label_spacing Spacing factor for labels to avoid overlap (default: 0.08)
#' @param freq_threshold Frequency threshold to separate low/high frequency zones (default: NULL, uses median)
#' @return A plotly scatter plot object
#'
frequency_context_analysis <- function(
  keyness_results,
  top_n = 15,
  g2_threshold = 10.83,
  title = "Frequency Context Analysis",
  label_spacing = 0.08,
  freq_threshold = NULL
) {
  # --- 1. Preparazione Dati ---
  high_keyness <- keyness_results %>%
    dplyr::filter(G2 >= g2_threshold) %>%
    arrange(desc(G2)) %>%
    rename(Word = token, Obs_Freq = O11)

  high_freq_words <- high_keyness %>%
    arrange(desc(Obs_Freq)) %>%
    head(top_n) %>%
    mutate(Category = "High Frequency\n(Fundamental Differences)")

  low_freq_words <- high_keyness %>%
    arrange(Obs_Freq) %>%
    head(top_n) %>%
    anti_join(high_freq_words, by = "Word") %>%
    mutate(Category = "Low Frequency\n(Specialized Terminology)")

  selected_words <- bind_rows(high_freq_words, low_freq_words)

  if (is.null(freq_threshold)) {
    freq_threshold <- mean(c(
      min(high_freq_words$Obs_Freq),
      max(low_freq_words$Obs_Freq)
    ))
  }

  selected_words <- selected_words %>%
    mutate(log_freq = log10(Obs_Freq), log_g2 = log10(G2))

  x_min <- min(selected_words$Obs_Freq) * 0.5
  x_max <- max(selected_words$Obs_Freq) * 2
  y_min <- min(selected_words$G2) * 0.5
  y_max <- max(selected_words$G2) * 2

  # --- 2. Algoritmo di Posizionamento (Ottimale per Plotly) ---
  adjust_labels_alternating <- function(df, spacing = label_spacing) {
    df <- df %>% arrange(log_freq, log_g2)
    df$label_x <- df$log_freq
    df$label_y <- df$log_g2
    df$yanchor <- "bottom"
    df$spacing_mult <- ifelse(
      df$Category == "Low Frequency\n(Specialized Terminology)",
      2.5,
      1.0
    )

    clusters <- list()
    current_cluster <- c(1)
    for (i in 2:nrow(df)) {
      is_close <- FALSE
      for (j in current_cluster) {
        if (
          sqrt(
            (df$log_freq[i] - df$log_freq[j])^2 +
              (df$log_g2[i] - df$log_g2[j])^2
          ) <
            spacing * 2
        ) {
          is_close <- TRUE
          break
        }
      }
      if (is_close) {
        current_cluster <- c(current_cluster, i)
      } else {
        if (length(current_cluster) > 1) {
          clusters[[length(clusters) + 1]] <- current_cluster
        }
        current_cluster <- c(i)
      }
    }
    if (length(current_cluster) > 1) {
      clusters[[length(clusters) + 1]] <- current_cluster
    }

    for (cluster in clusters) {
      cluster_sorted <- cluster[order(df$log_g2[cluster])]
      for (idx in seq_along(cluster_sorted)) {
        i <- cluster_sorted[idx]
        mult <- df$spacing_mult[i]
        if (idx %% 2 == 0) {
          df$yanchor[i] <- "top"
          df$label_y[i] <- df$log_g2[i] - spacing * 0.5 * mult
        } else {
          df$yanchor[i] <- "bottom"
          df$label_y[i] <- df$log_g2[i] + spacing * 0.5 * mult
        }
      }
    }

    for (iter in 1:30) {
      moved <- FALSE
      for (i in 1:nrow(df)) {
        for (j in 1:nrow(df)) {
          if (i >= j) {
            next
          }
          dx <- df$label_x[i] - df$label_x[j]
          dy <- df$label_y[i] - df$label_y[j]
          dist <- sqrt(dx^2 + dy^2)
          min_dist <- spacing *
            0.8 *
            max(df$spacing_mult[i], df$spacing_mult[j])
          if (dist < min_dist && dist > 0) {
            df$label_x[i] <- df$label_x[i] + (dx / dist * (min_dist - dist) / 2)
            df$label_x[j] <- df$label_x[j] - (dx / dist * (min_dist - dist) / 2)
            df$label_y[i] <- df$label_y[i] + (dy / dist * (min_dist - dist) / 2)
            df$label_y[j] <- df$label_y[j] - (dy / dist * (min_dist - dist) / 2)
            moved <- TRUE
          }
        }
      }
      if (!moved) break
    }
    return(df)
  }

  selected_words <- adjust_labels_alternating(selected_words)

  # --- 3. Versione PLOTLY (Invariata) ---
  p_plotly <- plot_ly() %>%
    add_trace(
      data = selected_words %>% filter(grepl("High", Category)),
      x = ~Obs_Freq,
      y = ~G2,
      type = "scatter",
      mode = "markers",
      name = "High Frequency",
      marker = list(
        size = 12,
        color = "#FF8C00",
        line = list(color = "white", width = 1.5),
        opacity = 0.8
      ),
      text = ~Word,
      hovertemplate = "<b>%{text}</b><br>Freq: %{x}<br>G²: %{y:.2f}<extra></extra>"
    ) %>%
    add_trace(
      data = selected_words %>% filter(grepl("Low", Category)),
      x = ~Obs_Freq,
      y = ~G2,
      type = "scatter",
      mode = "markers",
      name = "Low Frequency",
      marker = list(
        size = 12,
        color = "#8B4789",
        line = list(color = "white", width = 1.5),
        opacity = 0.8
      ),
      text = ~Word,
      hovertemplate = "<b>%{text}</b><br>Freq: %{x}<br>G²: %{y:.2f}<extra></extra>"
    )

  annotations_list <- lapply(1:nrow(selected_words), function(i) {
    row <- selected_words[i, ]
    list(
      x = log10(row$Obs_Freq),
      y = log10(row$G2),
      xref = "x",
      yref = "y",
      text = row$Word,
      xanchor = "center",
      yanchor = row$yanchor,
      showarrow = TRUE,
      arrowhead = 0,
      ax = (row$label_x - log10(row$Obs_Freq)) * 100,
      ay = (row$label_y - log10(row$G2)) * 100,
      font = list(size = 10),
      bgcolor = "rgba(255,255,255,0.5)",
      bordercolor = "rgba(128,128,128,0.6)",
      borderwidth = 0.5
    )
  })

  p_plotly <- p_plotly %>%
    layout(
      xaxis = list(title = "Observed Frequency", type = "log"),
      yaxis = list(title = "G² Keyness Score", type = "log"),
      shapes = list(
        list(
          type = "rect",
          xref = "x",
          yref = "y",
          x0 = x_min,
          y0 = y_min,
          x1 = freq_threshold,
          y1 = y_max,
          fillcolor = "rgba(139, 71, 137, 0.08)",
          line = list(width = 0),
          layer = "below"
        ),
        list(
          type = "rect",
          xref = "x",
          yref = "y",
          x0 = freq_threshold,
          y0 = y_min,
          x1 = x_max,
          y1 = y_max,
          fillcolor = "rgba(255, 140, 0, 0.08)",
          line = list(width = 0),
          layer = "below"
        )
      ),
      annotations = annotations_list
    )

  # --- 4. Versione GGPLOT2 (Con contrazione segmenti) ---

  # Creiamo coordinate specifiche per ggplot riducendo la distanza dal punto del 60% (moltiplicatore 0.4)
  selected_words <- selected_words %>%
    mutate(
      gg_label_x = log_freq + (label_x - log_freq) * 0.4,
      gg_label_y = log_g2 + (label_y - log_g2) * 0.4
    )

  p_ggplot <- ggplot(selected_words, aes(x = Obs_Freq, y = G2)) +
    annotate(
      "rect",
      xmin = x_min,
      xmax = freq_threshold,
      ymin = y_min,
      ymax = y_max,
      fill = "#8B4789",
      alpha = 0.08
    ) +
    annotate(
      "rect",
      xmin = freq_threshold,
      xmax = x_max,
      ymin = y_min,
      ymax = y_max,
      fill = "#FF8C00",
      alpha = 0.08
    ) +
    # Segmenti accorciati
    geom_segment(
      aes(xend = 10^gg_label_x, yend = 10^gg_label_y),
      color = "grey80",
      size = 0.3
    ) +
    geom_point(
      aes(fill = Category),
      shape = 21,
      size = 4,
      color = "white",
      stroke = 1
    ) +
    # Etichette posizionate più vicine
    geom_label(
      aes(x = 10^gg_label_x, y = 10^gg_label_y, label = Word),
      size = 2.8,
      label.padding = unit(0.1, "lines"),
      alpha = 0.9,
      label.size = 0.1
    ) +
    scale_x_log10(limits = c(x_min, x_max), expand = c(0, 0)) +
    scale_y_log10(limits = c(y_min, y_max), expand = c(0, 0)) +
    scale_fill_manual(
      values = c(
        "High Frequency\n(Fundamental Differences)" = "#FF8C00",
        "Low Frequency\n(Specialized Terminology)" = "#8B4789"
      )
    ) +
    labs(
      title = title,
      x = "Observed Frequency (Target Corpus)",
      y = "G² Keyness Score"
    ) +
    theme_minimal() +
    theme(legend.position = "bottom", panel.grid.minor = element_blank())

  return(list(plot_frequency = p_plotly, ggplot_frequency = p_ggplot))
}
