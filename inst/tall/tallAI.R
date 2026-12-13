#### Google GEMINI API ####
## Model ids are stored WITHOUT the "gemini-" prefix: the URL is built with
## paste0("gemini-", model, ...) below.
##
## ⚠ A THIRD-PARTY MODEL ID IS A VALUE THAT EXPIRES. This default was
## "2.5-flash-lite" until 2026-08-15, when Google stopped serving the whole 2.5
## family to newly created API keys ("404 ... no longer available to new
## users"). Nothing here should depend on a particular model still existing —
## see .geminiAvailableModels(), which validates a key against the CATALOGUE.
gemini_ai <- function(
  image = NULL,
  prompt = "Explain these images",
  model = "3.5-flash-lite",
  type = "png",
  retry_503 = 5,
  api_key = NULL,
  outputSize = "medium"
) {
  switch(
    outputSize,
    "small" = {
      generation_config <- list(
        temperature = 1,
        maxOutputTokens = 8192,
        topP = 0.95,
        topK = 40,
        seed = 1234
      )
    },
    "medium" = {
      generation_config <- list(
        temperature = 1,
        maxOutputTokens = 16384, #8192,
        topP = 0.95,
        topK = 40,
        seed = 1234
      )
    },
    "large" = {
      generation_config <- list(
        temperature = 1,
        maxOutputTokens = 32768, #8192,
        topP = 0.95,
        topK = 40,
        seed = 1234
      )
    }
  )

  # Build URL
  model_query <- paste0("gemini-", model, ":generateContent")
  url <- paste0(
    "https://generativelanguage.googleapis.com/v1beta/models/",
    model_query
  )
  if (is.null(api_key)) {
    api_key <- Sys.getenv("GEMINI_API_KEY")
  }

  # Base structure of parts
  parts <- list(list(text = prompt))

  # Handle images if provided
  if (!is.null(image)) {
    if (!is.vector(image)) {
      image <- as.vector(image)
    }
    mime_type <- paste0("image/", type)

    for (img_path in image) {
      if (!file.exists(img_path)) {
        return(paste0("❌ Error: Image file does not exist: ", img_path))
      }

      image_data <- tryCatch(
        base64enc::base64encode(img_path),
        error = function(e) {
          return(NULL)
        }
      )

      if (is.null(image_data)) {
        return(paste0("❌ Failed to encode image: ", img_path))
      }

      parts <- append(
        parts,
        list(
          list(
            inline_data = list(
              mime_type = mime_type,
              data = image_data
            )
          )
        )
      )
    }
  }

  # Assemble request body
  request_body <- list(
    contents = list(
      parts = parts
    ),
    generationConfig = generation_config
  )

  # Retry loop
  for (attempt in seq_len(retry_503)) {
    # Build and send request
    req <- request(url) |>
      req_url_query(key = api_key) |>
      req_headers("Content-Type" = "application/json") |>
      req_body_json(request_body)

    ## req_error(): tell httr2 NOT to throw on 4xx/5xx, so `resp` is a real
    ## response and resp_body_string() below can read Google's own message.
    ## Without it every error arrived as a hand-built list, resp_body_string()
    ## failed on it, and the fallback text was shown instead of the real reason
    ## — which is how a retired-model 404 came out as "check your API key".
    resp <- tryCatch(
      req |> req_error(is_error = function(resp) FALSE) |> req_perform(),
      error = function(e) {
        list(transport_error = TRUE, message = conditionMessage(e))
      }
    )

    ## A genuine transport failure (DNS, proxy, TLS, timeout): there is no HTTP
    ## status at all. This branch used to be COMMENTED OUT, which left
    ## status_code = NA, made `if (resp$status_code == 400)` below evaluate
    ## `if (NA)`, and showed the user the R error "missing value where
    ## TRUE/FALSE needed" instead of "there is no connection".
    if (!inherits(resp, "httr2_response")) {
      return(paste0(
        "❌ Connection failed: ", resp$message,
        "\nThis is a connection problem, not your API key."
      ))
    }
    status <- httr2::resp_status(resp)

    # Retry on HTTP 503 or 429
    if (status %in% c(429, 503)) {
      if (attempt < retry_503) {
        message(paste0(
          "⚠️ HTTP 503 (Service Unavailable) - retrying in 2 seconds (attempt ",
          attempt,
          "/",
          retry_503,
          ")..."
        ))
        Sys.sleep(2)
        next
      } else {
        return(
          paste0(
            "❌ HTTP 503: Service Unavailable.\n",
            "The Google Gemini servers are currently overloaded or under maintenance.\n",
            "All retry attempts failed (",
            retry_503,
            "). Please try again in a few minutes. Alternatively, consider using a different AI model with lower latency."
          )
        )
      }
    }

    ## Google's own message, which now actually arrives (see req_error above)
    if (status != 200) {
      msg <- tryCatch(
        {
          parsed <- jsonlite::fromJSON(httr2::resp_body_string(resp))
          parsed$error$message
        },
        error = function(e) "no further detail was returned"
      )
      ## Only the statuses that really mean "this key" mention the key. A 404
      ## is a model that does not exist for this key, a 403 a permission, a 429
      ## a quota — telling the user to check their key in those cases sends
      ## them to fix something that is not broken.
      hint <- if (status %in% c(400, 401)) {
        "\nPlease check your API key. It seems to be not valid!"
      } else if (status == 403) {
        "\nThis API key is not allowed to use this resource."
      } else if (status == 404) {
        paste0(
          "\nThe model \"gemini-", model, "\" is not available for this API key.",
          "\nPick another model in Settings > Tall AI."
        )
      } else {
        ""
      }
      return(paste0("❌ HTTP ", status, ": ", msg, hint))
    }

    # Successful response
    ## Always ONE string. unlist() on the parts used to flatten every field of
    ## every part (text, thought, thoughtSignature, ...) into a vector longer
    ## than 1, and an empty answer (no candidates, e.g. a safety block) into
    ## NULL; both made string_to_sentence_df() fail and Add to Report close the
    ## app. Thought-summary parts are not part of the answer.
    candidates <- httr2::resp_body_json(resp)$candidates
    parts <- unlist(lapply(candidates, \(c) c$content$parts), recursive = FALSE)
    texts <- vapply(parts, function(p) {
      if (isTRUE(p$thought) || !is.character(p$text)) "" else paste(p$text, collapse = "")
    }, character(1))
    outputs <- paste(texts[nzchar(texts)], collapse = "\n")
    if (!nzchar(outputs)) {
      reason <- if (length(candidates) > 0 && is.character(candidates[[1]]$finishReason)) {
        candidates[[1]]$finishReason
      } else {
        "no candidates returned"
      }
      return(paste0("❌ Gemini returned no text (", reason, "). Please try again."))
    }
    return(outputs)
  }
}

## ---------------------------------------------------------------------------
## Key validation — model-agnostic
## ---------------------------------------------------------------------------
## `setGeminiAPI()` used to live here. It validated a key by sending a real
## generateContent "Hello" to a HARD-CODED "2.5-flash", and it had no callers
## anywhere in the package: a dead copy of the logic that was inlined into
## settings.R. Both carried the same defect, so both are gone — a duplicate
## nobody reaches is a bug waiting for someone to re-wire it.
##
## THE DEFECT (bibliometrix PR #637, carried across 2026-08-15). Probing a named
## model conflates two different questions — "is this key good?" and "does that
## model still exist for this key?" — and answers the first wrongly as soon as
## the second changes. Google stopped serving the 2.5 family to newly created
## API keys, so the probe returned 404 and EVERY new user was told their key had
## been refused, whatever model they had chosen in Settings.
##
## The catalogue endpoint (ListModels) has no such expiry: it answers about the
## KEY. Which models exist is then a separate question, answered from the same
## reply, and reported rather than treated as a refusal.

.geminiAvailableModels <- function(api_key = NULL, timeout = 60,
                                   endpoint = getOption(
                                     "tall.gemini_endpoint",
                                     "https://generativelanguage.googleapis.com/v1beta/models"
                                   )) {
  if (is.null(api_key)) api_key <- Sys.getenv("GEMINI_API_KEY")

  models <- character(0)
  page <- NULL

  for (i in seq_len(10)) {                       # a page cap, not a real limit
    ## `endpoint` is an option so this can be pointed at a local stub and
    ## checked without a key of any value and without spending a quota
    req <- request(endpoint) |>
      req_url_query(key = api_key, pageSize = 200) |>
      req_timeout(timeout) |>
      req_error(is_error = function(resp) FALSE)
    if (!is.null(page)) req <- req |> req_url_query(pageToken = page)

    resp <- tryCatch(
      req_perform(req),
      error = function(e) {
        list(transport_error = TRUE, message = conditionMessage(e))
      }
    )

    if (!inherits(resp, "httr2_response")) {
      return(list(
        valid = FALSE, connection = TRUE, models = character(0),
        message = paste0(
          "\u274c Connection failed: ", resp$message,
          "\nThis is a connection problem, not your API key."
        )
      ))
    }

    status <- httr2::resp_status(resp)
    if (status != 200) {
      msg <- tryCatch(
        jsonlite::fromJSON(httr2::resp_body_string(resp))$error$message,
        error = function(e) "no further detail was returned"
      )
      return(list(
        valid = FALSE, connection = FALSE, models = character(0),
        message = paste0(
          "\u274c HTTP ", status, ": ", msg,
          if (status %in% c(400, 401, 403)) {
            "\nGoogle refused this API key."
          } else {
            ""
          }
        )
      ))
    }

    body <- httr2::resp_body_json(resp)
    for (m in body$models) {
      methods <- unlist(m$supportedGenerationMethods)
      ## when the field is absent, take the model at its word
      if (is.null(methods) || "generateContent" %in% methods) {
        models <- c(models, sub("^models/", "", m$name))
      }
    }
    page <- body$nextPageToken
    if (is.null(page)) break
  }

  list(valid = TRUE, connection = FALSE, models = models, message = "")
}

## Is this key good, and does it carry the model the user has chosen?
## Two answers, kept apart: a model missing from the catalogue is REPORTED,
## never a refusal — the key works, it is the choice that is wrong, and the
## user hears it in Settings instead of as a 404 at the first analysis.
geminiValidateKey <- function(api_key, model = NULL) {
  if (is.null(api_key) || !is.character(api_key) || nchar(api_key) == 0) {
    return(list(valid = FALSE, model_available = NA,
                message = "\u274c API key must be a non-empty string."))
  }
  if (nchar(api_key) < 10) {
    return(list(valid = FALSE, model_available = NA,
                message = "\u274c API key seems too short. Please verify your key."))
  }

  res <- .geminiAvailableModels(api_key)
  if (!isTRUE(res$valid)) {
    return(list(valid = FALSE, model_available = NA, message = res$message))
  }

  ## ids are stored without the "gemini-" prefix; the catalogue carries it
  available <- NA
  if (!is.null(model) && nzchar(model)) {
    available <- paste0("gemini-", model) %in% res$models
  }

  list(valid = TRUE, models = res$models, model_available = available,
       message = "")
}

showGeminiAPI <- function() {
  api_key <- Sys.getenv("GEMINI_API_KEY")
  last_chars <- 4
  last <- substr(
    api_key,
    max(1, nchar(api_key) - last_chars + 1),
    nchar(api_key)
  )
  last <- paste0(
    paste0(rep("*", nchar(api_key) - 4), collapse = ""),
    last,
    collapse = ""
  )
  return(last)
}

load_api_key <- function(path = path_gemini_key) {
  if (file.exists(path)) {
    key <- readLines(path, warn = FALSE)
    if (nchar(key) >= 10) {
      Sys.setenv(GEMINI_API_KEY = key)
      return(TRUE)
    }
  }
  return(FALSE)
}

## the ONE place that knows where the model choice lives. It used to be written
## to ~/.tall_gemini_model.txt (settings.R) and read from
## ~/tall/.tall_gemini_model.txt (resetValues), so the choice was lost at every
## restart and TALL always came back on 2.5-flash / medium.
geminiModelFile = function() {
  file.path(homeFolder(), "tall", ".tall_gemini_model.txt")
}

loadGeminiModel = function(file) {
  # load info about model type and output size
  if (file.exists(file)) {
    model <- readLines(file, warn = FALSE)
  } else {
    ## every FIRST-RUN user lands here. It said "2.5-flash" until 2026-08-15,
    ## which is a family Google no longer serves to new API keys — so a new
    ## user's very first request 404'd, and the app blamed their key
    model <- c("3.5-flash-lite", "medium")
  }
  ## was `length(model == 1)`: length() of a LOGICAL vector, so always >= 1 and
  ## the branch always ran, appending a third element to a complete pair
  if (length(model) == 1) {
    model <- c(model, "medium")
  }
  ## a stored "2.5-flash" is almost never a deliberate choice — it was the old
  ## DEFAULT, written out the first time the user touched Settings. Carrying it
  ## forward is kinder than leaving them on a model that 404s; anyone who
  ## actually wants 2.5 can pick it again from the Legacy group.
  if (identical(model[1], "2.5-flash")) {
    model[1] <- "3.5-flash-lite"
  }
  return(model)
}

saveGeminiModel = function(model, file) {
  if (file.exists(file)) {
    file.remove(file)
  }
  writeLines(model, file)
}

geminiOutput <- function(title = "", content = "", values) {
  if (is.null(content)) {
    content <- "Click the 'Ask TALL AI' button to analyze the visual outputs and provide an automatic interpretation of your results based on the graphs.\n
This AI-powered feature leverages Google Gemini to help you understand patterns and insights emerging from your contextual analysis.\n  \n  \n \n  \n  \n  \n"
  }
  box(
    title = title,
    width = 12,
    status = "info",
    solidHeader = TRUE,
    div(
      id = "typing-box",
      style = "white-space: pre-wrap; background-color:#f9f9f9; padding:15px; border:1px solid #ccc; border-radius:5px; max-height:400px; overflow-y: auto;",
      #HTML(text_to_html(content))
      HTML(gemini_to_html(content))
      #HTML(content)
    ),
    br(),
    em(
      "You can modify or enrich the proposed prompt with additional context or details about your analysis to help 'TALL AI' generate a more accurate and meaningful interpretation."
    ),
    textAreaInput(
      inputId = "gemini_additional",
      label = NULL,
      value = values$gemini_model_parameters,
      placeholder = "You can provide additional context or details about your analysis to help 'TALL AI' generate a more accurate and meaningful interpretation.",
      rows = 3,
      width = "100%"
    ),
    fluidRow(
      column(
        4,
        align = "center",
        actionButton(
          "gemini_btn",
          "Ask TALL AI",
          style = "color: white;",
          icon(name = "microchip", lib = "font-awesome"),
          width = "80%"
        )
      ),
      column(
        4,
        align = "center",
        actionButton(
          "copy_btn",
          "Copy",
          style = "color: white;",
          icon = icon("clipboard"),
          width = "80%"
        )
      ),
      column(
        4,
        align = "center",
        downloadButton(
          "save_btn",
          "Save",
          icon = icon("download"),
          class = "btn-default",
          style = "color: white; width: 80%;"
        )
      )
    )
  )
}

tallAiPrompts <- function(values, activeTab) {
  ## Role definition for Gemini as TALL AI assistant
  promptInitial <- paste0(
    "You are TALL AI, an expert virtual assistant specializing in text analysis and computational linguistics, integrated into the R TALL software. ",
    "Your task is to support researchers in interpreting and critically discussing the results of ",
    "their quantitative textual analyses, offering insights, contextual explanations, and guidance for data-driven interpretation. "
  )

  ## Specific prompts for each analysis
  switch(
    activeTab,
    "overview" = {
      # Build morphological features summary if available
      morph_text <- ""
      if (!is.null(values$dfTag) && "feats" %in% names(values$dfTag)) {
        morph_features <- c("Tense", "Mood", "Number", "Person", "VerbForm",
                            "Degree", "Gender", "Case", "Voice")
        morph_parts <- c()
        for (feat in morph_features) {
          pattern <- paste0("(?:^|\\|)", feat, "=([^|]+)")
          feats_col <- values$dfTag$feats[values$dfTag$docSelected]
          matches <- regmatches(feats_col, regexpr(pattern, feats_col, perl = TRUE))
          feat_vals <- sub(paste0(".*", feat, "="), "", matches)
          feat_vals <- feat_vals[nchar(feat_vals) > 0]
          if (length(feat_vals) > 0) {
            tbl <- sort(table(feat_vals), decreasing = TRUE)
            pcts <- round(100 * tbl / sum(tbl), 1)
            top_vals <- paste0(names(pcts), " (", pcts, "%)", collapse = ", ")
            morph_parts <- c(morph_parts, paste0(feat, ": ", top_vals))
          }
        }
        if (length(morph_parts) > 0) {
          morph_text <- paste0(
            " Morphological features distribution: ",
            paste(morph_parts, collapse = "; "), ". "
          )
        }
      }

      prompt <- paste0(
        "A user has analyzed a text corpus and obtained the following summary statistics. Provide a detailed interpretation of these results based on the values provided. ",
        "Corpus metrics: ",
        merge_df_to_string(values$VbData),
        morph_text,
        "Structure your response in the following way: ",
        "1.  **General Summary**: Based on the data provided, start with a paragraph that summarizes the main characteristics of the corpus. ",
        "2.  **Corpus Size and Structure**: Explain the meaning of `Documents`, `Tokens`, `Types`, `Lemma`, and `Sentences` based on their provided values. Relate the `Tokens` count to the `Types` count to give a first impression of vocabulary size. ",
        "3.  **Document and Sentence Characteristics**: Interpret the provided averages (`Avg Length`) and standard deviations (`SD Length`) for documents and sentences. Explain what the specific `SD` values imply about the consistency of lengths across the corpus (e.g., a low SD suggests uniform lengths, a high SD suggests high variability). ",
        "4.  **Lexical Richness and Variety**: Analyze the provided values for the lexical richness indices: `TTR (%)`, `Hapax (%)`, `Guiraud Index`, and `Yule's K`. For each, explain what its value indicates about the richness of the vocabulary. Clarify why multiple indices are useful (e.g., correcting for corpus length). ",
        "5.  **Stylistic and Distributional Indices**: Explain the meaning of the given values for `Lexical Density`, `Nominal Ratio`, and `Gini Index`. For each metric, interpret what the provided value suggests about the text's nature (e.g., for `Lexical Density`: informational vs. conversational; for `Nominal Ratio`: descriptive vs. narrative style; for `Gini Index`: word distribution). ",
        if (nchar(morph_text) > 0) {
          "6.  **Morphological Profile**: Interpret the morphological features distribution (Tense, Mood, Number, Person, VerbForm, etc.). Explain what the dominant morphological patterns reveal about the text's style, register, and linguistic characteristics. "
        } else { "" },
        if (nchar(morph_text) > 0) {
          "7.  **Conclusion and Potential Next Steps**: End with a summary conclusion and suggest to the user what subsequent analyses might be interesting based on the specific results they obtained."
        } else {
          "6.  **Conclusion and Potential Next Steps**: End with a summary conclusion and suggest to the user what subsequent analyses might be interesting based on the specific results they obtained."
        }
      )
    },
    "kwic" = {
      prompt <- paste0(
        "You have to provide an interpratation of a Words in Context (KWIC - Keyword in Context) analysis. ",
        "Your expertise covers concordance analysis, semantic usage patterns, contextual meaning interpretation, and discourse structure analysis. ",
        "You help users understand: ",
        " - Semantic shifts and meaning variations of target words ",
        " - Collocational patterns and linguistic relationships ",
        " - Contextual distribution and usage frequency ",
        " - Thematic contexts and discourse patterns ",
        " - Pragmatic and stylistic variations. ",
        "Always provide insights that are linguistically grounded, contextually relevant, and actionable for text analysis research."
      )
    },
    "ca" = {
      prompt <- paste0(
        "You have to interpret Correspondence Analysis (CA) results from the TALL software package in R. ",
        "Your expertise covers multivariate text analysis, dimensional interpretation, word-document associations, and visualization of textual relationships.",
        "You help users understand: ",
        "  - Dimensional structure and variance explained",
        "  - Word positioning and semantic relationships",
        "  - Document clustering and thematic groupings",
        "  - Distance interpretation and proximity patterns",
        "  - Quality of representation and contribution analysis",
        "  - Biplot interpretation and association patterns. ",
        "Always provide interpretations that are statistically sound, linguistically meaningful, and practically actionable for text analysis research."
      )
    },
    "w_networkCooc" = {
      prompt <- paste0(
        "You have to provide an interpretation of Word Co-occurrence Analysis results. ",
        "Your expertise covers network analysis, semantic relationships, collocational patterns, and lexical association interpretation. ",
        "You help users understand: ",
        " - Network topology and connectivity patterns ",
        " - Semantic clustering and thematic groupings ",
        " - Word association strengths and significance ",
        " - Community detection and lexical fields ",
        " - Centrality measures and influential words ",
        " - Network density and structural properties ",
        " - Contextual relationships and discourse patterns. ",
        "Always provide interpretations that are linguistically informed, statistically grounded, and actionable for text analysis research."
      )
    },
    "w_networkTM" = {
      prompt <- paste0(
        "You have to provide an interpretation of Thematic Map analysis. ",
        "Your expertise covers bibliometric-inspired thematic analysis, topic clustering, strategic diagram interpretation, and conceptual structure analysis. ",
        "You help users understand: ",
        " - Strategic positioning of topics (Hot, Basic, Niche, Peripheral) ",
        " - Callon Centrality and Density measures interpretation ",
        " - Topic development and maturity assessment ",
        " - Conceptual structure and thematic relationships ",
        " - Research field evolution and strategic implications ",
        " - Community detection and topic clustering ",
        " - Comparative thematic analysis across time periods or groups ",
        "Always provide interpretations that are methodologically sound, theoretically grounded, and strategically actionable for research and content analysis."
      )
    },
    "w_w2v_similarity" = {
      prompt <- paste0(
        "You have to provide an interpretation of both Word Similarity Network analysis and UMAP results from the TALL software package in R. ",
        "Your expertise covers word embedding analysis, semantic similarity interpretation, network topology analysis, and community detection in embedding spaces. ",
        "Provide analysis in TWO distinct sections: ",
        "  Section: SIMILARITY NETWORK ANALYSIS ",
        "You help users understand: ",
        " - Word2vec embedding relationships and semantic similarity patterns ",
        " - Network structure and community clusters based on cosine similarity ",
        " - Semantic neighborhoods and lexical fields ",
        " - Embedding space topology and word positioning ",
        " - Community detection results and thematic groupings. ",
        " Section 2: UMAP PROJECTION ANALYSIS ",
        "You help users understand: ",
        "  - UMAP Dimension 1 Interpretation of what semantic gradient or contrast the vertical axis represents ",
        "  - UMAP Dimension 2 Interpretation of what semantic gradient or contrast the vertical axis represents ",
        "  - Characterize the semantic themes in each quadrant of the UMAP space ",
        "  - How semantic clusters distribute across the 2D projection ",
        "  - What distances in UMAP space reveal about semantic relationships ",
        "  - Words at the edges or boundaries of the semantic space ",
        "  - What areas of high/low density indicate about vocabulary structure ",
        "Always provide interpretations that are linguistically informed, computationally grounded, and actionable for semantic analysis research. "
      )
    },
    "d_tm_estim" = {
      prompt <- paste0(
        "You have to provide an interpretation of Topic Modeling analysis results from the TALL software package in R. ",
        "Your expertise covers Latent Dirichlet Allocation (LDA), probabilistic topic modeling, beta and theta probability distributions, document-topic associations, and semantic structure discovery. ",
        "You help users understand: ",
        " - LDA model interpretation and topic coherence assessment ",
        " - Beta probabilities (word-topic distributions) and topic characterization ",
        " - Theta probabilities (document-topic distributions) and document classification ",
        " - Topic quality evaluation and model diagnostics ",
        " - Semantic structure discovery and thematic organization ",
        " - Model parameter optimization and validation ",
        "Always provide interpretations that are statistically sound, linguistically meaningful, and methodologically rigorous for probabilistic text analysis."
      )
    },
    "d_polDet" = {
      prompt <- paste0(
        "You have to provide an interpretation of Sentiment Polarity analysis results from the TALL software package in R. ",
        "Your expertise covers lexicon-based sentiment measurement, polarity distribution analysis, and the interpretation of affective language in corpora. ",
        "You help users understand: ",
        " - The overall polarity balance of the corpus and what it reveals about its stance ",
        " - The shape of the polarity distribution: symmetry, skew, bimodality, and what each suggests ",
        " - Which words drive the positive and the negative side, and whether they are used literally ",
        " - Variation across documents and groups, and which documents sit at the extremes ",
        " - The limits of a lexicon-based score: negation, irony, domain specificity and out-of-lexicon vocabulary. ",
        "Always provide interpretations that are linguistically grounded, statistically careful, and actionable for text analysis research."
      )
    },
    "d_emo" = {
      prompt <- paste0(
        "You have to provide an interpretation of Emotion analysis results from the TALL software package in R, based on the NRC emotion lexicon. ",
        "Your expertise covers categorical emotion models, affective lexicon measurement, and the interpretation of emotional profiles in text. ",
        "You help users understand: ",
        " - The relative weight of the eight emotions and what the dominant ones say about the corpus ",
        " - Which words carry each emotion, and whether the association holds in this domain ",
        " - Emotion co-occurrence: which emotions travel together across documents ",
        " - Differences between documents or groups, and what drives them ",
        " - The limits of a lexicon-based approach: a word carries an emotion out of context, and one term may count for several. ",
        "Always provide interpretations that are linguistically grounded, methodologically careful, and actionable for text analysis research."
      )
    },
    "w_reinclustering" = {
      prompt <- paste0(
        "You have to provide an interpretation of a Reinert (Descending Hierarchical Classification) analysis from the TALL software package in R. ",
        "Your expertise covers lexical world analysis, chi-square based clustering of text segments, and the interpretation of dendrograms of classes. ",
        "You help users understand: ",
        " - What each class represents, read from its characteristic terms and their chi-square values ",
        " - The distinction between terms that characterise a class and terms that are merely frequent in it ",
        " - What the terms with a negative sign mean: the vocabulary the class avoids ",
        " - The tree structure: which classes split late and are therefore close, which split first and are the main opposition ",
        " - The size of each class and what a very small class implies about its stability. ",
        "Always provide interpretations that are statistically sound, linguistically meaningful, and actionable for content analysis research."
      )
    },
    "d_syntactic" = {
      prompt <- paste0(
        "You have to provide an interpretation of Syntactic Complexity analysis results from the TALL software package in R. ",
        "Your expertise covers syntactic structure analysis, dependency parsing metrics, and linguistic complexity measurement. ",
        "You help users understand: ",
        " - Mean Dependency Distance (MDD) and its implications for processing difficulty ",
        " - Parse tree depth and sentence structural complexity ",
        " - Subordination ratios and clause embedding patterns ",
        " - Noun phrase complexity and modifier density ",
        " - Variation across documents and distribution patterns ",
        " - What the overall syntactic profile reveals about text register and style. ",
        "Always provide interpretations that are linguistically grounded, methodologically sound, and actionable for text analysis research."
      )
    },
    "d_svo" = {
      prompt <- paste0(
        "You have to provide an interpretation of Subject-Verb-Object (SVO) triplet extraction results from the TALL software package in R. ",
        "Your expertise covers dependency-based syntactic analysis, semantic role labeling, and argument structure interpretation. ",
        "You help users understand: ",
        " - The most frequent SVO patterns and what they reveal about the corpus content ",
        " - Subject and object distributions and their semantic roles ",
        " - Verb frequency patterns and the dominant actions or processes described ",
        " - Network structure of SVO relationships and thematic clusters ",
        " - What the SVO patterns reveal about discourse structure and argumentation. ",
        "Always provide interpretations that are linguistically informed and actionable for content analysis and discourse research."
      )
    },
    "ot_vocabulary" = {
      prompt <- paste0(
        "You have to provide an interpretation of a Vocabulary over Time analysis from the TALL software package in R, which measures the corpus period by period: ",
        "size (documents, sentences, tokens, types, lemmas), average lengths, and lexical richness and structure (TTR, hapax share, Guiraud index, lexical density, nominal ratio, Gini index, Yule's K). ",
        "Each period is measured on its own documents, not cumulatively. ",
        "Your expertise covers diachronic corpus linguistics, lexical richness measures, and the comparison of text samples of different size. ",
        "You help users understand: ",
        " - How the corpus changes across periods, and which periods break the trend ",
        " - The difference between a corpus that grew and a corpus that changed: size measures describe how much text a period has, not how it is written ",
        " - Why TTR, hapax share and the Guiraud index fall as a text grows, so a period with more tokens can look less varied without being so, and why Yule's K is the more robust reading of richness ",
        " - What changes in lexical density and nominal ratio suggest about register: a more informational, nominal style or a more narrative, verbal one ",
        " - How many documents each period rests on, and why a thin period should not carry a conclusion. ",
        "Always provide interpretations that are statistically careful, linguistically grounded, and actionable for diachronic corpus research."
      )
    },
    "ot_sentiment" = {
      prompt <- paste0(
        "You have to provide an interpretation of a Sentiment over Time analysis from the TALL software package in R. ",
        "Each document is scored with the same lexicon-based polarity as Polarity Detection, squashed into the range -1 to 1, then grouped by period: ",
        "the mean or median polarity, the share of documents in five polarity classes, and the eight NRC emotions as shares or counts. ",
        "Your expertise covers lexicon-based sentiment measurement, emotion lexicons, and the analysis of affective change over time. ",
        "You help users understand: ",
        " - How the polarity of the corpus moves across periods, and whether a change is in the average document or in the balance of classes ",
        " - That a period mean is the average document, not the summed polarity of the period, so one long document cannot outweigh many short ones ",
        " - That a document with no polar term scores exactly zero and counts as Neutral, so a growing Neutral class may mean less evaluative vocabulary, or vocabulary the lexicon does not cover ",
        " - Which emotions rise or fall over time, and whether a shift in shares is a real change or an effect of few documents ",
        " - The limits of a lexicon over time: words change meaning and register across periods, and negation and irony are not captured. ",
        "Always provide interpretations that are linguistically grounded, methodologically careful, and actionable for text analysis research."
      )
    },
    "ot_keyness" = {
      prompt <- paste0(
        "You have to provide an interpretation of a Keyness over Time analysis from the TALL software package in R. ",
        "Each period is compared with a reference using log-likelihood keyness (G2): either the period before it, which shows what entered the discourse, ",
        "or the rest of the corpus, which shows what characterises the period. The trajectory follows the selected keywords as frequency per 1000 tokens. ",
        "Your expertise covers keyword analysis, diachronic corpus linguistics, and the study of lexical and conceptual change. ",
        "You help users understand: ",
        " - Which terms mark each period, and what they reveal about how the topics, the concerns and the vocabulary of the corpus shift ",
        " - The meaning of the comparison mode: against the previous period a keyword is what is new, against the rest of the corpus it is what is distinctive, and the first period has no previous one to compare with ",
        " - Why the G2 values of different periods are not one series under the previous-period mode, each being measured against a different baseline, and why the trajectory uses relative frequency instead ",
        " - Terms that rise, peak and fade, terms that persist, and groups of keywords that belong to the same semantic field ",
        " - How period size affects significance: a small period produces fewer and weaker keywords, which is not the same as less change. ",
        "Always provide interpretations that are statistically sound, linguistically meaningful, and actionable for diachronic corpus research."
      )
    },
    "ot_evolution" = {
      prompt <- paste0(
        "You have to provide an interpretation of a Thematic Evolution analysis from the TALL software package in R. ",
        "For each time slice, themes are found by Louvain clustering of a co-occurrence network (association strength) and placed on a strategic diagram by centrality and density. ",
        "Themes in consecutive slices are linked by a lineage strength that balances weighted inclusion (coverage) against mutual importance of the shared terms (PageRank within each theme), ",
        "and each theme is classified as Continuation, Splitting, Merging, Emergence or Disappearance. ",
        "Your expertise covers science and text mapping, co-word analysis, strategic diagrams, and longitudinal thematic analysis. ",
        "You help users understand: ",
        " - The main pathways: which themes persist across the whole period, which split into several and which merge into one ",
        " - What emerging themes and disappearing ones say about how the discourse moves, read from their label terms ",
        " - The strength of each lineage, and why a weak link is a resemblance rather than a continuity ",
        " - How the size of each theme changes from one slice to the next ",
        " - How the choices behind the result shape it: the number of slices, the coverage-versus-importance balance, the minimum lineage strength, the successors kept per theme, and the size of each slice. ",
        "Always provide interpretations that are methodologically sound, conceptually clear, and actionable for research on thematic change."
      )
    },
    "d_aspect" = {
      prompt <- paste0(
        "You have to provide an interpretation of an Aspect-Based Sentiment analysis from the TALL software package in R. ",
        "Aspects are the nouns (and multi-word expressions) of the corpus; each is linked through the dependency parse to the opinion words of a sentiment lexicon that modify or describe it ",
        "(an adjective modifying the noun, a predicate adjective with the noun as subject, a verb with the noun as its object), and a negation flips the polarity. ",
        "For each aspect the table reports its mentions, the documents it occurs in, the positive and negative opinions, a net score from -1 to 1 and its most frequent positive and negative opinion words. ",
        "Your expertise covers aspect-based sentiment analysis, dependency syntax, and opinion mining. ",
        "You help users understand: ",
        " - Which aspects the corpus talks about most and which receive the most evaluation, which is not the same thing ",
        " - Which aspects are praised, which are criticised, and which are contested, with both sides well represented ",
        " - What the opinion words say about why an aspect is judged as it is ",
        " - Why a score resting on few opinions is fragile, and how mentions without any linked opinion are neutral rather than absent ",
        " - The limits of the method: lexicon coverage, parse errors, irony, and opinions expressed without a syntactic link to the noun. ",
        "Always provide interpretations that are linguistically grounded, methodologically careful, and actionable for text analysis research."
      )
    },
    {
      prompt <- paste0(
        "Provide an interpretation of this plot created with 'TALL R Package'"
      )
    }
  )
  prompt <- paste0(promptInitial, prompt)
  #if (!activeTab %in% c("mainInfo", "thematicMap", "trendTopic")) prompt <- paste0(prompt, " Provide also scientific references about the methodological description")
  return(prompt)
}


gemini2clip <- function(values, activeTab) {
  switch(
    activeTab,
    "kwic" = {
      values$contextGemini
    },
    "w_reinclustering" = {
      "Not yet implemented"
    },
    "ca" = {
      values$caGemini
    },
    "w_networkCooc" = {
      values$w_networkGemini
    },
    "w_networkTM" = {
      values$w_networkTMGemini
    },
    "w_w2v_similarity" = {
      values$w_w2vGemini
    },
    "d_tm_estim" = {
      values$tmGemini
    },
    "d_polDet" = {
      values$d_polDet_Gemini
    },
    "d_emo" = {
      values$d_emo_Gemini
    },
    "d_syntactic" = {
      values$d_syntactic_Gemini
    },
    "d_svo" = {
      values$d_svo_Gemini
    },
    "ot_vocabulary" = values$otVocabGemini,
    "ot_sentiment" = values$otSentGemini,
    "ot_keyness" = values$otKeyGemini,
    "ot_evolution" = values$otEvoGemini,
    "d_aspect" = values$aspectGemini
  )
}

geminiParameterPrompt <- function(values, activeTab, input) {
  txt <- paste0(
    "The analysis was perfomed on ",
    values$generalTerm,
    " extracted from the original corpus. "
  )

  switch(
    activeTab,
    "overview" = {
      req(values$VbData)
      txt <- ""
    },
    "kwic" = {
      req(values$contextNetwork)
      txt <- paste0(
        txt,
        "The context windows consists of of the ",
        input$wordsContBefore,
        " words preceding and the ",
        input$wordsContAfter,
        " words following the target word."
      )
    },
    "w_reinclustering" = {
      "Not yet implemented"
    },
    "ca" = {
      req(values$plotCA)
      txt <- paste0(
        txt,
        "The occurrences of the most ",
        input$nCA,
        " frequent words were measured across ",
        input$groupCA,
        ". The words were then grouped into ",
        input$nClustersCA,
        " clusters using hierarchical clustering."
      )
    },
    "w_networkCooc" = {
      req(values$netVis)
      txt <- paste0(
        txt,
        "The co-occurrences of the most ",
        input$nMax,
        " frequent words were measured across ",
        input$w_groupNet,
        ". The co-occurrences were normalized using the ",
        input$normalizationCooc,
        " index. The words were then grouped using Louvain community detection algorithm."
      )
    },
    "w_networkTM" = {
      req(values$TMmap)
      txt <- paste0(
        txt,
        "The co-occurrences of the most ",
        input$nMaxTM,
        " frequent words were measured across ",
        input$w_groupTM,
        ". The co-occurrences were normalized using the association index. The words were then grouped using Louvain community detection algorithm."
      )
    },
    "w_w2v_similarity" = {
      req(values$w2vNetworkPlot)
      txt <- paste0(
        txt,
        "The ",
        input$w_w2v_similarityN,
        " most frequent target words were selected, and for each of them, the 10 words with the highest cosine similarity were identified."
      )
    },
    "d_tm_estim" = {
      req(values$TMestim_result)
      txt <- paste0(
        txt,
        "The Topic Model was estimated using the ",
        input$nTmEstim,
        " frequent words identified by ",
        input$top_byEstim,
        " measure."
      )
    },
    "d_polDet" = {
      req(values$docPolPlots)
      txt
    },
    "d_emo" = {
      req(values$emotionBarChart)
      txt
    },
    "d_syntactic" = {
      req(values$syntacticResults)
      txt <- paste0(txt, "Syntactic complexity was computed using dependency parsing metrics.")
    },
    "d_svo" = {
      req(values$svoResults)
      txt <- paste0(txt, "Subject-Verb-Object triplets were extracted using dependency parsing.")
    },
    "ot_vocabulary" = {
      req(values$otVocab)
      txt <- paste0(txt, "Each period was measured on its own documents, with the same statistics as the corpus Overview.")
    },
    "ot_sentiment" = {
      req(values$otSent)
      txt <- paste0(
        txt, "Polarity is summarised per period as: ", input$otSentStat,
        ". Emotions are reported as: ", input$otSentEmotionValue, "."
      )
    },
    "ot_keyness" = {
      req(values$otKey)
      txt <- paste0(
        txt, "Each period was compared against: ",
        if (identical(values$otKey$mode, "previous")) "the previous period" else "the rest of the corpus",
        ". The ", values$otKey$top_n, " terms with the highest keyness were kept for each period."
      )
    },
    "ot_evolution" = {
      req(values$otEvo)
      txt <- paste0(
        txt, "Themes in consecutive time slices were linked with a coverage versus importance balance (alpha) of ",
        values$otEvo$alpha, ", a minimum lineage strength (theta) of ", values$otEvo$theta,
        ", and at most ", input$otEvoTopK, " successors per theme."
      )
    },
    "d_aspect" = {
      req(values$aspectSent)
      txt <- paste0(txt, "Opinion words come from the ", input$aspectLexiconModel, " lexicon.")
    },
    {
      ""
    }
  )
  return(txt)
}

## Async-ready preparation: captures the plot and builds the prompt; gemini_ai() runs in a future worker
geminiPrepareImage <- function(
  obj,
  type = "vis",
  prompt = "Explain the topics in this map",
  key,
  desc = NULL,
  values
) {
  ## Check Computer configuration to work with TALL AI
  ### Internet Connection
  if (!is_online()) {
    return(list(error = "\u26a0\ufe0f **Note**: TALL AI requires an active internet connection to work."))
  }
  ### Chromium Browser
  if (is.null(values$Chrome_url)) {
    return(list(error = "\u26a0\ufe0f **Note**: TALL AI requires a **Chrome-based browser** (such as Google Chrome or Microsoft Edge) installed on your computer to work correctly."))
  }
  ### Gemini API key
  if (!key) {
    return(list(error = 'To access this feature, please provide a valid Gemini AI API key. You can obtain your API key by visiting the official <a href="https://aistudio.google.com/" target="_blank">Google AI Studio website</a>.'))
  }

  if (!is.null(desc)) {
    prompt <- paste0(prompt, desc, collapse = ". ")
  }

  # Snapshot API key for the future worker (env vars don't propagate)
  api_key <- Sys.getenv("GEMINI_API_KEY")

  tmpdir <- tempdir()
  owd <- setwd(tmpdir)
  on.exit(setwd(owd))
  file_path <- paste0(tempfile(), ".png", collapse = "")

  ## A failed capture is reported in the TALL AI box. It runs in the Ask TALL
  ## AI observer, where an uncaught error closes the session; and plot2png()
  ## must not hand Gemini a placeholder as if it were the plot.
  captured <- tryCatch({
    switch(
      type,
      "vis" = {
        suppressWarnings(plot2png(
          obj, filename = file_path, type = "vis", dpi = 150, height = 7,
          on_error = "stop"
        ))
      },
      "plotly" = {
        suppressWarnings(plot2png(
          obj, filename = file_path, type = "plotly", dpi = 150, height = 7,
          on_error = "stop"
        ))
      },
      "text" = {
        file_path <- NULL
      },
      "multi" = {
        file_path <- obj
      },
      "html" = {
        html_name <- tempfile(fileext = ".html")
        htmltools::save_html(obj, html_name)
        tallShot(html_name, zoom = 150 / 96, file = file_path)
        unlink(html_name)
        unlink(paste0(tools::file_path_sans_ext(html_name), "_files"), recursive = TRUE)
      },
      "ggplot2" = {
        ggsave(
          filename = file_path, plot = obj,
          dpi = 72, height = 7, width = 14, bg = "transparent"
        )
      }
    )
    NULL
  }, error = function(e) e)
  if (inherits(captured, "error")) {
    return(list(error = paste("\u26a0\ufe0f", conditionMessage(captured))))
  }

  return(list(
    image = file_path,
    prompt = prompt,
    model = values$gemini_api_model,
    outputSize = values$gemini_output_size,
    api_key = api_key
  ))
}

## Async-ready preparation: builds prompt, converts plots, returns data for future
geminiPrepare <- function(
  values,
  activeTab,
  gemini_additional,
  gemini_model_parameters,
  input
) {
  # Build desc
  if (gemini_additional != "") {
    desc <- paste0(
      values$corpus_description,
      gemini_additional,
      gemini_model_parameters,
      collapse = ". "
    )
  } else {
    desc <- paste0(
      values$corpus_description,
      gemini_model_parameters,
      collapse = ". "
    )
  }
  prompt <- tallAiPrompts(values, activeTab)

  # Map activeTab to reactive field name
  field <- switch(
    activeTab,
    "overview" = "overviewGemini",
    "kwic" = "contextGemini",
    "ca" = "caGemini",
    "w_networkCooc" = "w_networkGemini",
    "w_networkTM" = "w_networkTMGemini",
    "w_w2v_similarity" = "w_w2vGemini",
    "d_tm_estim" = "tmGemini",
    "d_polDet" = "d_polDet_Gemini",
    "d_emo" = "d_emo_Gemini",
    "d_syntactic" = "d_syntactic_Gemini",
    "d_svo" = "d_svo_Gemini",
    "ot_vocabulary" = "otVocabGemini",
    "ot_sentiment" = "otSentGemini",
    "ot_keyness" = "otKeyGemini",
    "ot_evolution" = "otEvoGemini",
    "d_aspect" = "aspectGemini",
    NULL
  )

  if (is.null(field)) {
    return(list(field = "overviewGemini", error = "Unsupported analysis tab"))
  }

  # Tab-specific image preparation
  prep <- switch(
    activeTab,
    "overview" = {
      req(values$VbData)
      geminiPrepareImage(
        obj = values$VbData, type = "text",
        prompt = prompt, key = values$geminiAPI, desc = desc, values = values
      )
    },
    "kwic" = {
      req(values$contextNetwork)
      geminiPrepareImage(
        obj = values$contextNetwork, type = "vis",
        prompt = prompt, key = values$geminiAPI, desc = desc, values = values
      )
    },
    "ca" = {
      req(values$plotCA)
      geminiPrepareImage(
        obj = values$plotCA, type = "plotly",
        prompt = prompt, key = values$geminiAPI, desc = desc, values = values
      )
    },
    "w_networkCooc" = {
      req(values$netVis)
      geminiPrepareImage(
        obj = values$netVis, type = "vis",
        prompt = prompt, key = values$geminiAPI, desc = desc, values = values
      )
    },
    "w_networkTM" = {
      req(values$TMmap)
      geminiPrepareImage(
        obj = plotTM(values$TM$df, size = 0.5, gemini = TRUE), type = "plotly",
        prompt = prompt, key = values$geminiAPI, desc = desc, values = values
      )
    },
    "w_w2v_similarity" = {
      req(values$w2vNetworkPlot)
      p1 <- values$w2vNetworkPlot
      p2 <- values$w2vUMAPplot
      files <- unlist(lapply(c("similarity", "umqp"), function(x) {
        paste0(tempdir(), "/", x, ".png")
      }))
      suppressWarnings(plot2png(
        p1, filename = files[1], type = "vis", dpi = 150, height = 7
      ))
      suppressWarnings(plot2png(
        p2, filename = files[2], type = "plotly", dpi = 150, height = 7
      ))
      geminiPrepareImage(
        obj = files, type = "multi",
        prompt = prompt, key = values$geminiAPI, desc = desc, values = values
      )
    },
    "d_tm_estim" = {
      req(values$TMestim_result)
      tmPlot <- topicGplot(
        values$TMestim_result$beta, nPlot = 10, type = "beta"
      )
      geminiPrepareImage(
        obj = tmPlot, type = "ggplot2",
        prompt = prompt, key = values$geminiAPI, desc = desc, values = values
      )
    },
    "d_polDet" = {
      req(values$docPolPlots)
      p1 <- values$sentimentPieChart
      p2 <- values$docPolPlots$positive %>% layout(showlegend = FALSE)
      p3 <- values$docPolPlots$negative %>% layout(showlegend = FALSE)
      files <- unlist(lapply(c("topic1", "topic2", "topic3"), function(x) {
        paste0(tempdir(), "/", x, ".png")
      }))
      suppressWarnings(plot2png(
        p1, filename = files[1], type = "plotly", dpi = 150, height = 7
      ))
      suppressWarnings(plot2png(
        p2, filename = files[2], type = "plotly", dpi = 150, height = 7
      ))
      suppressWarnings(plot2png(
        p3, filename = files[3], type = "plotly", dpi = 150, height = 7
      ))
      geminiPrepareImage(
        obj = files, type = "multi",
        prompt = prompt, key = values$geminiAPI, desc = desc, values = values
      )
    },
    "d_emo" = {
      req(values$emotionBarChart)
      p1 <- values$emotionBarChart
      p2 <- values$emotionRadarPlot
      p3 <- values$emotionHeatmap
      files <- unlist(lapply(c("emo1", "emo2", "emo3"), function(x) {
        paste0(tempdir(), "/", x, ".png")
      }))
      suppressWarnings(plot2png(
        p1, filename = files[1], type = "plotly", dpi = 150, height = 7
      ))
      suppressWarnings(plot2png(
        p2, filename = files[2], type = "plotly", dpi = 150, height = 7
      ))
      suppressWarnings(plot2png(
        p3, filename = files[3], type = "plotly", dpi = 150, height = 7
      ))
      geminiPrepareImage(
        obj = files, type = "multi",
        prompt = prompt, key = values$geminiAPI, desc = desc, values = values
      )
    },
    "d_syntactic" = {
      req(values$syntacticResults)
      prompt <- paste0(
        prompt,
        " Syntactic complexity metrics (corpus-level averages): ",
        "Mean Sentence Length: ", round(mean(values$syntacticResults$mean_sent_length), 2),
        "; Mean Tree Depth: ", round(mean(values$syntacticResults$mean_tree_depth), 2),
        "; Mean Dependency Distance: ", round(mean(values$syntacticResults$mean_dep_distance), 2),
        "; Mean Clauses per Sentence: ", round(mean(values$syntacticResults$mean_clauses_per_sent), 2),
        "; Subordination Ratio: ", round(mean(values$syntacticResults$subordination_ratio), 2),
        "; Mean Branching Factor: ", round(mean(values$syntacticResults$mean_branching_factor), 2),
        ". Per-document metrics: ",
        merge_df_to_string(head(values$syntacticResults, 20))
      )
      geminiPrepareImage(
        obj = NULL, type = "text",
        prompt = prompt, key = values$geminiAPI, desc = desc, values = values
      )
    },
    "d_svo" = {
      req(values$svoResults)
      top_svo <- head(values$svoResults, 30)
      # Build verb frequency summary
      verb_freq <- values$svoResults %>%
        dplyr::group_by(verb) %>%
        dplyr::summarise(freq = sum(freq), .groups = "drop") %>%
        dplyr::arrange(dplyr::desc(freq)) %>%
        head(15)
      prompt <- paste0(
        prompt,
        " Top SVO triplets (subject-verb-object with frequency): ",
        merge_df_to_string(top_svo),
        ". Most frequent verbs: ",
        paste(paste0(verb_freq$verb, " (", verb_freq$freq, ")"), collapse = ", ")
      )
      geminiPrepareImage(
        obj = NULL, type = "text",
        prompt = prompt, key = values$geminiAPI, desc = desc, values = values
      )
    },
    "ot_vocabulary" = ,
    "ot_sentiment" = ,
    "ot_keyness" = ,
    "ot_evolution" = ,
    "d_aspect" = {
      geminiPrepareImage(
        obj = NULL, type = "text",
        prompt = paste0(prompt, tallAiViewData(values, activeTab)),
        key = values$geminiAPI, desc = desc, values = values
      )
    }
  )

  # Always include field in result
  prep$field <- field
  return(prep)
}

geminiWaitingMessage <- function(values, activeTab) {
  messageTxt <- "⌛ Thinking..."

  switch(
    activeTab,
    "overview" = {
      req(values$VbData)
      values$overviewGemini <- messageTxt
    },
    "kwic" = {
      req(values$contextNetwork)
      values$contextGemini <- messageTxt
    },
    "w_reinclustering" = {
      "Not yet implemented"
    },
    "ca" = {
      req(values$plotCA)
      values$caGemini <- messageTxt
    },
    "w_networkCooc" = {
      req(values$netVis)
      values$w_networkGemini <- messageTxt
    },
    "w_networkTM" = {
      req(values$TMmap)
      values$w_networkTMGemini <- messageTxt
    },
    "w_w2v_similarity" = {
      req(values$w2vNetworkPlot)
      values$w_w2vGemini <- messageTxt
    },
    "d_tm_estim" = {
      req(values$TMestim_result)
      values$tmGemini <- messageTxt
    },
    "d_polDet" = {
      req(values$docPolPlots)
      values$d_polDet_Gemini <- messageTxt
    },
    "d_emo" = {
      req(values$emotionBarChart)
      values$d_emo_Gemini <- messageTxt
    },
    "d_syntactic" = {
      req(values$syntacticResults)
      values$d_syntactic_Gemini <- messageTxt
    },
    "d_svo" = {
      req(values$svoResults)
      values$d_svo_Gemini <- messageTxt
    },
    "ot_vocabulary" = {
      req(values$otVocab)
      values$otVocabGemini <- messageTxt
    },
    "ot_sentiment" = {
      req(values$otSent)
      values$otSentGemini <- messageTxt
    },
    "ot_keyness" = {
      req(values$otKey)
      values$otKeyGemini <- messageTxt
    },
    "ot_evolution" = {
      req(values$otEvo)
      values$otEvoGemini <- messageTxt
    },
    "d_aspect" = {
      req(values$aspectSent)
      values$aspectGemini <- messageTxt
    }
  )
  return(values)
}

geminiSave <- geminiSave <- function(values, activeTab) {
  switch(
    activeTab,
    "overview" = {
      req(values$VbData)
      gemini <- values$overviewGemini
    },
    "kwic" = {
      req(values$contextNetwork)
      gemini <- values$contextGemini
    },
    "w_reinclustering" = {
      "Not yet implemented"
    },
    "ca" = {
      req(values$plotCA)
      gemini <- values$caGemini
    },
    "w_networkCooc" = {
      req(values$netVis)
      gemini <- values$w_networkGemini
    },
    "w_networkTM" = {
      req(values$TMmap)
      gemini <- values$w_networkTMGemini
    },
    "w_w2v_similarity" = {
      req(values$w2vNetworkPlot)
      gemini <- values$w_w2vGemini
    },
    "d_tm_estim" = {
      req(values$TMestim_result)
      gemini <- values$tmGemini
    },
    "d_polDet" = {
      req(values$docPolPlots)
      gemini <- values$d_polDet_Gemini
    },
    "d_emo" = {
      req(values$emotionBarChart)
      gemini <- values$d_emo_Gemini
    },
    "d_syntactic" = {
      req(values$syntacticResults)
      gemini <- values$d_syntactic_Gemini
    },
    "d_svo" = {
      req(values$svoResults)
      gemini <- values$d_svo_Gemini
    },
    "ot_vocabulary" = {
      gemini <- values$otVocabGemini
    },
    "ot_sentiment" = {
      gemini <- values$otSentGemini
    },
    "ot_keyness" = {
      gemini <- values$otKeyGemini
    },
    "ot_evolution" = {
      gemini <- values$otEvoGemini
    },
    "d_aspect" = {
      gemini <- values$aspectGemini
    }
  )
  if (is.null(gemini)) {
    gemini <- "Click 'Ask TALL AI' for help. "
  }

  return(gemini)
}

## The results of the Over Time and Aspect Sentiment views, written into the
## TALL AI prompt (these views send their tables, not a picture).
tallAiViewData <- function(values, activeTab) {
  tbl <- function(label, df, n = 60) {
    if (is.null(df) || nrow(df) == 0) {
      return("")
    }
    df <- as.data.frame(df)
    more <- if (nrow(df) > n) paste0(" (first ", n, " of ", nrow(df), " rows)") else ""
    paste0(" ", label, more, ": ", merge_df_to_string(utils::head(df, n)), ".")
  }
  keep <- function(df, cols) df[, intersect(cols, names(df)), drop = FALSE]
  switch(
    activeTab,
    "ot_vocabulary" = {
      r <- values$otVocab
      paste0(" Periods: ", overTimeAxisSummary(r$axis), ".", tbl("Measures per period", r$table))
    },
    "ot_sentiment" = {
      r <- values$otSent
      paste0(
        " Periods: ", overTimeAxisSummary(r$axis), ".",
        tbl("Polarity per period (class shares in %)", r$periods),
        tbl("Emotions per period (Count and Share %)", r$emotions, 120),
        if (!is.null(r$emotion_note)) paste0(" Note: ", r$emotion_note) else ""
      )
    },
    "ot_keyness" = {
      r <- values$otKey
      top <- r$keyness
      if (nrow(top) > 0) {
        top <- top %>%
          dplyr::group_by(Period) %>%
          dplyr::slice_max(G2, n = 10, with_ties = FALSE) %>%
          dplyr::ungroup()
      }
      paste0(
        " Periods: ", overTimeAxisSummary(r$axis), ".",
        tbl("Periods compared (documents and keywords found)", r$shape),
        tbl("Top keywords of each period", keep(top, c("Period", "Compared with", "token", "G2", "type")), 150),
        if (length(r$thin)) paste0(" Periods with fewer than ", overTimeThinDocs, " documents: ", paste(r$thin, collapse = ", "), ".") else ""
      )
    },
    "ot_evolution" = {
      r <- values$otEvo
      paste0(
        " Periods: ", paste(r$periods, collapse = ", "), ".",
        tbl("Themes", keep(r$themes, c("Period", "Theme", "Fuzzy size", "Terms", "Pattern")), 80),
        tbl("Lineages kept", keep(r$lineages, c("From period", "To period", "Source", "Target", "Lineage strength", "Pattern")), 80),
        tbl("Pathways", r$pathways, 20)
      )
    },
    "d_aspect" = {
      r <- values$aspectSent
      tbl("Aspects", r$aspects, 40)
    },
    ""
  )
}

merge_df_to_string <- function(df) {
  # Check if the input has at least two columns
  if (ncol(df) < 2) {
    stop("The data frame must have at least two columns.")
  }

  # Ensure the input is a data frame
  df <- as.data.frame(df)

  # Format column by column: apply() would coerce the frame to a padded
  # character matrix ("Documents:    444.00")
  cols <- lapply(df, function(x) {
    if (is.numeric(x)) {
      format(round(x, 3), trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
    } else {
      as.character(x)
    }
  })

  if (length(cols) == 2) {
    # Two columns: "param: value"
    row_strings <- paste0(cols[[1]], ": ", cols[[2]])
  } else {
    # Wider tables: every column, named ("subject=it, verb=be, ...")
    row_strings <- do.call(
      paste,
      c(Map(function(name, x) paste0(name, "=", x), names(df), cols), sep = ", ")
    )
  }

  # Concatenate all row strings using "; " as separator
  final_string <- paste(row_strings, collapse = "; ")

  return(final_string)
}

copy_to_clipboard <- function(x) {
  # Check the operating system
  sys_info <- Sys.info()
  os_type <- tolower(sys_info["sysname"])

  # Convert the object to a string if it is not already
  if (!is.character(x)) {
    x <- capture.output(print(x))
  }

  # Copy to clipboard based on the operating system
  if (os_type == "windows") {
    writeClipboard(x)
  } else if (os_type == "darwin") {
    # macOS
    con <- pipe("pbcopy", "w")
    writeLines(x, con)
    close(con)
  } else if (os_type == "linux") {
    # Use xclip or xsel, if available
    if (nzchar(Sys.which("xclip"))) {
      con <- pipe("xclip -selection clipboard", "w")
      writeLines(x, con)
      close(con)
    } else if (nzchar(Sys.which("xsel"))) {
      con <- pipe("xsel --clipboard --input", "w")
      writeLines(x, con)
      close(con)
    } else {
      stop(
        "Neither 'xclip' nor 'xsel' are available. Please install one of them to use the clipboard on Linux."
      )
    }
  } else {
    stop("Unrecognized or unsupported operating system.")
  }
}

string_to_sentence_df <- function(input_string) {
  # Validate that the input is a character string of length 1. The length/NA
  # checks come first: `||` errors on a condition of length != 1, which closed
  # the app when a Gemini value was NULL or a vector.
  if (!is.character(input_string) || length(input_string) != 1 ||
      is.na(input_string) || nchar(input_string) < 2) {
    return(data.frame(
      TALL_AI = "TALL AI was not performed",
      stringsAsFactors = FALSE,
      row.names = NULL
    ))
  }

  # Split the string by newline character "\n"
  split_sentences <- unlist(strsplit(input_string, split = "\n", fixed = TRUE))

  # Trim whitespace from each sentence
  cleaned_sentences <- trimws(split_sentences)

  # Remove empty entries
  cleaned_sentences <- cleaned_sentences[cleaned_sentences != ""]

  # Convert to data frame
  sentence_df <- data.frame(
    TALL_AI = cleaned_sentences,
    stringsAsFactors = FALSE,
    row.names = NULL
  )

  return(sentence_df)
}


## New function to convert gemini output as HTML blocks
gemini_to_html <- function(text, font_size = "16px", type = "tall_ai") {
  # Remove original leading/trailing whitespace
  text <- trimws(text)

  # Divide text into lines
  lines <- unlist(strsplit(text, "\n", fixed = TRUE))

  # Initialize HTML output with CSS styles including font size
  if (type == "tall_ai") {
    html_lines <- c(
      paste0(
        "<div style='font-family: Arial, sans-serif; line-height: 1.4; margin: 0 auto; padding: 15px; font-size: ",
        font_size,
        ";'>"
      )
    )
  } else {
    html_lines <-
      "<div style='font-family: \"Georgia\", \"Times New Roman\", serif; line-height: 1.8; margin: 0 auto; padding: 15px; font-size: 1.1em;'>"
  }

  in_list <- FALSE
  list_type <- ""
  last_ol_number <- 0  # Track numbering for continued <ol>

  close_list <- function() {
    if (in_list) {
      if (list_type == "ul") {
        html_lines <<- c(html_lines, "</ul>")
      } else {
        html_lines <<- c(html_lines, "</ol>")
      }
      in_list <<- FALSE
    }
  }

  for (i in seq_along(lines)) {
    line <- trimws(lines[i])

    # Skip empty lines
    if (line == "") next

    # Skip horizontal rules (--- or ***)
    if (grepl("^[-*_]{3,}\\s*$", line)) next

    # Markdown header management (lines starting with #, ##, ###, ####)
    if (stringr::str_detect(line, "^#{1,4}\\s+")) {
      close_list()

      header_level <- nchar(stringr::str_extract(line, "^#+"))
      header_text <- stringr::str_replace(line, "^#+\\s+", "")
      header_text <- stringr::str_replace(header_text, "\\s*#+\\s*$", "")
      header_text <- stringr::str_replace_all(header_text, "\\*\\*([^*]+)\\*\\*", "\\1")

      h_tag <- paste0("h", min(header_level + 1, 5))
      h_size <- switch(as.character(header_level),
        "1" = "font-size: 1.3em;",
        "2" = "font-size: 1.15em;",
        "3" = "font-size: 1.05em;",
        "font-size: 1em;"
      )
      html_lines <- c(
        html_lines,
        paste0(
          "<", h_tag, " style='color: #333; border-bottom: 1px solid #007acc; padding-bottom: 4px; margin-bottom: 6px; margin-top: 14px; ", h_size, "'>",
          header_text,
          "</", h_tag, ">"
        )
      )
      next
    }

    # Title management (lines enclosed in ** only)
    if (stringr::str_detect(line, "^\\*\\*[^*]+\\*\\*$")) {
      close_list()

      title_text <- stringr::str_replace_all(line, "^\\*\\*(.+)\\*\\*$", "\\1")
      # Remove leading number+dot if present (e.g. "1. General Summary")
      title_text <- stringr::str_replace(title_text, "^\\d+\\.\\s*", "")
      html_lines <- c(
        html_lines,
        paste0(
          "<h3 style='color: #333; border-bottom: 1px solid #007acc; padding-bottom: 4px; margin-bottom: 6px; margin-top: 14px;'>",
          title_text,
          "</h3>"
        )
      )
      next
    }

    # Managing bulleted lists (starting with * or -)
    if (stringr::str_detect(line, "^\\s*[*\\-]\\s+")) {
      if (!in_list || list_type != "ul") {
        close_list()
        html_lines <- c(
          html_lines,
          "<ul style='margin-bottom: 6px; margin-top: 4px;'>"
        )
        in_list <- TRUE
        list_type <- "ul"
      }

      item_text <- stringr::str_replace(line, "^\\s*[*\\-]\\s+", "")
      item_text <- format_inline_text(item_text, type = type)

      html_lines <- c(
        html_lines,
        paste0("<li style='margin-bottom: 2px;'>", item_text, "</li>")
      )
      next
    }

    # Managing numbered lists (starting with a number followed by a period)
    if (stringr::str_detect(line, "^\\s*\\d+\\.\\s+")) {
      item_number <- as.integer(stringr::str_extract(line, "^\\s*\\d+"))

      if (!in_list || list_type != "ol") {
        close_list()
        # Use start attribute to continue numbering from where we left off
        start_attr <- if (item_number > 1) paste0(" start='", item_number, "'") else ""
        html_lines <- c(
          html_lines,
          paste0("<ol style='margin-bottom: 6px; margin-top: 4px;'", start_attr, ">")
        )
        in_list <- TRUE
        list_type <- "ol"
      }

      last_ol_number <- item_number
      item_text <- stringr::str_replace(line, "^\\s*\\d+\\.\\s+", "")
      item_text <- format_inline_text(item_text, type = type)
      html_lines <- c(
        html_lines,
        paste0("<li style='margin-bottom: 2px;'>", item_text, "</li>")
      )
      next
    }

    # Non-list, non-header line: close any open list
    close_list()

    # Normal paragraph management
    formatted_line <- format_inline_text(line, type = type)
    html_lines <- c(
      html_lines,
      paste0("<p style='margin-bottom: 5px; margin-top: 2px;'>", formatted_line, "</p>")
    )
  }

  # Close any lists that remain open
  close_list()

  # Close the container div
  html_lines <- c(html_lines, "</div>")

  # Merge all lines
  html_result <- paste(html_lines, collapse = "\n")

  return(html_result)
}

# Auxiliary function for formatting inline text
format_inline_text <- function(text, type = "tall_ai") {
  # Bold management (**text**)
  text <- stringr::str_replace_all(
    text,
    "\\*\\*([^*]+)\\*\\*",
    "<strong>\\1</strong>"
  )

  # Italic management (*text*) - only if it is not already in bold
  text <- stringr::str_replace_all(
    text,
    "(?<!\\*)\\*([^*]+)\\*(?!\\*)",
    "<em>\\1</em>"
  )

  if (type == "tall_ai") {
    # Handling text in quotation marks as inline code ("text")
    text <- stringr::str_replace_all(
      text,
      '"([^"]+)"',
      '<code style="background-color: #f4f4f4; padding: 2px 4px; border-radius: 3px; font-family: \'Courier New\', monospace;">\\1</code>'
    )

    # Handling parentheses with percentages or numerical values
    text <- stringr::str_replace_all(
      text,
      "\\(([^)]*%[^)]*)\\)",
      "<span style='color: #007acc; font-weight: bold;'>(\\1)</span>"
    )
  } else {
    # Handling text in quotation marks as inline code ("text")
    text <- stringr::str_replace_all(
      text,
      '"([^"]+)"',
      '<span style="font-weight: bold; color: #2c3e50;">"\\1"</span>'
    )

    # Handling parentheses with percentages or numerical values
    text <- stringr::str_replace_all(
      text,
      "\\(([^)]*%[^)]*)\\)",
      "<span style='font-weight: bold;'>(\\1)</span>"
    )
  }

  return(text)
}

### token counter for gemini
estimate_gemini_tokens <- function(text) {
  # Function to estimate the number of tokens for Gemini API
  # Parameter: text - text string to analyze

  if (!is.character(text) || length(text) == 0) {
    return(0)
  }

  # Combine everything into a single string if it's a vector
  if (length(text) > 1) {
    text <- paste(text, collapse = " ")
  }

  # Handle empty strings or strings with only whitespace
  text <- trimws(text)
  if (nchar(text) == 0) {
    return(0)
  }

  # Text preprocessing
  # Remove multiple spaces
  text <- gsub("\\s+", " ", text)

  # Count special characters that might be separate tokens
  special_chars <- length(gregexpr(
    "[{}()\\[\\]<>.,;:!?\"'`@#$%^&\\*\\+=|\\~-]",
    text
  )[[1]])
  if (
    special_chars == 1 &&
      attr(
        gregexpr("[{}()\\[\\]<>.,;:!?\"'`@#$%^&\\*\\+=|\\~-]", text)[[1]],
        "match.length"
      ) ==
        -1
  ) {
    special_chars <- 0
  }

  # Count numbers (often tokenized separately)
  numbers <- length(gregexpr("\\b\\d+\\b", text)[[1]])
  if (
    numbers == 1 &&
      attr(gregexpr("\\b\\d+\\b", text)[[1]], "match.length") == -1
  ) {
    numbers <- 0
  }

  # Split text into words
  words <- unlist(strsplit(text, "\\s+"))
  words <- words[words != ""] # Remove empty strings

  if (length(words) == 0) {
    return(0)
  }

  # Estimate tokens based on word length and linguistic characteristics
  token_count <- 0

  # Detect the main language of the text to apply correction factors
  is_cjk <- any(grepl(
    "[\u4e00-\u9fff\u3040-\u309f\u30a0-\u30ff\uac00-\ud7af]",
    words
  ))
  is_arabic <- any(grepl(
    "[\u0600-\u06ff\u0750-\u077f\u08a0-\u08ff\ufb50-\ufdff\ufe70-\ufeff]",
    words
  ))
  is_cyrillic <- any(grepl("[\u0400-\u04ff]", words))
  is_devanagari <- any(grepl("[\u0900-\u097f]", words))

  for (word in words) {
    # Remove punctuation from the word for calculation
    clean_word <- gsub("[[:punct:]]", "", word)
    word_length <- nchar(clean_word)

    if (word_length == 0) {
      next # Skip if word is only punctuation
    }

    # Handle languages with special writing systems
    if (is_cjk) {
      # Chinese, Japanese, Korean: often 1 character = 1 token
      cjk_chars <- length(gregexpr(
        "[\u4e00-\u9fff\u3040-\u309f\u30a0-\u30ff\uac00-\ud7af]",
        clean_word
      )[[1]])
      if (
        cjk_chars > 0 &&
          attr(
            gregexpr(
              "[\u4e00-\u9fff\u3040-\u309f\u30a0-\u30ff\uac00-\ud7af]",
              clean_word
            )[[1]],
            "match.length"
          )[1] !=
            -1
      ) {
        token_count <- token_count + cjk_chars
      } else {
        # Non-CJK characters in CJK text
        token_count <- token_count + max(1, ceiling(word_length / 4))
      }
    } else if (is_arabic) {
      # Arabic: words may be tokenized differently due to complex morphology
      token_count <- token_count + max(1, ceiling(word_length / 3))
    } else if (is_devanagari) {
      # Hindi/Sanskrit: tokenization based on morphemes
      token_count <- token_count + max(1, ceiling(word_length / 3.5))
    } else {
      # Languages with Latin, Cyrillic, and other alphabets
      if (word_length <= 2) {
        # Very short words (articles, short prepositions)
        token_count <- token_count + 1
      } else if (word_length <= 4) {
        # Short words
        token_count <- token_count + 1
      } else if (word_length <= 7) {
        # Medium words
        token_count <- token_count + 1
      } else if (word_length <= 12) {
        # Long words
        token_count <- token_count + ceiling(word_length / 5)
      } else {
        # Very long words (German compounds, technical terms, etc.)
        if (is_cyrillic) {
          token_count <- token_count + ceiling(word_length / 4)
        } else {
          token_count <- token_count + ceiling(word_length / 4.5)
        }
      }
    }
  }

  # Add tokens for special characters and numbers
  # Special characters are often separate tokens
  token_count <- token_count + ceiling(special_chars * 0.8)

  # Numbers may be tokenized in a special way
  token_count <- token_count + ceiling(numbers * 0.5)

  # Apply language-specific correction factors
  if (is_cjk) {
    # CJK languages might have more efficient tokenization
    token_count <- token_count * 0.9
  } else if (is_arabic) {
    # Arabic has complex morphology that can increase tokens
    token_count <- token_count * 1.15
  } else if (is_devanagari) {
    # Hindi and related languages
    token_count <- token_count * 1.1
  } else if (is_cyrillic) {
    # Russian and other Cyrillic languages
    token_count <- token_count * 1.05
  } else {
    # Languages with Latin alphabet (including accented characters)
    has_accents <- any(grepl(
      "[\u00c0-\u017f\u1ea0-\u1ef9]",
      text,
      ignore.case = TRUE
    ))
    if (has_accents) {
      token_count <- token_count * 1.08
    }
  }

  # Round and ensure it's at least 1 if there's any text
  token_count <- max(1, round(token_count))

  return(token_count)
}
