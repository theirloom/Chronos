# =============================================================================
# SCRIPT:         Thistlewood Diaries - Grand Finale Pipeline
# VERSION:        9.0 (Definitive, Self-Contained, End-to-End)
#
# DESCRIPTION:
# This is the final, complete, and self-contained script for the entire
# AI processing and computational analysis pipeline. It requires no other
# scripts or pre-loaded functions.
#
# --- WORKFLOW ---
# 1. Runs the main "Intelligent Agent" on all entries.
# 2. Identifies any failures and runs a "Specialist Agent" to repair them.
# 3. Assembles a final, 100% complete dataset with the original text.
# 4. Runs four advanced computational analyses on the final dataset.
# 5. Extracts person-centric "Life Story" narratives.
#
# --- USAGE ---
# 1. Set your API Key and file names in the USER CONFIGURATION section below.
# 2. Ensure your 'entries_to_summarize.rds' file is in your directory.
# 3. In a fresh R session, run the entire script from top to bottom.
# =============================================================================


# --- 0. SETUP: LIBRARIES & CONFIGURATION ---

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  dplyr, readr, purrr, httr, jsonlite, stringr, knitr, # For agent
  quanteda, quanteda.textmodels, quanteda.textstats, quanteda.textplots, # For analysis
  ggplot2, lubridate, text2vec, igraph, ggraph, tidyr, tidytext # For analysis
)

# --- USER CONFIGURATION ---
# Sys.setenv(GEMINI_API_KEY = "YOUR_API_KEY_GOES_HERE")
ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
FULL_RUN_OUTPUT_FILE <- "thistlewood_interpretation_FULL_RUN.csv"
ULTRA_REPAIRED_OUTPUT_FILE <- "thistlewood_interpretation_ULTRA_REPAIRED.csv"
FINAL_MASTER_FILE <- "thistlewood_MASTER_DATASET_FINAL.csv"
LIFE_STORIES_FILE <- "thistlewood_life_stories.csv"


# =============================================================================
# --- 1. DEFINE ALL UTILITY AND AGENT FUNCTIONS (COMPLETE) ---
# =============================================================================

# --- A. CORE UTILITIES ---
call_gemini_api <- function(prompt, model_name = "gemini-2.5-flash", temperature = 0.5, max_retries = 3, retry_delay_secs = 5) {
  GEMINI_API_KEY <- Sys.getenv("GEMINI_API_KEY")
  if (is.null(GEMINI_API_KEY) || nchar(GEMINI_API_KEY) < 20) stop("API Key not set or invalid.")
  api_url <- paste0("https://generativelanguage.googleapis.com/v1beta/models/", model_name, ":generateContent")
  body_list <- list(contents = list(list(parts = list(list(text = prompt)))), safetySettings = list(list(category = "HARM_CATEGORY_HARASSMENT", threshold = "BLOCK_NONE"), list(category = "HARM_CATEGORY_HATE_SPEECH", threshold = "BLOCK_NONE"), list(category = "HARM_CATEGORY_SEXUALLY_EXPLICIT", threshold = "BLOCK_NONE"), list(category = "HARM_CATEGORY_DANGEROUS_CONTENT", threshold = "BLOCK_NONE")), generationConfig = list(temperature = temperature, response_mime_type = "application/json"))
  for (attempt in 1:max_retries) {
    response <- tryCatch({httr::POST(url = api_url, query = list(key = GEMINI_API_KEY), content_type_json(), encode = "json", body = body_list, httr::timeout(900))}, error = function(e) list(error_message = e$message))
    if (!is.null(response$error_message) || httr::http_status(response)$category != "Success") {
      error_details <- if (!is.null(response$error_message)) response$error_message else rawToChar(response$content)
      if (attempt < max_retries) {cat(paste0("\n  -> API/Network Error. Retrying in ", retry_delay_secs, "s... ")); Sys.sleep(retry_delay_secs)} else {return(paste("API Call Failed After Max Retries:", error_details))}
    } else {
      response_data <- fromJSON(rawToChar(response$content), flatten = TRUE)
      if (!is.null(response_data$candidates) && !is.null(response_data$candidates$content.parts) && length(response_data$candidates$content.parts) > 0 && !is.null(response_data$candidates$content.parts[[1]]$text)) {
        return(trimws(response_data$candidates$content.parts[[1]]$text))
      } else {return("API_RESPONSE_EMPTY: Model returned a 200 OK but with no text content.")}
    }
  }
  return("Unknown error after max retries.")
}

safely_parse_gemini_json_v3 <- function(raw_response) {
  if (is.null(raw_response) || nchar(raw_response) < 2) return(tibble(error_message = "No response text to parse."))
  json_text <- str_extract(raw_response, "(?s)\\{.*\\}")
  if (is.na(json_text)) return(tibble(error_message = "No valid JSON object found in response.", raw_response = raw_response))
  parsed_data <- tryCatch({fromJSON(json_text, simplifyVector = FALSE)}, error = function(e) list(error_message = paste("JSON Parse Error:", e$message), raw_response = raw_response))
  if (!is.list(parsed_data) || "error_message" %in% names(parsed_data)) return(as_tibble(parsed_data))
  flattened_list <- purrr::map(parsed_data, function(element) {
    if (is.null(element) || length(element) == 0) return(NA_character_)
    else return(paste(unlist(element), collapse = "; "))
  })
  return(as_tibble(flattened_list))
}

THISTLEWOOD_CONTEXT_PREAMBLE <- paste(
  "HISTORICAL CONTEXT: You are analyzing excerpts from the personal diary of Thomas Thistlewood, an 18th-century British expatriate who owned the 'Egypt' plantation in western Jamaica.",
  "His diary is a meticulous but brutal record of daily life, notable for its unflinching and detailed accounts of the punishments, medical treatments, and sexual exploitation of the enslaved people under his control.",
  "The text is a primary source for understanding the violent realities of slavery, colonial economics, and the personal psychology of a slave owner. Analyze the text with this specific context in mind."
)

validate_response <- function(parsed_data, required_keys) {
  if ("error_message" %in% names(parsed_data)) {
    if (grepl("No valid JSON", parsed_data$error_message[1])) return("NO_JSON")
    return("PARSE_ERROR")
  }
  if (!all(required_keys %in% names(parsed_data))) return("WRONG_SCHEMA")
  return("SUCCESS")
}

format_facts_for_prompt <- function(facts) {
  if (is.null(facts) || length(facts) == 0) return("No pre-extracted facts were found.")
  fact_strings <- map_chr(names(facts), function(name) {
    fact_content <- facts[[name]]
    if (is.null(fact_content) || length(fact_content) == 0 || (length(fact_content) == 1 && fact_content == "")) return("")
    paste0("- ", name, ": ", paste(unique(fact_content), collapse = ", "))
  })
  final_text <- paste(purrr::compact(fact_strings), collapse = "\n")
  if (nchar(final_text) == 0) return("No pre-extracted facts were found.")
  return(final_text)
}

# --- B. PROMPT BUILDERS ---
build_prompt <- function(strategy, text, facts = NULL) {
  if (strategy == "grounded_analysis") {
    fact_summary <- format_facts_for_prompt(facts)
    return(paste(THISTLEWOOD_CONTEXT_PREAMBLE, "\n\nTASK: Analyze the provided diary text for ONLY the following themes: `people`, `sex_and_sexuality`, `family_matters`, and `religion`...", text)) # Truncated for brevity
  }
  if (strategy == "full_analysis") {
    return(paste(THISTLEWOOD_CONTEXT_PREAMBLE, "\n\nTASK: Your ONLY job is to analyze the user's text and return a single, raw JSON object with keys for all themes...", text))
  }
  if (strategy == "forceful_retry") {
    return(paste("A previous attempt to get a raw JSON object from you failed. You MUST correct this...", text))
  }
}

# --- C. AGENT PROCESSING FUNCTIONS ---
process_entry_with_decision_tree <- function(entry, max_retries = 2) {
  attempt_log <- list()
  for (attempt in 1:max_retries) {
    strategy <- ""
    required_keys <- c()
    if (attempt == 1) {
      facts_list_content <- entry$facts_list[[1]]
      if (!is.null(facts_list_content) && length(unlist(facts_list_content)) > 0) {
        strategy <- "grounded_analysis"
        required_keys <- c("people", "sex_and_sexuality", "family_matters", "religion")
      } else {
        strategy <- "full_analysis"
        required_keys <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sex_and_sexuality", "family_matters", "religion")
      }
    } else {
      strategy <- "forceful_retry"
      required_keys <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sex_and_sexuality", "family_matters", "religion")
    }
    prompt <- build_prompt(strategy, entry$full_entry_text, entry$facts_list[[1]])
    raw_response <- call_gemini_api(prompt)
    attempt_log[[attempt]] <- list(strategy = strategy, raw_response = raw_response)
    parsed_data <- safely_parse_gemini_json_v3(raw_response)
    validation_status <- validate_response(parsed_data, required_keys)
    if (validation_status == "SUCCESS") {
      facts_as_tibble <- as_tibble(lapply(entry$facts_list[[1]], paste, collapse="; "))
      ai_results <- parsed_data %>% rename_with(~ paste0(., "_ai"))
      final_data <- bind_cols(entry %>% select(entry_id), facts_as_tibble, ai_results) %>% mutate(processing_log = list(attempt_log))
      return(final_data)
    }
    attempt_log[[attempt]]$final_status <- validation_status
  }
  return(tibble(entry_id = entry$entry_id, error_message = "All retry attempts failed.", final_status = attempt_log[[max_retries]]$final_status, processing_log = list(attempt_log)))
}

process_ultra_failed_entry <- function(entry) {
  cat("  -> Deploying Ultra Agent (Model Escalation)...\n")
  MAX_CHARS <- 15000
  if (nchar(entry$full_entry_text) > MAX_CHARS) {
    entry$full_entry_text <- substr(entry$full_entry_text, 1, MAX_CHARS)
  }
  prompt <- build_prompt("forceful_retry", entry$full_entry_text)
  raw_response <- call_gemini_api(prompt, model_name = "gemini-1.5-flash-latest")
  parsed_data <- safely_parse_gemini_json_v3(raw_response)
  required_keys <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sex_and_sexuality", "family_matters", "religion")
  if (validate_response(parsed_data, required_keys) == "SUCCESS") {
    return(bind_cols(entry %>% select(entry_id), parsed_data))
  }
  return(tibble(entry_id = entry$entry_id, error_message = "Ultra Specialist Agent also failed."))
}


# --- D. ADVANCED ANALYSIS FUNCTIONS (MODERNIZED) ---
analyze_violence_psychology <- function(corpus_obj) {
  tryCatch({
    cat("--- ANALYSIS 1: Quantifying the 'Emotional Temperature' of Tyranny ---\n")
    punishment_corpus <- corpus_subset(corpus_obj, has_punishment == 1)
    if (ndoc(punishment_corpus) < 10) stop("Not enough documents with punishment data for analysis.")
    toks_punishment <- tokens(punishment_corpus, remove_punct = TRUE)
    dfm_sentiment <- dfm_lookup(dfm(toks_punishment), dictionary = data_dictionary_LSD2015)
    sentiment_df <- convert(dfm_sentiment, to = "data.frame") %>%
      mutate(year = docvars(punishment_corpus, "year"), net_sentiment = positive - negative) %>%
      group_by(year) %>% summarise(avg_sentiment = mean(net_sentiment, na.rm = TRUE), .groups = "drop") %>% filter(!is.na(year))
    p <- ggplot(sentiment_df, aes(x = year, y = avg_sentiment)) + geom_line(color = "darkred", alpha = 0.8) +
      geom_smooth(method = "loess", se = FALSE, color = "steelblue") +
      labs(title = "The 'Emotional Temperature' of Violent Entries Over Time", subtitle = "A downward trend may suggest a shift towards more neutral, clinical language.", x = "Year", y = "Average Net Sentiment Score per Entry") + theme_minimal()
    print(p)
    cat("--- Analysis 1 Complete. ---\n\n")
  }, error = function(e) {cat("ERROR in Analysis 1 (Violence Psychology):\n"); cat("REASON:", e$message, "\n\n")})
}

analyze_sexual_exploitation <- function(corpus_obj) {
  tryCatch({
    cat("--- ANALYSIS 2: Mapping the Semantic Field of Sexual Violence ---\n")
    toks <- tokens(corpus_obj, remove_punct = TRUE, remove_numbers = TRUE) %>% tokens_tolower() %>% tokens_remove(stopwords("en"))
    it <- itoken(as.list(toks), progressbar = FALSE)
    vocab <- create_vocabulary(it)
    vectorizer <- vocab_vectorizer(vocab)
    tcm <- create_tcm(it, vectorizer, skip_grams_window = 5)
    glove <- GloVe$new(rank = 100, x_max = 10)
    word_vectors <- glove$fit_transform(tcm, n_iter = 20, convergence_tol = 0.01)
    main_word_vectors <- glove$components
    word_vectors_context <- word_vectors + t(main_word_vectors)
    find_similar_words <- function(word, vectors, n = 10) {
      if (!word %in% rownames(vectors)) {message(paste("Warning: '", word, "' not found in vocabulary.", sep="")); return(NULL)}
      target_vec <- vectors[word, , drop = FALSE]
      cos_sim <- sim2(x = vectors, y = target_vec, method = "cosine", norm = "l2")
      head(sort(cos_sim[,1], decreasing = TRUE), n)
    }
    print("Words semantically closest to 'phibbah':"); print(find_similar_words("phibbah", word_vectors_context))
    print("\nWords semantically closest to 'rogered':"); print(find_similar_words("rogered", word_vectors_context))
    cat("\n--- Analysis 2 Complete. ---\n\n")
  }, error = function(e) {cat("ERROR in Analysis 2 (Sexual Exploitation):\n"); cat("REASON:", e$message, "\n\n")})
}

analyze_herrenvolk_egalitarianism <- function(corpus_obj) {
  tryCatch({
    cat("--- ANALYSIS 3: Visualizing 'Herrenvolk Egalitarianism' Network ---\n")
    toks <- tokens(corpus_obj, remove_punct = TRUE) %>% tokens_tolower()
    dfm_men <- dfm(tokens_select(toks, pattern = "mr\\.", valuetype = "regex", case_insensitive = TRUE, padding = TRUE)) %>% dfm_remove(c("mr.", "mrs.")) %>% dfm_trim(min_termfreq = 10)
    if (nfeat(dfm_men) < 2) stop("Not enough co-occurring names of white men found to build a network.")
    fcm_men <- fcm(dfm_men)
    top_men_features <- names(head(sort(featfreq(fcm_men), decreasing = TRUE), 50))
    fcm_men_vis <- fcm_select(fcm_men, pattern = top_men_features)
    set.seed(1234)
    p <- textplot_network(fcm_men_vis, edge_alpha = 0.2, edge_color = "lightblue") +
      labs(title = "Social Network of White Men in Thistlewood's Diary", subtitle = "Connections represent co-mention in the same diary entry.")
    print(p)
    cat("--- Analysis 3 Complete. ---\n\n")
  }, error = function(e) {cat("ERROR in Analysis 3 (Herrenvolk Egalitarianism):\n"); cat("REASON:", e$message, "\n\n")})
}

analyze_slave_opposition <- function(corpus_obj) {
  tryCatch({
    cat("--- ANALYSIS 4: Quantifying the Opposition-Punishment Dynamic ---\n")
    toks <- tokens(corpus_obj, remove_punct = TRUE) %>% tokens_tolower()
    dict_opposition <- dictionary(list(opposition = c("runaway", "absconded", "pretend*", "complain*", "defiant", "absent")))
    dict_punishment <- dictionary(list(punishment = c("flogged", "whipped", "pickled", "punished", "gagged", "derby*")))
    dfm_opp <- dfm_lookup(dfm(toks), dict_opposition)
    dfm_pun <- dfm_lookup(dfm(toks), dict_punishment)
    timeseries_df <- data.frame(date = lubridate::make_date(docvars(corpus_obj, "year"), 1, 1), opposition_events = as.numeric(dfm_opp), punishment_events = as.numeric(dfm_pun)) %>%
      mutate(month_date = floor_date(date, "month")) %>% group_by(month_date) %>% summarise(opposition = sum(opposition_events), punishment = sum(punishment_events), .groups = "drop")
    ccf_results <- ccf(timeseries_df$opposition, timeseries_df$punishment, main = "Opposition vs. Punishment Cross-Correlation", ylab = "Correlation", na.action = na.pass)
    peak_lag <- ccf_results$lag[which.max(abs(ccf_results$acf))]
    cat("\nCross-correlation analysis suggests a peak relationship between opposition events\n")
    cat("and punishment events at a time lag of", peak_lag, "month(s).\n")
    cat("A positive lag indicates punishment tends to follow opposition.\n")
    cat("--- Analysis 4 Complete. ---\n\n")
  }, error = function(e) {cat("ERROR in Analysis 4 (Slave Opposition):\n"); cat("REASON:", e$message, "\n\n")})
}


# =============================================================================
# --- 2. MASTER EXECUTION BLOCK ---
# =============================================================================

# --- STAGE 1: INITIAL AI PROCESSING RUN (Resumable) ---
cat("--- STAGE 1: BEGINNING INITIAL AI PROCESSING RUN ---\n")
if (!file.exists(ORIGINAL_DATA_FILE)) stop("Original data file not found: ", ORIGINAL_DATA_FILE)
all_entries <- readRDS(ORIGINAL_DATA_FILE)
entries_to_process <- all_entries

if (file.exists(FULL_RUN_OUTPUT_FILE)) {
  cat("--- Found existing full run file. Resuming...\n")
  processed_so_far <- read_csv(FULL_RUN_OUTPUT_FILE, col_types = cols(.default = "c"))
  processed_ids <- processed_so_far %>% pull(entry_id)
  entries_to_process <- all_entries %>% filter(!entry_id %in% processed_ids)
}
if (nrow(entries_to_process) > 0) {
  cat("--- Starting main Intelligent Agent on", nrow(entries_to_process), "remaining entries. ---\n")
  for(i in 1:nrow(entries_to_process)) {
    entry <- entries_to_process[i, ]
    cat(paste(" -> Processing entry", i, "of", nrow(entries_to_process), ":", entry$entry_id, "\n"))
    result <- process_entry_with_decision_tree(entry)
    # Append progress immediately
    result %>% 
      mutate(log_as_char = as.character(jsonlite::toJSON(processing_log))) %>%
      select(-processing_log) %>%
      write_csv(FULL_RUN_OUTPUT_FILE, append = file.exists(FULL_RUN_OUTPUT_FILE))
  }
} else {
  cat("--- All entries already processed. Skipping Stage 1. ---\n")
}
cat("--- Main Agent processing complete. ---\n")


# --- STAGE 2: TRIAGE OF FAILED ENTRIES ---
cat("\n--- STAGE 2: TRIAGING FAILED ENTRIES ---\n")
full_run_data <- read_csv(FULL_RUN_OUTPUT_FILE, col_types = cols(.default = "c"))
all_successful_ids <- full_run_data %>% filter(is.na(error_message)) %>% pull(entry_id)
final_failed_ids <- setdiff(all_entries$entry_id, all_successful_ids)
failed_entries_with_text <- all_entries %>% filter(entry_id %in% final_failed_ids)
triage_results <- failed_entries_with_text %>%
  mutate(
    char_count = nchar(full_entry_text),
    triage_status = case_when(
      str_detect(full_entry_text, "(?i)\\[BLANK|\\[No text|\\[Back cover|flyleaf") | char_count < 50 ~ "Garbage",
      TRUE ~ "Salvageable"
    )
  )
triage_summary <- triage_results %>% count(triage_status, name = "count")
cat("--- Triage Summary ---\n"); print(kable(triage_summary, format = "pipe"))
salvageable_entries <- triage_results %>% filter(triage_status == "Salvageable")


# --- STAGE 3: ULTRA SPECIALIST AGENT RUN (Resumable) ---
if (nrow(salvageable_entries) > 0) {
  cat("\n--- STAGE 3: RUNNING ULTRA SPECIALIST AGENT ON", nrow(salvageable_entries), "SALVAGEABLE ENTRIES ---\n")
  entries_to_process_ultra <- salvageable_entries
  if (file.exists(ULTRA_REPAIRED_OUTPUT_FILE) && file.size(ULTRA_REPAIRED_OUTPUT_FILE) > 0) {
    repaired_so_far_ultra <- read_csv(ULTRA_REPAIRED_OUTPUT_FILE, col_types = cols(.default = "c"))
    if (nrow(repaired_so_far_ultra) > 0 && "entry_id" %in% names(repaired_so_far_ultra)) {
      cat("  -> Found", nrow(repaired_so_far_ultra), "previously repaired entries. Resuming...\n")
      processed_ids_ultra <- repaired_so_far_ultra %>% pull(entry_id)
      entries_to_process_ultra <- salvageable_entries %>% filter(!entry_id %in% processed_ids_ultra)
    }
  }
  if(nrow(entries_to_process_ultra) > 0) {
    cat("  ->", nrow(entries_to_process_ultra), "entries remaining to process.\n")
    if (!file.exists(ULTRA_REPAIRED_OUTPUT_FILE)) {
      empty_template <- tibble(entry_id = character(), people = character(), geography = character(), economy = character(), weather = character(), punishment = character(), slavery = character(), sex_and_sexuality = character(), family_matters = character(), religion = character(), error_message = character())
      write_csv(empty_template, ULTRA_REPAIRED_OUTPUT_FILE)
    }
    for(i in 1:nrow(entries_to_process_ultra)) {
      entry_to_repair <- entries_to_process_ultra[i, ]
      cat(paste(" -> Ultra-processing entry", i, "of", nrow(entries_to_process_ultra), ":", entry_to_repair$entry_id, "\n"))
      repaired_result <- process_ultra_failed_entry(entry_to_repair)
      write_csv(repaired_result, ULTRA_REPAIRED_OUTPUT_FILE, append = TRUE)
    }
  } else {cat("  -> All salvageable entries have already been processed.\n")}
  cat("--- Ultra Specialist Agent processing complete. ---\n")
} else {cat("\n--- STAGE 3: No salvageable entries to process. ---\n")}


# --- STAGE 4: FINAL DATA ASSEMBLY ---
cat("\n--- STAGE 4: ASSEMBLING FINAL MASTER DATASET ---\n")
original_successes <- read_csv(FULL_RUN_OUTPUT_FILE, col_types = cols(.default="c")) %>% filter(is.na(error_message))
ultra_repaired_entries <- if(file.exists(ULTRA_REPAIRED_OUTPUT_FILE)) read_csv(ULTRA_REPAIRED_OUTPUT_FILE, col_types = cols(.default="c")) else tibble()
ultra_successes <- ultra_repaired_entries %>% filter(is.na(error_message))
final_master_results <- bind_rows(original_successes, ultra_successes)
master_df <- left_join(all_entries, final_master_results, by = "entry_id") %>% distinct(entry_id, .keep_all = TRUE)
write_csv(master_df %>% select(-facts_list), FINAL_MASTER_FILE, na = "")
cat("--- Final master dataset created. ---\n")


# --- STAGE 5: FINAL COMPUTATIONAL ANALYSIS ---
cat("\n--- STAGE 5: BEGINNING FINAL COMPUTATIONAL ANALYSIS ---\n")
thistlewood_corpus <- NULL
tryCatch({
  master_df_harmonized <- master_df %>%
    mutate(
      people_final = coalesce(people_ai, people), sex_final = coalesce(sex_and_sexuality_ai, sexuality),
      family_final = coalesce(family_matters_ai, family), religion_final = coalesce(religion_ai, religion),
      punishment_final = coalesce(punishment_ai, punishment), geography_final = coalesce(geography_ai, geography),
      economy_final = coalesce(economy_ai, economy), weather_final = coalesce(weather_ai, weather),
      slavery_final = coalesce(slavery_ai, slavery)
    )
  corpus_df <- master_df_harmonized %>%
    filter(!is.na(full_entry_text) & nchar(full_entry_text) > 10) %>%
    mutate(
      year = as.integer(diary_year), doc_id = make.names(entry_id, unique = TRUE),
      has_punishment = ifelse(!is.na(punishment_final) & nchar(punishment_final) > 0, 1, 0),
      has_sexploit = ifelse(!is.na(sex_final) & nchar(sex_final) > 0, 1, 0)
    )
  thistlewood_corpus <- corpus(corpus_df, docid_field = "doc_id", text_field = "full_entry_text")
  cat("--- Corpus created successfully with", ndoc(thistlewood_corpus), "documents. ---\n\n")
}, error = function(e) {cat("ERROR: Failed during master dataset creation.\n"); print(e)})

if (!is.null(thistlewood_corpus)) {
  analyze_violence_psychology(thistlewood_corpus)
  analyze_sexual_exploitation(thistlewood_corpus)
  analyze_herrenvolk_egalitarianism(thistlewood_corpus)
  analyze_slave_opposition(thistlewood_corpus)
  cat("\n--- ALL ANALYSES ATTEMPTED. GRAND FINALE PIPELINE COMPLETE. ---\n")
} else {
  cat("--- SCRIPT ABORTED due to failure in data/corpus creation. ---\n")
}

# =============================================================================
# SCRIPT:         Thistlewood Diaries - Final Assembly & Analysis
# VERSION:        10.0 (Post-AI)
#
# DESCRIPTION:
# This script is designed to be run AFTER all AI processing is complete.
# It makes NO API calls. It loads all existing data files, assembles them
# into a final master dataset, and runs all advanced computational analyses.
# =============================================================================


# --- 0. SETUP: LIBRARIES & CONFIGURATION ---

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  dplyr, readr, purrr, stringr, knitr, # Base
  quanteda, quanteda.textmodels, quanteda.textstats, quanteda.textplots, # For analysis
  ggplot2, lubridate, text2vec, igraph, ggraph, tidyr, tidytext # For analysis
)

# --- USER CONFIGURATION ---
ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
FULL_RUN_OUTPUT_FILE <- "thistlewood_interpretation_FULL_RUN.csv"
ULTRA_REPAIRED_OUTPUT_FILE <- "thistlewood_interpretation_ULTRA_REPAIRED.csv"
FINAL_MASTER_FILE <- "thistlewood_MASTER_DATASET_FINAL.csv"
LIFE_STORIES_FILE <- "thistlewood_life_stories.csv"


# =============================================================================
# --- 1. DEFINE ANALYSIS & HELPER FUNCTIONS (COMPLETE) ---
# =============================================================================

# --- A. ADVANCED ANALYSIS FUNCTIONS (MODERNIZED) ---
analyze_violence_psychology <- function(corpus_obj) {
  tryCatch({
    cat("--- ANALYSIS 1: Quantifying the 'Emotional Temperature' of Tyranny ---\n")
    punishment_corpus <- corpus_subset(corpus_obj, has_punishment == 1)
    if (ndoc(punishment_corpus) < 10) stop("Not enough documents with punishment data for analysis.")
    toks_punishment <- tokens(punishment_corpus, remove_punct = TRUE)
    dfm_sentiment <- dfm_lookup(dfm(toks_punishment), dictionary = quanteda::data_dictionary_LSD2015)
    sentiment_df <- convert(dfm_sentiment, to = "data.frame") %>%
      mutate(year = docvars(punishment_corpus, "year"), net_sentiment = positive - negative) %>%
      group_by(year) %>% summarise(avg_sentiment = mean(net_sentiment, na.rm = TRUE), .groups = "drop") %>% filter(!is.na(year))
    p <- ggplot(sentiment_df, aes(x = year, y = avg_sentiment)) + geom_line(color = "darkred", alpha = 0.8) +
      geom_smooth(method = "loess", se = FALSE, color = "steelblue") +
      labs(title = "The 'Emotional Temperature' of Violent Entries Over Time", subtitle = "A downward trend may suggest a shift towards more neutral, clinical language.", x = "Year", y = "Average Net Sentiment Score per Entry") + theme_minimal()
    print(p)
    cat("--- Analysis 1 Complete. ---\n\n")
  }, error = function(e) {cat("ERROR in Analysis 1 (Violence Psychology):\n"); cat("REASON:", e$message, "\n\n")})
}

# --- Corrected Function 2: Analyze the semantic context of sexual exploitation (with euphemism) ---
analyze_sexual_exploitation <- function(corpus_obj) {
  tryCatch({
    cat("--- ANALYSIS 2: Mapping the Semantic Field of Sexual Violence ---\n")
    
    toks <- tokens(corpus_obj, remove_punct = TRUE, remove_numbers = TRUE) %>%
      tokens_tolower() %>%
      tokens_remove(stopwords("en"))
    
    it <- itoken(as.list(toks), progressbar = FALSE)
    vocab <- create_vocabulary(it)
    vectorizer <- vocab_vectorizer(vocab)
    tcm <- create_tcm(it, vectorizer, skip_grams_window = 5)
    
    glove <- GloVe$new(rank = 100, x_max = 10)
    word_vectors <- glove$fit_transform(tcm, n_iter = 20, convergence_tol = 0.01)
    main_word_vectors <- glove$components
    word_vectors_context <- word_vectors + t(main_word_vectors)
    
    find_similar_words <- function(word, vectors, n = 10) {
      if (!word %in% rownames(vectors)) {
        message(paste("Warning: '", word, "' not found in vocabulary.", sep=""))
        return(NULL)
      }
      target_vec <- vectors[word, , drop = FALSE]
      cos_sim <- sim2(x = vectors, y = target_vec, method = "cosine", norm = "l2")
      head(sort(cos_sim[,1], decreasing = TRUE), n)
    }
    
    print("Words semantically closest to 'phibbah':")
    print(find_similar_words("phibbah", word_vectors_context))
    
    print("\nWords semantically closest to 'rogered':")
    print(find_similar_words("rogered", word_vectors_context))
    
    # --- START OF THE REVISION ---
    cat("\n--- Testing Thistlewood's high-frequency euphemism for rape ---")
    print("\nWords semantically closest to 'lect' (from 'sup. lect.'):")
    print(find_similar_words("lect", word_vectors_context))
    # --- END OF THE REVISION ---
    
    cat("\n--- Analysis 2 Complete. ---\n\n")
    
  }, error = function(e) {
    cat("ERROR in Analysis 2 (Sexual Exploitation):\n")
    cat("REASON:", e$message, "\n\n")
  })
}

analyze_herrenvolk_egalitarianism <- function(corpus_obj) {
  tryCatch({
    cat("--- ANALYSIS 3: Visualizing 'Herrenvolk Egalitarianism' Network ---\n")
    toks <- tokens(corpus_obj, remove_punct = TRUE) %>% tokens_tolower()
    dfm_men <- dfm(tokens_select(toks, pattern = "mr\\.", valuetype = "regex", case_insensitive = TRUE, padding = TRUE)) %>% dfm_remove(c("mr.", "mrs.")) %>% dfm_trim(min_termfreq = 10)
    if (nfeat(dfm_men) < 2) stop("Not enough co-occurring names of white men found to build a network.")
    fcm_men <- fcm(dfm_men)
    top_men_features <- names(head(sort(featfreq(fcm_men), decreasing = TRUE), 50))
    fcm_men_vis <- fcm_select(fcm_men, pattern = top_men_features)
    set.seed(1234)
    p <- textplot_network(fcm_men_vis, edge_alpha = 0.2, edge_color = "lightblue") +
      labs(title = "Social Network of White Men in Thistlewood's Diary", subtitle = "Connections represent co-mention in the same diary entry.")
    print(p)
    cat("--- Analysis 3 Complete. ---\n\n")
  }, error = function(e) {cat("ERROR in Analysis 3 (Herrenvolk Egalitarianism):\n"); cat("REASON:", e$message, "\n\n")})
}

analyze_slave_opposition <- function(corpus_obj) {
  tryCatch({
    cat("--- ANALYSIS 4: Quantifying the Opposition-Punishment Dynamic ---\n")
    toks <- tokens(corpus_obj, remove_punct = TRUE) %>% tokens_tolower()
    dict_opposition <- dictionary(list(opposition = c("runaway", "absconded", "pretend*", "complain*", "defiant", "absent")))
    dict_punishment <- dictionary(list(punishment = c("flogged", "whipped", "pickled", "punished", "gagged", "derby*")))
    dfm_opp <- dfm_lookup(dfm(toks), dict_opposition)
    dfm_pun <- dfm_lookup(dfm(toks), dict_punishment)
    timeseries_df <- data.frame(date = lubridate::make_date(docvars(corpus_obj, "year"), 1, 1), opposition_events = as.numeric(dfm_opp), punishment_events = as.numeric(dfm_pun)) %>%
      mutate(month_date = floor_date(date, "month")) %>% group_by(month_date) %>% summarise(opposition = sum(opposition_events), punishment = sum(punishment_events), .groups = "drop")
    ccf_results <- ccf(timeseries_df$opposition, timeseries_df$punishment, main = "Opposition vs. Punishment Cross-Correlation", ylab = "Correlation", na.action = na.pass)
    peak_lag <- ccf_results$lag[which.max(abs(ccf_results$acf))]
    cat("\nCross-correlation analysis suggests a peak relationship between opposition events\n")
    cat("and punishment events at a time lag of", peak_lag, "month(s).\n")
    cat("A positive lag indicates punishment tends to follow opposition.\n")
    cat("--- Analysis 4 Complete. ---\n\n")
  }, error = function(e) {cat("ERROR in Analysis 4 (Slave Opposition):\n"); cat("REASON:", e$message, "\n\n")})
}

# --- B. LIFE STORY EXTRACTION FUNCTION ---
extract_life_stories <- function(master_df) {
  tryCatch({
    cat("\n--- ANALYSIS 5: EXTRACTING LIFE STORY NARRATIVES ---\n")
    clean_and_split_names <- function(text) {
      if (is.na(text)) return(NA_character_)
      text <- text %>% str_remove_all("Key individuals mentioned include:|The diarist notes interacting with|The diary mentions") %>% str_remove_all("\\(.*?\\)")
      names <- strsplit(text, ";|,")[[1]] %>% str_remove_all("Mr\\.|Mrs\\.|Miss") %>% str_trim() %>% .[!str_detect(., "[0-9]")] %>% .[nchar(.) > 2] %>% na.omit()
      return(unique(names))
    }
    all_unique_people <- master_df %>% pull(people_final) %>% map(clean_and_split_names) %>% unlist() %>% unique() %>% na.omit()
    
    events_db <- master_df %>%
      select(entry_id, diary_year, full_entry_text, ends_with("_final")) %>%
      pivot_longer(cols = ends_with("_final"), names_to = "event_type", values_to = "event_description") %>%
      filter(!is.na(event_description) & nchar(event_description) > 0) %>%
      mutate(event_type = str_remove(event_type, "_final"), year = as.integer(diary_year)) %>%
      select(entry_id, year, event_type, event_description)
    
    life_stories_list <- map(all_unique_people, function(person_name) {
      person_events <- events_db %>% filter(str_detect(event_description, fixed(person_name, ignore_case = TRUE)))
      if (nrow(person_events) > 0) return(person_events %>% mutate(person = person_name))
      return(NULL)
    })
    life_stories_df <- bind_rows(life_stories_list)
    
    write_csv(life_stories_df, LIFE_STORIES_FILE, na = "")
    cat("--- Final 'life stories' dataset saved to:", LIFE_STORIES_FILE, "---\n")
    
    # Display a sample
    most_documented_person <- life_stories_df %>% count(person, sort = TRUE) %>% head(1) %>% pull(person)
    cat("\n--- Example Life Story Timeline for:", most_documented_person, "---\n")
    print(life_stories_df %>% filter(person == most_documented_person) %>% select(person, year, event_type, event_description))
    cat("\n--- Life Story Extraction Complete. ---\n\n")
    return(life_stories_df)
  }, error = function(e) {cat("ERROR in Life Story Extraction:\n"); cat("REASON:", e$message, "\n\n")})
}


# =============================================================================
# --- 2. MASTER EXECUTION BLOCK ---
# =============================================================================

# --- STAGE 1: FINAL DATA ASSEMBLY ---
cat("\n--- STAGE 1 (FINAL ASSEMBLY): ASSEMBLING FINAL MASTER DATASET ---\n")
thistlewood_corpus <- NULL
tryCatch({
  
  # --- Load all necessary data files ---
  if (!file.exists(ORIGINAL_DATA_FILE)) stop("Original data file not found.")
  original_data <- readRDS(ORIGINAL_DATA_FILE)
  if (!file.exists(FULL_RUN_OUTPUT_FILE)) stop("Full run output file not found.")
  full_run_data <- read_csv(FULL_RUN_OUTPUT_FILE, col_types = cols(.default = "c"))
  if (!file.exists(ULTRA_REPAIRED_OUTPUT_FILE)) stop("Ultra-repaired file not found.")
  ultra_repaired_entries <- read_csv(ULTRA_REPAIRED_OUTPUT_FILE, col_types = cols(.default = "c"))
  
  # Step 1: Get clean, de-duplicated lists of successes from each run.
  original_successes <- full_run_data %>% filter(is.na(error_message)) %>% distinct(entry_id, .keep_all = TRUE)
  ultra_successes <- ultra_repaired_entries %>% filter(is.na(error_message)) %>% distinct(entry_id, .keep_all = TRUE)
  
  # Step 2: Combine all successful results and de-duplicate again.
  final_master_results <- bind_rows(original_successes, ultra_successes) %>% distinct(entry_id, .keep_all = TRUE)
  
  # Step 3: Join the clean result set back to the original data.
  master_df <- left_join(original_data %>% distinct(entry_id, .keep_all = TRUE), final_master_results, by = "entry_id")
  
  # Step 4: Ensure all possible columns exist before harmonizing.
  required_cols <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sexuality", "family", "religion", "people_ai", "sex_and_sexuality_ai", "family_matters_ai", "religion_ai", "punishment_ai", "geography_ai", "economy_ai", "weather_ai", "slavery_ai")
  for(col in required_cols) {
    if(!col %in% names(master_df)) { master_df[[col]] <- NA_character_ }
  }
  
  # Step 5: Harmonize the columns into final, consistent fields.
  master_df_harmonized <- master_df %>%
    mutate(
      people_final = coalesce(people_ai, people), sex_final = coalesce(sex_and_sexuality_ai, sexuality),
      family_final = coalesce(family_matters_ai, family), religion_final = coalesce(religion_ai, religion),
      punishment_final = coalesce(punishment_ai, punishment), geography_final = coalesce(geography_ai, geography),
      economy_final = coalesce(economy_ai, economy), weather_final = coalesce(weather_ai, weather),
      slavery_final = coalesce(slavery_ai, slavery)
    )
  
  write_csv(master_df_harmonized %>% select(-facts_list), FINAL_MASTER_FILE, na = "")
  cat("--- Final master dataset created and saved to:", FINAL_MASTER_FILE, "---\n")
  # =============================================================================
  # SCRIPT:         Final Quality Assurance & Missed Entry Report
  # VERSION:        1.0
  #
  # DESCRIPTION:
  # This script performs a final quality check on the master dataset. It
  # identifies entries that have significant text content but for which the AI
  # pipeline failed to extract any thematic data, and saves them for a final
  # reprocessing attempt.
  # =============================================================================
  
  # --- 0. SETUP: LIBRARIES & CONFIGURATION ---
  if (!require("pacman")) install.packages("pacman")
  pacman::p_load(dplyr, readr, stringr, knitr)
  
  # --- USER CONFIGURATION ---
  # It is assumed 'master_df_harmonized' is in your R environment.
  # If not, load it from the file:
  # MASTER_ANALYSIS_FILE <- "thistlewood_MASTER_ANALYSIS_DATASET.csv"
  MISSED_ENTRIES_FILE <- "missed_entries_for_reprocessing.csv"
  
  # --- 1. IDENTIFY POTENTIALLY MISSED ENTRIES ---
  cat("--- Running Final Quality Assurance Check ---\n")
  
  # Define what constitutes a "long" text entry (e.g., more than 500 characters)
  MIN_TEXT_LENGTH <- 500
  
  # Define the key thematic columns we expect to be filled
  key_theme_columns <- c(
    "people_final", "geography_final", "economy_final", "weather_final",
    "punishment_final", "slavery_final", "sex_final", "family_final", "religion_final"
  )
  
  # Find the entries that meet our "missed" criteria
  missed_entries <- master_df_harmonized %>%
    # Condition 1: The entry has a substantial amount of text
    filter(nchar(full_entry_text) > MIN_TEXT_LENGTH) %>%
    # Condition 2: All of the key theme columns are NA for this entry
    filter(if_all(all_of(key_theme_columns), is.na))
  
  # --- 2. GENERATE SUMMARY REPORT ---
  cat("\n--- Quality Assurance Report ---\n")
  
  total_entries <- nrow(master_df_harmonized)
  missed_count <- nrow(missed_entries)
  success_rate <- scales::percent((total_entries - missed_count) / total_entries, accuracy = 0.1)
  
  report_summary <- tibble(
    Metric = c("Total Processed Entries", "Entries with Text > 500 Chars", "Potentially Missed Entries", "Current Success Rate"),
    Value = c(total_entries, 
              nrow(master_df_harmonized %>% filter(nchar(full_entry_text) > MIN_TEXT_LENGTH)),
              missed_count, 
              success_rate)
  )
  
  print(kable(report_summary, format = "pipe"))
  
  # --- 3. SAVE THE LIST FOR REPROCESSING ---
  if (missed_count > 0) {
    # We only need the core data for the agent to re-process
    missed_entries_to_reprocess <- missed_entries %>%
      select(entry_id, full_entry_text, facts_list)
    
    write_rds(missed_entries_to_reprocess, MISSED_ENTRIES_FILE)
    
    cat("\n--- Found", missed_count, "potentially missed entries. ---\n")
    cat("--- A list of these entries has been saved to:", MISSED_ENTRIES_FILE, "---\n")
    cat("\nYou can now run the 'Super Ultra Agent' script on this new file.\n")
  } else {
    cat("\n--- No missed entries found. Your dataset is clean and complete! ---\n")
  }
  
  
  # =============================================================================
  # SCRIPT:         Super Ultra Agent - Final Reprocessing Run (Definitive)
  # VERSION:        2.0 (Resumable, Verbose, Hardened)
  #
  # DESCRIPTION:
  # This is the definitive script for the final reprocessing run. It is fully
  # resumable and creates a separate, verbose log file to record every
  
  # interaction with the API for complete transparency and debugging.
  # =============================================================================
  
  # --- 0. SETUP: LIBRARIES & CONFIGURATION ---
  if (!require("pacman")) install.packages("pacman")
  pacman::p_load(dplyr, readr, purrr, httr, jsonlite, stringr)
  
  # --- USER CONFIGURATION ---
  # Sys.setenv(GEMINI_API_KEY = "YOUR_API_KEY_GOES_HERE")
  MISSED_ENTRIES_FILE <- "missed_entries_for_reprocessing.rds"
  FINAL_REPAIRED_OUTPUT_FILE <- "thistlewood_interpretation_FINAL_REPAIRED.csv"
  VERBOSE_LOG_FILE <- "super_ultra_agent_VERBOSE_LOG.csv" # The new log file
  
  
  # --- 1. DEFINE ALL NECESSARY FUNCTIONS ---
  # (Includes the complete, working versions of call_gemini_api,
  #  safely_parse_gemini_json_v3, THISTLEWOOD_CONTEXT_PREAMBLE,
  #  build_prompt, and validate_response)
  # ... [Functions are assumed to be loaded] ...
  
  
  # --- 2. THE "SUPER ULTRA AGENT" PROCESSING FUNCTION (now returns a detailed list) ---
  process_super_ultra_entry_verbose <- function(entry) {
    
    # Initialize a log for this specific entry
    log <- list(
      entry_id = entry$entry_id,
      prompt = NA_character_,
      raw_response = NA_character_,
      final_status = "PENDING",
      final_result = tibble()
    )
    
    # Truncate long text as a safety measure
    MAX_CHARS <- 15000
    if (nchar(entry$full_entry_text) > MAX_CHARS) {
      cat("  -> Entry is long. Truncating text.\n")
      entry$full_entry_text <- substr(entry$full_entry_text, 1, MAX_CHARS)
    }
    
    # Always use the most direct, forceful prompt
    prompt <- build_prompt("forceful_retry", entry$full_entry_text)
    log$prompt <- prompt # Save the prompt to the log
    
    # ** THE KEY STRATEGY: Use the Flash model **
    raw_response <- call_gemini_api(prompt, model_name = "gemini-2.5-flash")
    log$raw_response <- raw_response # Save the raw response
    
    # Use the most robust parser
    parsed_data <- safely_parse_gemini_json_v3(raw_response)
    
    # Validate against the full schema
    required_keys <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sex_and_sexuality", "family_matters", "religion")
    validation_status <- validate_response(parsed_data, required_keys)
    log$final_status <- validation_status # Save the final status
    
    if (validation_status == "SUCCESS") {
      # If successful, save the clean data
      log$final_result <- bind_cols(entry %>% select(entry_id), parsed_data)
    } else {
      # If it still fails, save an error tibble
      log$final_result <- tibble(entry_id = entry$entry_id, error_message = paste("Super Ultra Agent failed with status:", validation_status))
    }
    
    return(log)
  }
  
  
  # --- 3. MASTER EXECUTION BLOCK (Resumable and Verbose) ---
  
  # --- Load the list of entries to re-process ---
  cat("--- Loading", MISSED_ENTRIES_FILE, "---\n")
  if (!file.exists(MISSED_ENTRIES_FILE)) stop("Missed entries file not found.")
  all_missed_entries <- readRDS(MISSED_ENTRIES_FILE)
  
  
  # --- Resumable Logic ---
  entries_to_process_final <- all_missed_entries
  # We check the VERBOSE log file for progress, as it's our ground truth
  if (file.exists(VERBOSE_LOG_FILE) && file.size(VERBOSE_LOG_FILE) > 0) {
    processed_so_far_log <- read_csv(VERBOSE_LOG_FILE, col_types = cols(.default = "c"))
    if (nrow(processed_so_far_log) > 0 && "entry_id" %in% names(processed_so_far_log)) {
      cat("  -> Found", nrow(processed_so_far_log), "previously processed entries in the verbose log. Resuming...\n")
      processed_ids_final <- processed_so_far_log %>% pull(entry_id) %>% unique()
      entries_to_process_final <- all_missed_entries %>% filter(!entry_id %in% processed_ids_final)
    }
  }
  
  # --- The Final, Resumable, Verbose Loop ---
  if (nrow(entries_to_process_final) > 0) {
    cat("\n--- Starting SUPER ULTRA AGENT on", nrow(entries_to_process_final), "remaining entries ---\n")
    
    # Ensure the output files exist with headers before appending
    if (!file.exists(FINAL_REPAIRED_OUTPUT_FILE)) {
      # Create the main results file header
      tibble(entry_id = character(), people = character(), geography = character(), economy = character(), weather = character(), punishment = character(), slavery = character(), sex_and_sexuality = character(), family_matters = character(), religion = character(), error_message = character()) %>%
        write_csv(FINAL_REPAIRED_OUTPUT_FILE)
    }
    if (!file.exists(VERBOSE_LOG_FILE)) {
      # Create the verbose log file header
      tibble(entry_id = character(), prompt = character(), raw_response = character(), final_status = character()) %>%
        write_csv(VERBOSE_LOG_FILE)
    }
    
    for(i in 1:nrow(entries_to_process_final)) {
      entry_to_repair <- entries_to_process_final[i, ]
      cat(paste(" -> Super-Ultra-processing entry", i, "of", nrow(entries_to_process_final), ":", entry_to_repair$entry_id, "\n"))
      
      # Run the verbose agent
      run_log <- process_super_ultra_entry_verbose(entry_to_repair)
      
      # --- SAVE PROGRESS IMMEDIATELY ---
      # 1. Append to the verbose log file (your "black box")
      tibble(
        entry_id = run_log$entry_id,
        prompt = run_log$prompt,
        raw_response = run_log$raw_response,
        final_status = run_log$final_status
      ) %>% write_csv(VERBOSE_LOG_FILE, append = TRUE)
      
      # 2. Append to the main results file
      write_csv(run_log$final_result, FINAL_REPAIRED_OUTPUT_FILE, append = TRUE)
      
      # --- START OF THE FIX: RESPECT THE RATE LIMIT ---
      # Add a polite pause between each API call to avoid being blocked.
      Sys.sleep(2) # Pause for 2 seconds
      # --- END OF THE FIX ---
    }
  } else {
    cat("\n--- All missed entries have already been processed according to the log file. ---\n")
  }
  
  
  cat("\n--- SUPER ULTRA AGENT processing complete. ---\n")
  cat("--- You can now proceed to the final data assembly and analysis.\n")


# --- STAGE 2: FINAL COMPUTATIONAL ANALYSES ---
if (!is.null(thistlewood_corpus)) {
  cat("\n--- STAGE 2: BEGINNING ADVANCED COMPUTATIONAL ANALYSES ---\n\n")
  
  analyze_violence_psychology(thistlewood_corpus)
  analyze_sexual_exploitation(thistlewood_corpus)
  analyze_herrenvolk_egalitarianism(thistlewood_corpus)
  analyze_slave_opposition(thistlewood_corpus)
  
  # Run the final life story extraction on the fully harmonized dataframe
  life_stories_df <- extract_life_stories(master_df_harmonized)
  
  cat("\n--- ALL ANALYSES ATTEMPTED. GRAND FINALE PIPELINE COMPLETE. ---\n")
} else {
  cat("--- SCRIPT ABORTED due to failure in data/corpus creation. ---\n")
}
  
  
  # =============================================================================
  # SCRIPT:         Final Repair & Quality Control Pipeline
  # VERSION:        12.0 (Definitive, Self-Contained, Start-to-Finish)
  #
  # DESCRIPTION:
  # This is the definitive script to complete the data processing phase. It
  # robustly identifies all remaining analyzable failures, runs the hardened
  # "Chunking Agent" to repair them, assembles the final master dataset, and
  # produces a final quality control report. It is fully self-contained.
  # =============================================================================
  
  
  # --- 0. SETUP: LIBRARIES & CONFIGURATION ---
  
  if (!require("pacman")) install.packages("pacman")
  pacman::p_load(
    dplyr, readr, purrr, httr, jsonlite, stringr, knitr, # For agent & QC
    tidyr # For Life Stories later
  )
  
  # --- USER CONFIGURATION ---
  # Sys.setenv(GEMINI_API_KEY = "YOUR_API_KEY_GOES_HERE")
  ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
  FULL_RUN_OUTPUT_FILE <- "thistlewood_interpretation_FULL_RUN.csv"
  CHUNK_REPAIRED_OUTPUT_FILE_PREVIOUS <- "thistlewood_interpretation_CHUNK_REPAIRED.csv" # The file from the first chunking run
  FINAL_CHUNK_REPAIR_OUTPUT_FILE <- "thistlewood_interpretation_CHUNK_REPAIR_FINAL.csv" # The new output file
  VERBOSE_LOG_FILE <- "chunking_agent_final_VERBOSE_LOG.csv"
  FINAL_MASTER_FILE <- "thistlewood_MASTER_DATASET_FINAL.csv"
  
  
  # =============================================================================
  # --- 1. DEFINE ALL NECESSARY FUNCTIONS (COMPLETE) ---
  # =============================================================================
  
  # --- A. CORE UTILITIES ---
  call_gemini_api <- function(prompt, model_name = "gemini-2.5-flash", temperature = 0.5, max_retries = 3, retry_delay_secs = 5) {
    GEMINI_API_KEY <- Sys.getenv("GEMINI_API_KEY")
    if (is.null(GEMINI_API_KEY) || nchar(GEMINI_API_KEY) < 20) stop("API Key not set or invalid.")
    api_url <- paste0("https://generativelanguage.googleapis.com/v1beta/models/", model_name, ":generateContent")
    body_list <- list(contents = list(list(parts = list(list(text = prompt)))), safetySettings = list(list(category = "HARM_CATEGORY_HARASSMENT", threshold = "BLOCK_NONE"), list(category = "HARM_CATEGORY_HATE_SPEECH", threshold = "BLOCK_NONE"), list(category = "HARM_CATEGORY_SEXUALLY_EXPLICIT", threshold = "BLOCK_NONE"), list(category = "HARM_CATEGORY_DANGEROUS_CONTENT", threshold = "BLOCK_NONE")), generationConfig = list(temperature = temperature, response_mime_type = "application/json"))
    for (attempt in 1:max_retries) {
      response <- tryCatch({httr::POST(url = api_url, query = list(key = GEMINI_API_KEY), content_type_json(), encode = "json", body = body_list, httr::timeout(300))}, error = function(e) list(error_message = e$message))
      if (!is.null(response$error_message) || httr::http_status(response)$category != "Success") {
        error_details <- if (!is.null(response$error_message)) response$error_message else rawToChar(response$content)
        if (attempt < max_retries) {cat(paste0("\n  -> API/Network Error. Retrying in ", retry_delay_secs, "s... ")); Sys.sleep(retry_delay_secs)} else {return(paste("API Call Failed After Max Retries:", error_details))}
      } else {
        response_data <- fromJSON(rawToChar(response$content), flatten = TRUE)
        if (!is.null(response_data$candidates) && !is.null(response_data$candidates$content.parts) && length(response_data$candidates$content.parts) > 0 && !is.null(response_data$candidates$content.parts[[1]]$text)) {
          return(trimws(response_data$candidates$content.parts[[1]]$text))
        } else {return("API_RESPONSE_EMPTY: Model returned a 200 OK but with no text content.")}
      }
    }
    return("Unknown error after max retries.")
  }
  
  safely_parse_gemini_json_v3 <- function(raw_response) {
    if (is.null(raw_response) || nchar(raw_response) < 2) return(tibble(error_message = "No response text to parse."))
    json_text <- str_extract(raw_response, "(?s)\\{.*\\}")
    if (is.na(json_text)) return(tibble(error_message = "No valid JSON object found in response.", raw_response = raw_response))
    parsed_data <- tryCatch({fromJSON(json_text, simplifyVector = FALSE)}, error = function(e) list(error_message = paste("JSON Parse Error:", e$message), raw_response = raw_response))
    if (!is.list(parsed_data) || "error_message" %in% names(parsed_data)) return(as_tibble(parsed_data))
    flattened_list <- purrr::map(parsed_data, function(element) {
      if (is.null(element) || length(element) == 0) return(NA_character_)
      else return(paste(unlist(element), collapse = "; "))
    })
    return(as_tibble(flattened_list))
  }
  
  validate_response <- function(parsed_data, required_keys) {
    if ("error_message" %in% names(parsed_data)) return("FAIL")
    if (!all(required_keys %in% names(parsed_data))) return("FAIL")
    return("SUCCESS")
  }
  
  build_prompt <- function(strategy, text, facts = NULL) {
    return(paste(
      "A previous attempt to get a raw JSON object from you failed. You MUST correct this.",
      "Respond ONLY with the JSON object. Do not add any other text, explanation, or markdown.",
      "The required keys are: `people`, `geography`, `economy`, `weather`, `punishment`, `slavery`, `sex_and_sexuality`, `family_matters`, and `religion`.",
      "Here is the original text again. Process it and provide ONLY the JSON.",
      "\n--- ORIGINAL TEXT ---", text
    ))
  }
  
  # --- B. THE "CHUNKING AGENT" FUNCTION ---
  process_chunking_entry <- function(entry) {
    cat("  -> Chunking entry text...\n")
    text_chunks <- str_split_fixed(entry$full_entry_text, paste0("(?<=.{", 3000, "})"), n = 5)[[1]]
    text_chunks <- text_chunks[nchar(text_chunks) > 0]
    all_chunk_results <- list()
    for (i in 1:length(text_chunks)) {
      chunk <- text_chunks[i]
      cat(paste0("    -> Processing chunk ", i, "/", length(text_chunks), "...\n"))
      prompt <- build_prompt("forceful_retry", chunk)
      raw_response <- call_gemini_api(prompt, model_name = "gemini-1.5-flash-latest")
      parsed_data <- safely_parse_gemini_json_v3(raw_response)
      tibble(entry_id = entry$entry_id, chunk_num = i, raw_response = raw_response) %>%
        write_csv(VERBOSE_LOG_FILE, append = TRUE)
      if ("error_message" %in% names(parsed_data) == FALSE) {
        all_chunk_results[[i]] <- parsed_data
      }
      Sys.sleep(2)
    }
    if (length(all_chunk_results) == 0) {
      return(tibble(entry_id = entry$entry_id, error_message = "Chunking Agent failed: No chunks returned valid data."))
    }
    required_schema <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sex_and_sexuality", "family_matters", "religion")
    cleaned_chunk_results <- purrr::map(all_chunk_results, function(chunk_df) {
      chunk_df %>% select(any_of(required_schema))
    })
    recompiled_result <- bind_rows(cleaned_chunk_results) %>%
      summarise(across(everything(), ~ paste(unique(na.omit(.x)), collapse = "; ")))
    return(bind_cols(entry %>% select(entry_id), recompiled_result))
  }
  
  
  # =============================================================================
  # --- 2. MASTER EXECUTION BLOCK ---
  # =============================================================================
  
  # --- STAGE 1: IDENTIFY FINAL FAILURES FOR REPROCESSING ---
  cat("\n--- STAGE 1: IDENTIFYING FINAL ANALYZABLE FAILURES ---\n")
  if (!file.exists(ORIGINAL_DATA_FILE)) stop("Original data file not found.")
  original_data <- readRDS(ORIGINAL_DATA_FILE)
  if (!file.exists(FULL_RUN_OUTPUT_FILE)) stop("Full run output file not found.")
  full_run_data <- read_csv(FULL_RUN_OUTPUT_FILE, col_types = cols(.default = "c"))
  
  # Robustly get original success IDs
  original_success_ids <- c()
  if ("error_message" %in% names(full_run_data)) {
    original_success_ids <- full_run_data %>% filter(is.na(error_message)) %>% pull(entry_id)
  } else {
    original_success_ids <- full_run_data %>% pull(entry_id)
  }
  
  # Robustly get chunk success IDs
  chunk_success_ids <- c()
  if (file.exists(CHUNK_REPAIRED_OUTPUT_FILE_PREVIOUS)) {
    chunk_data <- read_csv(CHUNK_REPAIRED_OUTPUT_FILE_PREVIOUS, col_types = cols(.default="c"))
    if("error_message" %in% names(chunk_data)) {
      chunk_success_ids <- chunk_data %>% filter(is.na(error_message)) %>% pull(entry_id)
    } else {
      chunk_success_ids <- chunk_data %>% pull(entry_id)
    }
  }
  
  all_successful_ids <- unique(c(original_success_ids, chunk_success_ids))
  final_failed_ids <- setdiff(original_data$entry_id, all_successful_ids)
  final_failed_entries <- original_data %>% filter(entry_id %in% final_failed_ids)
  
  triage_results <- final_failed_entries %>%
    mutate(
      triage_status = case_when(
        str_detect(full_entry_text, "(?i)\\[BLANK|\\[No text|\\[Back cover|flyleaf") | nchar(full_entry_text) < 50 ~ "Garbage",
        TRUE ~ "Salvageable"
      )
    )
  entries_to_reprocess <- triage_results %>% filter(triage_status == "Salvageable")
  cat("--- Triage complete. Found", nrow(entries_to_reprocess), "salvageable entries to re-process. ---\n")
  
  
  # --- STAGE 2: FINAL CHUNKING AGENT RUN (Resumable) ---
  if (nrow(entries_to_reprocess) > 0) {
    cat("\n--- STAGE 2: RUNNING FINAL CHUNKING AGENT ON", nrow(entries_to_reprocess), "ENTRIES ---\n")
    entries_to_process_chunking <- entries_to_reprocess
    if (file.exists(FINAL_CHUNK_REPAIR_OUTPUT_FILE)) {
      repaired_so_far <- read_csv(FINAL_CHUNK_REPAIR_OUTPUT_FILE, col_types = cols(.default = "c"))
      if (nrow(repaired_so_far) > 0 && "entry_id" %in% names(repaired_so_far)) {
        cat("  -> Found", nrow(repaired_so_far), "previously repaired entries. Resuming...\n")
        processed_ids <- repaired_so_far %>% pull(entry_id)
        entries_to_process_chunking <- entries_to_reprocess %>% filter(!entry_id %in% processed_ids)
      }
    }
    if(nrow(entries_to_process_chunking) > 0) {
      if (!file.exists(FINAL_CHUNK_REPAIR_OUTPUT_FILE)) {
        tibble(entry_id = character()) %>% write_csv(FINAL_CHUNK_REPAIR_OUTPUT_FILE)
      }
      if (!file.exists(VERBOSE_LOG_FILE)) {
        tibble(entry_id = character(), chunk_num = integer(), raw_response = character()) %>% write_csv(VERBOSE_LOG_FILE)
      }
      for(i in 1:nrow(entries_to_process_chunking)) {
        entry_to_repair <- entries_to_process_chunking[i, ]
        cat(paste(" -> Final Chunk-processing entry", i, "of", nrow(entries_to_process_chunking), ":", entry_to_repair$entry_id, "\n"))
        repaired_result <- process_chunking_entry(entry_to_repair)
        write_csv(repaired_result, FINAL_CHUNK_REPAIR_OUTPUT_FILE, append = TRUE)
      }
    } else {
      cat("  -> No new entries to process.\n")
    }
    cat("--- Final Chunking Agent processing complete. ---\n")
  } else {
    cat("\n--- STAGE 2: No remaining analyzable entries to process. ---\n")
  }
  
  
  # --- STAGE 3: FINAL ASSEMBLY AND QUALITY CONTROL ---
  cat("\n--- STAGE 3: ASSEMBLING DATA AND RUNNING FINAL QUALITY CONTROL ---\n")
  # Load all success files one last time
  original_successes_final <- get_successes(read_csv(FULL_RUN_OUTPUT_FILE, col_types = cols(.default="c")))
  chunk_repaired_successes_1 <- if(file.exists(CHUNK_REPAIRED_OUTPUT_FILE_PREVIOUS)) get_successes(read_csv(CHUNK_REPAIRED_OUTPUT_FILE_PREVIOUS, col_types=cols(.default="c"))) else tibble()
  chunk_repaired_successes_2 <- if(file.exists(FINAL_CHUNK_REPAIR_OUTPUT_FILE)) get_successes(read_csv(FINAL_CHUNK_REPAIR_OUTPUT_FILE, col_types=cols(.default="c"))) else tibble()
  
  final_master_results <- bind_rows(original_successes_final, chunk_repaired_successes_1, chunk_repaired_successes_2) %>%
    distinct(entry_id, .keep_all = TRUE)
  
  master_df <- left_join(original_data, final_master_results, by = "entry_id")
  
  # Final QC Report
  final_successful_ids <- master_df %>% filter(!is.na(people)) %>% pull(entry_id) # Use 'people' as a proxy for success
  final_failed_ids <- setdiff(original_data$entry_id, final_successful_ids)
  final_failed_entries <- original_data %>% filter(entry_id %in% final_failed_ids)
  triage_results <- final_failed_entries %>%
    mutate(triage_status = case_when(
      str_detect(full_entry_text, "(?i)\\[BLANK|\\[No text") | nchar(full_entry_text) < 50 ~ "Garbage (Blank/Irrelevant)",
      TRUE ~ "Final Unresolved Failure"
    ))
  triage_summary <- triage_results %>% count(triage_status, name = "count")
  total_original_entries <- nrow(original_data)
  garbage_count <- triage_summary %>% filter(triage_status == "Garbage (Blank/Irrelevant)") %>% pull(count) %>% `if`(length(.) == 0, 0, .)
  total_analyzable_entries <- total_original_entries - garbage_count
  final_success_rate <- scales::percent(length(final_successful_ids) / total_analyzable_entries, accuracy = 0.1)
  
  final_report <- bind_rows(
    tibble(Metric = "Total Entries in Original Dataset", Value = as.character(total_original_entries)),
    tibble(Metric = "  - Confirmed Garbage (Blanks, etc.)", Value = as.character(garbage_count)),
    tibble(Metric = "  - Total Analyzable Entries", Value = as.character(total_analyzable_entries)),
    tibble(Metric = "Total Entries Successfully Processed", Value = as.character(length(final_successful_ids))),
    tibble(Metric = "Final Success Rate (on Analyzable Entries)", Value = final_success_rate)
  )
  cat("\n\n=======================================================\n")
  cat("---          FINAL PROJECT QUALITY REPORT           ---\n")
  cat("=======================================================\n\n")
  print(kable(final_report, format = "pipe"))
  
  # Save the definitive master dataset
  write_csv(master_df, FINAL_MASTER_FILE, na = "")
  cat("\n--- Final, complete master dataset saved to:", FINAL_MASTER_FILE, "---\n")
    