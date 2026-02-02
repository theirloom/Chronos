# =============================================================================
# SCRIPT:         Thistlewood Diaries - Definitive End-to-End Pipeline
# VERSION:        12.0 (Self-Contained, Resumable, Publication-Ready)
#
# DESCRIPTION:
# This is the definitive, self-contained script for the entire Thistlewood
# Diaries computational analysis project. It transforms the initial collated
# diary entries into a final set of scholarly analyses in a robust,
# reproducible, and resumable workflow.
#
# --- WORKFLOW ---
# 1. Triage: Identifies and separates analyzable entries from non-text pages.
# 2. AI Processing: Runs the robust "Chunking Agent" on all analyzable
#    entries to extract thematic data. This stage is fully resumable.
# 3. Final Assembly: Combines all results into a single, clean, harmonized
#    master dataset.
# 4. Advanced Analysis: Runs five computational analyses on the master dataset:
#    - Sentiment Analysis of Violence
#    - Word Embedding Analysis of Sexual Exploitation
#    - Social Network Analysis of White Sociability
#    - Time-Series Analysis of Opposition vs. Punishment
#    - Person-Centric "Life Story" Extraction
#
# --- USAGE ---
# 1. Set your Gemini API Key in the USER CONFIGURATION section below.
# 2. Ensure your initial data file ('entries_to_summarize.rds') is in your
#    working directory.
# 3. In a fresh R session, run the entire script from top to bottom.
# =============================================================================


# --- 0. SETUP: LIBRARIES & CONFIGURATION ---

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  dplyr, readr, purrr, httr, jsonlite, stringr, knitr, # For agent & QC
  quanteda, quanteda.textmodels, quanteda.textstats, quanteda.textplots, # For analysis
  ggplot2, lubridate, text2vec, igraph, ggraph, tidyr, tidytext # For analysis
)

# --- USER CONFIGURATION ---
# Sys.setenv(GEMINI_API_KEY = "YOUR_API_KEY_GOES_HERE")
ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
CHUNK_REPAIR_OUTPUT_FILE <- "thistlewood_interpretation_CHUNKED_RESULTS.csv"
VERBOSE_LOG_FILE <- "chunking_agent_VERBOSE_LOG.csv"
FINAL_MASTER_FILE <- "thistlewood_MASTER_DATASET_FINAL.csv"
LIFE_STORIES_FILE <- "thistlewood_life_stories.csv"


# =============================================================================
# --- 1. DEFINE ALL FUNCTIONS (COMPLETE) ---
# =============================================================================

# --- A. CORE UTILITIES ---
call_gemini_api <- function(prompt, model_name = "gemini-1.5-pro-latest", temperature = 0.5, max_retries = 3, retry_delay_secs = 5) {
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

build_prompt <- function(text) {
  return(paste(
    "You are a data extraction bot. Respond ONLY with a raw JSON object.",
    "The required keys are: `people`, `geography`, `economy`, `weather`, `punishment`, `slavery`, `sex_and_sexuality`, `family_matters`, and `religion`.",
    "For each key, provide a list of all mentions or a brief summary. If a theme is not present, return an empty string.",
    "Do not add any conversational text or markdown formatting.",
    "\n--- TEXT TO ANALYZE ---", text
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
    prompt <- build_prompt(chunk)
    raw_response <- call_gemini_api(prompt, model_name = "gemini-1.5-flash-latest")
    parsed_data <- safely_parse_gemini_json_v3(raw_response)
    
    tibble(entry_id = entry$entry_id, chunk_num = i, raw_response = raw_response) %>%
      write_csv(VERBOSE_LOG_FILE, append = TRUE)
    
    if ("error_message" %in% names(parsed_data) == FALSE) {
      all_chunk_results[[i]] <- parsed_data
    }
    Sys.sleep(2) # Rate limit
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


# --- C. ADVANCED ANALYSIS FUNCTIONS (MODERNIZED) ---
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
    print("\nWords semantically closest to 'lect' (from 'sup. lect.'):"); print(find_similar_words("lect", word_vectors_context))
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
    most_documented_person <- life_stories_df %>% count(person, sort = TRUE) %>% head(1) %>% pull(person)
    cat("\n--- Example Life Story Timeline for:", most_documented_person, "---\n")
    print(life_stories_df %>% filter(person == most_documented_person) %>% select(person, year, event_type, event_description))
    cat("\n--- Life Story Extraction Complete. ---\n\n")
    return(life_stories_df)
  }, error = function(e) {cat("ERROR in Life Story Extraction:\n"); cat("REASON:", e$message, "\n\n")})
}


# =============================================================================
# --- 2. MASTER EXECUTION BLOCK (INTELLIGENT RESUME) ---
# =============================================================================

master_df_harmonized <- NULL

# --- Check for the final master file first ---
if (file.exists(FINAL_MASTER_FILE)) {
  cat("--- Found final master dataset. Skipping directly to final analyses. ---\n")
  master_df_harmonized <- read_csv(FINAL_MASTER_FILE, col_types = cols(.default = "c"))
  
} else {
  
  # --- STAGE 1: TRIAGE ---
  cat("\n--- STAGE 1: TRIAGING ENTRIES ---\n")
  if (!file.exists(ORIGINAL_DATA_FILE)) stop("Original data file not found.")
  original_data <- readRDS(ORIGINAL_DATA_FILE)
  
  initial_results <- tibble()
  if (file.exists(FULL_RUN_OUTPUT_FILE)) {
    initial_results <- read_csv(FULL_RUN_OUTPUT_FILE, col_types = cols(.default = "c"))
  }
  
  all_successful_ids <- initial_results %>% filter(is.na(error_message)) %>% pull(entry_id)
  failed_ids <- setdiff(original_data$entry_id, all_successful_ids)
  failed_entries_with_text <- original_data %>% filter(entry_id %in% failed_ids)
  
  triage_results <- failed_entries_with_text %>%
    mutate(triage_status = case_when(
      str_detect(full_entry_text, "(?i)\\[BLANK|\\[No text") | nchar(full_entry_text) < 50 ~ "Garbage",
      TRUE ~ "Salvageable"
    ))
  salvageable_entries <- triage_results %>% filter(triage_status == "Salvageable")
  cat("--- Triage complete. Found", nrow(salvageable_entries), "entries to process. ---\n")
  
  # --- STAGE 2: CHUNKING AGENT RUN (Resumable) ---
  if (nrow(salvageable_entries) > 0) {
    cat("\n--- STAGE 2: RUNNING CHUNKING AGENT ---\n")
    entries_to_process_chunking <- salvageable_entries
    if (file.exists(CHUNK_REPAIR_OUTPUT_FILE)) {
      repaired_so_far <- read_csv(CHUNK_REPAIR_OUTPUT_FILE, col_types = cols(.default = "c"))
      processed_ids <- repaired_so_far %>% pull(entry_id)
      entries_to_process_chunking <- salvageable_entries %>% filter(!entry_id %in% processed_ids)
    }
    if(nrow(entries_to_process_chunking) > 0) {
      for(i in 1:nrow(entries_to_process_chunking)) {
        entry_to_repair <- entries_to_process_chunking[i, ]
        cat(paste(" -> Chunk-processing entry", i, "of", nrow(entries_to_process_chunking), ":", entry_to_repair$entry_id, "\n"))
        repaired_result <- process_chunking_entry(entry_to_repair)
        write_csv(repaired_result, CHUNK_REPAIR_OUTPUT_FILE, append = TRUE)
      }
    }
  }
  
  # --- STAGE 3: FINAL DATA ASSEMBLY ---
  cat("\n--- STAGE 3: ASSEMBLING FINAL MASTER DATASET ---\n")
  all_successes_1 <- if(file.exists(FULL_RUN_OUTPUT_FILE)) read_csv(FULL_RUN_OUTPUT_FILE, col_types=cols(.default="c")) else tibble()
  all_successes_2 <- if(file.exists(CHUNK_REPAIR_OUTPUT_FILE)) read_csv(CHUNK_REPAIR_OUTPUT_FILE, col_types=cols(.default="c")) else tibble()
  
  final_master_results <- bind_rows(
    all_successes_1 %>% filter(is.na(error_message)),
    all_successes_2 %>% filter(is.na(error_message))
  ) %>% distinct(entry_id, .keep_all = TRUE)
  
  master_df <- left_join(original_data, final_master_results, by = "entry_id")
  
  required_cols <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sexuality", "family", "religion", "people_ai", "sex_and_sexuality_ai", "family_matters_ai", "religion_ai", "punishment_ai", "geography_ai", "economy_ai", "weather_ai", "slavery_ai")
  for(col in required_cols) {
    if(!col %in% names(master_df)) { master_df[[col]] <- NA_character_ }
  }
  
  master_df_harmonized <- master_df %>%
    mutate(
      people_final = coalesce(people_ai, people), sex_final = coalesce(sex_and_sexuality_ai, sexuality),
      family_final = coalesce(family_matters_ai, family), religion_final = coalesce(religion_ai, religion),
      punishment_final = coalesce(punishment_ai, punishment), geography_final = coalesce(geography_ai, geography),
      economy_final = coalesce(economy_ai, economy), weather_final = coalesce(weather_ai, weather),
      slavery_final = coalesce(slavery_ai, slavery)
    )
  write_csv(master_df_harmonized, FINAL_MASTER_FILE, na = "")
  cat("--- Final master dataset created and saved to:", FINAL_MASTER_FILE, "---\n")
}


# --- STAGE 4 & 5: FINAL COMPUTATIONAL ANALYSIS ---
cat("\n--- STAGE 4 & 5: BEGINNING FINAL ANALYSES ---\n")
thistlewood_corpus <- NULL
tryCatch({
  if(is.null(master_df_harmonized)) master_df_harmonized <- read_csv(FINAL_MASTER_FILE, col_types = cols(.default="c"))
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
  life_stories_df <- extract_life_stories(master_df_harmonized)
  cat("\n--- ALL ANALYSES ATTEMPTED. GRAND FINALE PIPELINE COMPLETE. ---\n")
} else {
  cat("--- SCRIPT ABORTED due to failure in data/corpus creation. ---\n")
}