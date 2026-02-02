# =============================================================================
# SCRIPT:         Chronological Life Story Generator (Definitive & Complete)
# VERSION:        4.5
#
# DESCRIPTION:
# This is the definitive, fully self-contained script to complete the "Life
# Story" analysis. It contains the full code for every function and every
# stage of the pipeline, incorporating all previously identified bug fixes.
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, tidyr, stringr, tidytext, phonics, knitr, udpipe, httr, jsonlite, progressr, zoo, lubridate)

# --- USER CONFIGURATION ---
FINAL_MASTER_FILE <- "thistlewood_MASTER_DATASET_FINAL.csv"
LIFE_STORIES_FINAL_FILE <- "thistlewood_life_stories_FINAL_SUMMARIES.csv"
OLLAMA_MODEL_NAME <- "gemma:2b"
OLLAMA_API_URL <- "http://localhost:11434/api/chat"


# =============================================================================
# --- 1. DEFINE ALL NECESSARY FUNCTIONS ---
# =============================================================================

# --- A. udpipe Model Download (One-time) ---
udpipe_model_path <- "english-ewt-ud-2.5-191206.udpipe"
if (!file.exists(udpipe_model_path)) {
  cat("--- Downloading udpipe model (this happens only once)... ---\n")
  udpipe_download_model(language = "english-ewt", model_dir = getwd())
}
ud_model <- udpipe_load_model(file = udpipe_model_path)


# --- B. Gemma/Ollama Helper Functions ---
call_ollama_chat <- function(prompt_text, model_name) {
  tryCatch({
    body <- list(model = model_name, messages = list(list(role = "user", content = prompt_text)), stream  = FALSE, format = "json")
    response <- httr::POST(url  = OLLAMA_API_URL, body = body, encode = "json", httr::add_headers(`Content-Type` = "application/json"), httr::timeout(600))
    if (httr::http_error(response)) { return(paste("OLLAMA_HTTP_ERROR:", httr::status_code(response), httr::content(response, "text"))) }
    raw_content <- httr::content(response, "text", encoding = "UTF-8")
    parsed_json <- fromJSON(raw_content, simplifyVector = FALSE)
    return(parsed_json$message$content)
  }, error = function(e) { return(paste("OLLAMA_ERROR:", e$message)) })
}

build_summary_prompt <- function(person_name, sentence_dossier) {
  return(paste0(
    "<start_of_turn>user\n",
    "You are a historian and biographer. I will provide you with a collection of raw, chronologically sorted sentences from the 18th-century diary of Thomas Thistlewood. All of these sentences mention an individual named '", person_name, "'.\n\n",
    "Your task is to synthesize these fragmented sentences into a single, concise, one-paragraph biographical summary of this person's life as it is represented in the diary. Focus on their role, relationships, key activities, and any significant events. Write in a neutral, academic tone.\n\n",
    "--- SENTENCE DOSSIER FOR ", person_name, " ---\n",
    sentence_dossier,
    "\n\n--- BIOGRAPHICAL SUMMARY ---\n",
    "<end_of_turn>\n<start_of_turn>model\n"
  ))
}


# =============================================================================
# --- 2. MASTER EXECUTION BLOCK ---
# =============================================================================

# --- STAGE 1: LOAD AND PREPARE DATA ---
cat("--- Loading and preparing the master dataset ---\n")
if (!file.exists(FINAL_MASTER_FILE)) stop("Master dataset not found.")
master_df <- read_csv(FINAL_MASTER_FILE, col_types = cols(.default = "c"))
master_df_harmonized <- master_df %>%
  mutate(people_final = if("people_ai" %in% names(.)) coalesce(people_ai, people) else people)


# --- STAGE 2: EXTRACT NAMES USING udpipe NER ---
cat("--- Extracting names from AI summaries using udpipe NER... ---\n")
people_summaries_df <- master_df_harmonized %>%
  select(entry_id, people_final) %>%
  filter(!is.na(people_final))

annotated_text <- udpipe_annotate(ud_model, x = people_summaries_df$people_final, doc_id = people_summaries_df$entry_id) %>%
  as_tibble()

all_unique_people <- annotated_text %>%
  filter(upos == "PROPN" | xpos == "NNP") %>%
  filter(!lemma %in% c("Sunday", "January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December", "God", "Christ", "Thistlewood", "X.", "Diarist", "Mr", "Mrs", "Miss", "Thos", "Wm")) %>%
  filter(!str_detect(token, "[0-9]")) %>%
  pull(token) %>%
  unique()

cat("--- udpipe NER complete. Found", length(all_unique_people), "unique potential individuals. ---\n\n")


# --- STAGE 3: STEM NAMES AND BUILD CHRONOLOGICAL DOSSIERS ---
cat("--- Stemming names and building chronologically-sorted sentence dossiers... ---\n")
name_thesaurus <- tibble(name = all_unique_people) %>% mutate(stem = soundex(name))
canonical_names <- name_thesaurus %>% group_by(stem) %>% summarise(canonical_name = first(name))
name_thesaurus <- name_thesaurus %>% left_join(canonical_names, by = "stem")

# The definitive chronological sorting logic with fallback
parse_month_day_vectorized <- function(date_strings) {
  months_str <- str_extract(date_strings, "(?i)Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec")
  days_str <- str_extract(date_strings, "\\d{1,2}")
  month_nums <- match(tolower(substr(months_str, 1, 3)), tolower(month.abb))
  return(tibble(month = month_nums, day = as.integer(days_str)))
}

all_sentences_dated <- master_df_harmonized %>%
  select(entry_id, diary_year, full_entry_text) %>%
  filter(!is.na(full_entry_text)) %>%
  mutate(original_order = row_number()) %>% 
  mutate(lines = str_split(full_entry_text, "\n")) %>%
  unnest(lines) %>%
  mutate(
    date_heading = str_extract(lines, regex("^\\s*(?:(?:Mon|Tues|Wed|Thurs|Fri|Sat|Sun)[a-z]*),?\\s*\\w+\\.?\\s*\\d{1,2}", ignore_case = TRUE)),
    date_heading = zoo::na.locf(date_heading, na.rm = FALSE)
  ) %>%
  unnest_sentences(sentence, lines) %>%
  filter(!is.na(date_heading) | !is.na(diary_year)) %>%
  bind_cols(parse_month_day_vectorized(.$date_heading)) %>%
  mutate(
    precise_date = suppressWarnings(lubridate::make_date(year = as.integer(diary_year), month = month, day = day))
  )

top_100_canonical_names <- name_thesaurus %>%
  count(canonical_name, sort = TRUE) %>%
  head(100) %>%
  pull(canonical_name)

# --- START OF THE DEFINITIVE FIX ---
person_dossiers <- purrr::map_dfr(top_100_canonical_names, function(c_name) {
  if (is.na(c_name)) return(NULL)
  
  # Get all name variations for the canonical person
  name_variants <- name_thesaurus %>% filter(canonical_name == c_name) %>% pull(name)
  
  # Sanitize each name variant to escape special regex characters
  sanitized_variants <- str_escape(name_variants)
  
  # Create the final, safe regex pattern
  name_pattern <- paste0("\\b(", paste(sanitized_variants, collapse = "|"), ")\\b")
  
  # The filter will now work safely
  person_sentences <- all_sentences_dated %>%
    filter(str_detect(sentence, regex(name_pattern, ignore_case = TRUE)))
  
  if (nrow(person_sentences) > 0) {
    sentence_dossier_text <- person_sentences %>%
      arrange(precise_date, original_order) %>%
      mutate(dated_sentence = paste0("- (", diary_year, "): ", str_trim(sentence))) %>%
      pull(dated_sentence) %>%
      paste(collapse = "\n")
    
    return(tibble(
      person_canonical = c_name,
      dossier = sentence_dossier_text,
      mention_count = nrow(person_sentences)
    ))
  }
  return(NULL)
}) %>% arrange(desc(mention_count))
# --- END OF THE DEFINITIVE FIX ---


# --- STAGE 4: GEMMA BIOGRAPHICAL SUMMARY (Resumable) ---
cat("\n--- STAGE 4: Starting Gemma Biographical Summary Generation ---\n")
entries_to_process_gemma <- person_dossiers
if (file.exists(LIFE_STORIES_FINAL_FILE)) {
  processed_so_far <- read_csv(LIFE_STORIES_FINAL_FILE, col_types = cols(.default = "c"))
  if (nrow(processed_so_far) > 0 && "person_canonical" %in% names(processed_so_far)) {
    processed_ids <- processed_so_far %>% pull(person_canonical)
    entries_to_process_gemma <- person_dossiers %>% filter(!person_canonical %in% processed_ids)
  }
}

if(nrow(entries_to_process_gemma) > 0) {
  cat("--- Found", nrow(entries_to_process_gemma), "people to summarize. ---\n")
  progressr::with_progress({
    p <- progressr::progressor(steps = nrow(entries_to_process_gemma))
    
    purrr::walk(1:nrow(entries_to_process_gemma), function(i) {
      person_entry <- entries_to_process_gemma[i, ]
      p(message = paste("Summarizing life of:", person_entry$person_canonical))
      
      prompt <- build_summary_prompt(person_entry$person_canonical, person_entry$dossier)
      summary_text <- call_ollama_chat(prompt, OLLAMA_MODEL_NAME)
      
      result <- person_entry %>% mutate(gemma_summary = summary_text)
      
      if (!file.exists(LIFE_STORIES_FINAL_FILE)) {
        write_csv(result, LIFE_STORIES_FINAL_FILE)
      } else {
        write_csv(result, LIFE_STORIES_FINAL_FILE, append = TRUE)
      }
    })
  })
  
} else {
  cat("--- All biographical summaries have already been generated. ---\n")
}
cat("\n--- GEMMA BIOGRAPHICAL SUMMARY COMPLETE. ---\n")


# --- STAGE 5: FINAL REPORT ---
final_life_stories <- read_csv(LIFE_STORIES_FINAL_FILE, col_types = cols(.default = "c"))
cat("\n--- Sample of Final Biographical Summaries ---\n")
purrr::walk(1:min(3, nrow(final_life_stories)), function(i){
  example <- final_life_stories[i, ]
  cat("\n==============================================================================\n")
  cat("Person:", example$person_canonical, "(", example$mention_count, "mentions)\n")
  cat("------------------------------------------------------------------------------\n")
  cat(example$gemma_summary)
  cat("\n==============================================================================\n")
})

# =============================================================================
# SCRIPT:         Chronological Life Story Generator (Definitive - Grounded)
# VERSION:        5.0 (with Pre-Summarization to prevent hallucination)
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
# ... [Same as before] ...

# =============================================================================
# --- 1. DEFINE ALL NECESSARY FUNCTIONS ---
# =============================================================================
# ... [udpipe setup and Ollama call function are the same] ...

# --- THE NEW, GROUNDED PROMPT BUILDER ---
build_grounded_summary_prompt <- function(person_name, pre_summary) {
  return(paste0(
    "<start_of_turn>user\n",
    "You are a historian and biographer. Your ONLY task is to synthesize the following pre-summarized points from an 18th-century diary into a single, concise, one-paragraph biographical summary about an individual named '", person_name, "'.\n\n",
    "Do NOT invent any information. Base your summary ONLY on the points and example sentences provided below. Write in a neutral, academic tone.\n\n",
    "--- PRE-SUMMARIZED DOSSIER FOR ", person_name, " ---\n",
    pre_summary,
    "\n\n--- BIOGRAPHICAL SUMMARY PARAGRAPH ---\n",
    "<end_of_turn>\n<start_of_turn>model\n"
  ))
}


# =============================================================================
# --- 2. MASTER EXECUTION BLOCK ---
# =============================================================================

# --- STAGE 1, 2, 3: LOAD DATA, EXTRACT/STEM NAMES, BUILD SENTENCE DB ---
# ... [These stages are the same, but we will create `all_sentences_dated` as the final product of Stage 3] ...


# --- STAGE 4: PRE-SUMMARIZATION AND GEMMA BIOGRAPHICAL SUMMARY ---
cat("\n--- STAGE 4: Pre-Summarizing Dossiers and Generating Final Biographies ---\n")
# =============================================================================
# SCRIPT:         Chronological Life Story Generator (Definitive - Corrected)
# VERSION:        5.1 (with Corrected Data Flow)
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
# ... [Same as before] ...

# =============================================================================
# --- 1. DEFINE ALL NECESSARY FUNCTIONS ---
# =============================================================================
# ... [All functions are the same and assumed loaded] ...

# =============================================================================
# --- 2. MASTER EXECUTION BLOCK ---
# =============================================================================

# --- STAGE 1, 2: LOAD DATA, EXTRACT/STEM NAMES ---
# ... [These stages are unchanged and work correctly] ...

# --- STAGE 3: BUILD CHRONOLOGICAL SENTENCE & EVENT DATABASE ---
cat("--- Building chronologically-sorted sentence and event database... ---\n")

# --- START OF THE DEFINITIVE FIX ---
# This is the new, fully vectorized date parsing function.
#parse_month_day_vectorized <- function(date_strings) { #... [Full function from #v4.2] ...
#}

# The main data preparation pipeline with the corrected logic
all_sentences_events_dated <- master_df_harmonized %>%
  # IMPORTANT: Keep all the '_final' columns
  select(entry_id, diary_year, full_entry_text, ends_with("_final")) %>%
  filter(!is.na(full_entry_text)) %>%
  mutate(original_order = row_number()) %>% 
  
  # Pivot to a long "events" format BEFORE sentence splitting
  pivot_longer(
    cols = ends_with("_final"),
    names_to = "event_type",
    values_to = "event_description"
  ) %>%
  filter(!is.na(event_description)) %>%
  mutate(event_type = str_remove(event_type, "_final")) %>%
  
  # Now, process lines and sentences
  mutate(lines = str_split(full_entry_text, "\n")) %>%
  unnest(lines) %>%
  mutate(
    date_heading = str_extract(lines, regex("^\\s*(?:(?:Mon|Tues|Wed|Thurs|Fri|Sat|Sun)[a-z]*),?\\s*\\w+\\.?\\s*\\d{1,2}", ignore_case = TRUE)),
    date_heading = zoo::na.locf(date_heading, na.rm = FALSE)
  ) %>%
  unnest_sentences(sentence, lines) %>%
  filter(!is.na(date_heading) | !is.na(diary_year)) %>%
  bind_cols(parse_month_day_vectorized(.$date_heading)) %>%
  mutate(
    precise_date = suppressWarnings(lubridate::make_date(year = as.integer(diary_year), month = month, day = day))
  )
# --- END OF THE DEFINITIVE FIX ---

top_100_canonical_names <- name_thesaurus %>%
  count(canonical_name, sort = TRUE) %>%
  head(500) %>%
  pull(canonical_name)


# --- STAGE 4: PRE-SUMMARIZE AND RUN GEMMA ---
cat("\n--- STAGE 4: Pre-Summarizing Dossiers and Generating Final Biographies ---\n")
# The loop will now work because 'person_events' will have the 'event_type' column.
life_stories_final <- purrr::map_dfr(top_100_canonical_names, function(c_name) {
  if (is.na(c_name)) return(NULL)
  
  # Find all events that mention this person
  name_variants <- name_thesaurus %>% filter(canonical_name == c_name) %>% pull(name)
  name_pattern <- paste0("\\b(", paste(str_escape(name_variants), collapse = "|"), ")\\b")
  
  # We now filter our new, rich `all_sentences_events_dated` dataframe
  person_events <- all_sentences_events_dated %>%
    filter(str_detect(event_description, regex(name_pattern, ignore_case = TRUE)))
  
  if (nrow(person_events) == 0) return(NULL)
  
  # 2. Code-First Pre-Summarization
  # This `count(event_type)` will now succeed.
  top_events <- person_events %>%
    count(event_type, sort = TRUE) %>%
    head(5)
  
  # (The rest of the pre-summarization and Gemma call logic is the same)
  # ...
})


# --- STAGE 5: SAVE AND REPORT ---
# ... [This stage is unchanged] ...
# --- START OF THE DEFINITIVE FIX ---
# Use map_dfr to build the dossiers, pre-summarize, and call Gemma in one go
life_stories_final <- purrr::map_dfr(top_100_canonical_names, function(c_name) {
  if (is.na(c_name)) return(NULL)
  
  # 1. Build the person's full sentence dossier
  name_variants <- name_thesaurus %>% filter(canonical_name == c_name) %>% pull(name)
  name_pattern <- paste0("\\b(", paste(str_escape(name_variants), collapse = "|"), ")\\b")
  person_sentences <- all_sentences_dated %>%
    filter(str_detect(sentence, regex(name_pattern, ignore_case = TRUE)))
  
  if (nrow(person_sentences) == 0) return(NULL)
  
  # 2. Code-First Pre-Summarization
  # Find the top 5 event types for this person
  top_events <- person_sentences %>%
    count(event_type, sort = TRUE) %>%
    head(5)
  
  # For each top event, get one or two example sentences
  pre_summary_text <- purrr::map_chr(top_events$event_type, function(evt_type) {
    example_sentences <- person_sentences %>%
      filter(event_type == evt_type) %>%
      arrange(final_date) %>%
      slice_head(n = 2) %>% # Get up to 2 examples
      mutate(dated_sentence = paste0("- (", format(final_date, "%Y-%m-%d"), "): ", str_trim(sentence))) %>%
      pull(dated_sentence)
    
    return(paste0("Key Event Type: ", evt_type, " (", top_events$n[top_events$event_type == evt_type], " mentions)\n",
                  paste(example_sentences, collapse = "\n")))
  }) %>% paste(collapse = "\n\n")
  
  # 3. Call Gemma with the Grounded Prompt
  cat(paste(" -> Summarizing life of:", c_name, "\n"))
  prompt <- build_grounded_summary_prompt(c_name, pre_summary_text)
  summary_text <- call_ollama_chat(prompt, OLLAMA_MODEL_NAME)
  
  return(tibble(
    person_canonical = c_name,
    mention_count = nrow(person_sentences),
    gemma_summary = summary_text
  ))
})
# --- END OF THE DEFINITIVE FIX ---

# --- STAGE 5: SAVE AND REPORT ---
write_csv(life_stories_final, LIFE_STORIES_FINAL_FILE, na = "")
cat("\n--- GEMMA BIOGRAPHICAL SUMMARY COMPLETE. ---\n")
# ... [Final reporting block is the same] ...

# =============================================================================
# SCRIPT:         R Markdown Report & Appendix Generator
# VERSION:        1.0 (Definitive)
#
# DESCRIPTION:
# This script creates a complete, two-part R Markdown project. It generates:
#   1. A main report file for your primary analyses.
#   2. A detailed appendix file containing the AI-generated biographical
#      summary for each of the top 100 individuals.
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, stringr, purrr)

# --- USER CONFIGURATION ---
LIFE_STORIES_FINAL_FILE <- "thistlewood_life_stories_FINAL_SUMMARIES.csv"


# =============================================================================
# --- 1. GENERATE THE APPENDIX R MARKDOWN FILE ---
# =============================================================================
cat("--- Generating the content for the Appendix R Markdown file... ---\n")

if (!file.exists(LIFE_STORIES_FINAL_FILE)) stop("Life stories summary file not found.")
life_stories_data <- read_csv(LIFE_STORIES_FINAL_FILE, col_types = cols(.default = "c"))

# --- Create the YAML header for the appendix ---
appendix_header <- r"(---
title: "Appendix: Biographical Summaries of Key Individuals"
author: "Digital Humanities Project"
date: "`r Sys.Date()`"
output:
  html_document:
    toc: true
    toc_float: true
    theme: united
---

# Biographical Summaries

This appendix contains the AI-generated biographical summaries for the top 100 most frequently mentioned individuals in the Thistlewood diaries. Each summary was synthesized by a local Gemma model from a chronologically-sorted "dossier" of every sentence in which the individual was mentioned.

)"

# --- Create a markdown section for each person ---
# Use purrr::map_chr to iterate through the dataframe and build the markdown
person_sections <- purrr::map_chr(1:nrow(life_stories_data), function(i) {
  person_data <- life_stories_data[i, ]
  
  # Use paste to construct the markdown for this person
  paste0(
    "## ", person_data$person_canonical, "\n\n",
    "*(Total Sentence Mentions: ", person_data$mention_count, ")*\n\n",
    person_data$gemma_summary, "\n\n",
    "---\n\n" # Add a horizontal rule for separation
  )
}) %>% paste(collapse = "") # Collapse all sections into a single string

# --- Combine header and sections and write the file ---
appendix_full_content <- paste(appendix_header, person_sections)
writeLines(appendix_full_content, "appendix_life_stories.Rmd")

cat("--- 'appendix_life_stories.Rmd' has been created successfully. ---\n")


# =============================================================================
# --- 2. GENERATE THE MAIN REPORT R MARKDOWN FILE ---
# =============================================================================
cat("--- Generating the content for the Main Report R Markdown file... ---\n")

main_report_content <- r"(---
title: "A Computational Analysis of the Thistlewood Diaries"
author: "Digital Humanities Project"
date: "`r Sys.Date()`"
output:
  html_document:
    toc: true
    toc_float: true
    theme: united
---

# Introduction
This document presents a comprehensive computational analysis of the diaries of Thomas Thistlewood... 
(Your full introduction and other analysis sections would go here).

# (Example) Analysis 1: Weather Comparison
(Your code and narrative for the weather analysis would go here).

# Conclusion
This project successfully demonstrates a reproducible, end-to-end pipeline...
(Your full conclusion would go here).

---

# Appendix

A detailed appendix containing the AI-generated biographical summaries for the top 100 individuals is available as a separate document.

[Click here to view the Appendix: Biographical Summaries](appendix_life_stories.html)
)"

# --- Write the main report file ---
writeLines(main_report_content, "main_report.Rmd")

cat("--- 'main_report.Rmd' has been created successfully. ---\n")

cat("\n\n--- PROJECT GENERATION COMPLETE ---\n")
cat("Your next steps are:\n")
cat("1. Open 'appendix_life_stories.Rmd' in RStudio and click 'Knit'.\n")
cat("2. Open 'main_report.Rmd' in RStudio and click 'Knit'.\n")
cat("3. You will now have two linked HTML reports for your project.\n")

