# =============================================================================
# SCRIPT:         Definitive Local Diary Processing via Ollama
# VERSION:        13.0 (Self-Contained, Resumable, Ollama-Only)
#
# DESCRIPTION:
# This is the definitive, final R script for processing the Thistlewood
# diaries using a local Gemma model served by Ollama. It is hardened,
# fully resumable, and contains all necessary code in a single block.
#
# --- PREREQUISITES ---
# 1. Ollama is installed and running on your local machine.
# 2. You have successfully run `ollama run gemma:2b` in your terminal.
# =============================================================================


# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, purrr, stringr, jsonlite, httr, knitr, progressr)

# --- USER CONFIGURATION ---
ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
LOCAL_RUN_OUTPUT_FILE <- "thistlewood_interpretation_OLLAMA_RUN.csv"

# This MUST match the model name you have successfully pulled with Ollama
OLLAMA_MODEL_NAME <- "gemma3:4b"
OLLAMA_API_URL <- "http://localhost:11434/api/chat"


# =============================================================================
# --- 1. DEFINE ALL NECESSARY FUNCTIONS (DEFINITIVE VERSIONS) ---
# =============================================================================

#' Sends a hardened chat request to the local Ollama /api/chat endpoint.
call_ollama_chat <- function(prompt_text, model_name) {
  tryCatch({
    body <- list(
      model   = model_name,
      messages = list(
        list(role = "system", content = "You are a data extraction bot. Your ONLY job is to return a single, raw JSON object and nothing else."),
        list(role = "user", content = prompt_text)
      ),
      stream  = FALSE,
      format = "json"
    )
    response <- httr::POST(
      url  = OLLAMA_API_URL,
      body = body,
      encode = "json",
      httr::add_headers(`Content-Type` = "application/json"),
      httr::timeout(600)
    )
    if (httr::http_error(response)) { return(paste("OLLAMA_HTTP_ERROR:", httr::status_code(response), httr::content(response, "text"))) }
    raw_content <- httr::content(response, "text", encoding = "UTF-8")
    parsed_json <- fromJSON(raw_content, simplifyVector = FALSE)
    return(parsed_json$message$content)
  }, error = function(e) { return(paste("OLLAMA_ERROR:", e$message)) })
}

#' The definitive, schema-enforcing parser.
safely_parse_gemini_json_v4 <- function(raw_response, required_keys) {
  if (is.null(raw_response) || nchar(raw_response) < 2 || grepl("OLLAMA_ERROR", raw_response)) return(tibble(error_message = raw_response))
  json_text <- str_extract(raw_response, "(?s)\\{.*\\}")
  if (is.na(json_text)) return(tibble(error_message = "No valid JSON object found.", raw_response = raw_response))
  parsed_data <- tryCatch({fromJSON(json_text, simplifyVector = FALSE)}, error = function(e) list(error_message = paste("JSON Parse Error:", e$message)))
  if ("error_message" %in% names(parsed_data)) return(as_tibble(parsed_data))
  filtered_list <- parsed_data[names(parsed_data) %in% required_keys]
  flattened_list <- purrr::map(filtered_list, ~ paste(unlist(.x), collapse = "; "))
  return(as_tibble(flattened_list))
}

#' Builds the prompt for the Gemma model.
build_gemma_prompt <- function(text) {
  return(paste0(
    "You are a data extraction bot. Your ONLY job is to analyze the user's text and return a single, raw JSON object. ",
    "The required keys are: `people`, `geography`, `economy`, `weather`, `punishment`, `slavery`, `sex_and_sexuality`, `family_matters`, and `religion`. ",
    "For each key, provide a brief summary or list of mentions from the text. If a theme is not present, return an empty string. ",
    "Do NOT add any conversational text or markdown formatting. Respond ONLY with the JSON object.\n",
    "--- TEXT TO ANALYZE ---\n",
    text
  ))
}

#' The main processing function for a single entry.
process_entry_with_ollama <- function(entry, model_name) {
  MAX_CHARS <- 8000
  if (nchar(entry$full_entry_text) > MAX_CHARS) {
    entry$full_entry_text <- substr(entry$full_entry_text, 1, MAX_CHARS)
  }
  prompt <- build_gemma_prompt(entry$full_entry_text)
  raw_response <- call_ollama_chat(prompt, model_name)
  required_keys <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sex_and_sexuality", "family_matters", "religion")
  parsed_data <- safely_parse_gemini_json_v4(raw_response, required_keys)
  if ("error_message" %in% names(parsed_data)) {
    return(tibble(entry_id = entry$entry_id, error_message = parsed_data$error_message))
  }
  return(bind_cols(entry %>% select(entry_id), parsed_data))
}


# =============================================================================
# --- 2. MASTER EXECUTION BLOCK (Resumable) ---
# =============================================================================

# --- Load the full list of entries to process ---
if (!file.exists(ORIGINAL_DATA_FILE)) stop("Original data file not found.")
all_entries <- readRDS(ORIGINAL_DATA_FILE)

# --- Resumable Logic ---
entries_to_process_local <- all_entries
if (file.exists(LOCAL_RUN_OUTPUT_FILE)) {
  processed_so_far <- read_csv(LOCAL_RUN_OUTPUT_FILE, col_types = cols(.default = "c"))
  if (nrow(processed_so_far) > 0 && "entry_id" %in% names(processed_so_far)) {
    cat("  -> Found", nrow(processed_so_far), "previously processed entries. Resuming...\n")
    processed_ids <- processed_so_far %>% pull(entry_id)
    entries_to_process_local <- all_entries %>% filter(!entry_id %in% processed_ids)
  }
}

# --- The Main, Resumable Loop with Progress Bar ---
if (nrow(entries_to_process_local) > 0) {
  cat("\n--- Starting Local Gemma (Ollama) Processing on", nrow(entries_to_process_local), "remaining entries ---\n")
  
  if (!file.exists(LOCAL_RUN_OUTPUT_FILE)) {
    # Define a complete header to prevent file corruption
    tibble(
      entry_id = character(), people = character(), geography = character(), 
      economy = character(), weather = character(), punishment = character(), 
      slavery = character(), sex_and_sexuality = character(), 
      family_matters = character(), religion = character(), error_message = character()
    ) %>% write_csv(LOCAL_RUN_OUTPUT_FILE)
  }
  
  progressr::with_progress({
    p <- progressr::progressor(steps = nrow(entries_to_process_local))
    purrr::walk(1:nrow(entries_to_process_local), function(i) {
      entry_to_process <- entries_to_process_local[i, ]
      p(message = paste("Processing:", entry_to_process$entry_id))
      result <- process_entry_with_ollama(entry_to_process, OLLAMA_MODEL_NAME)
      write_csv(result, LOCAL_RUN_OUTPUT_FILE, append = TRUE)
    })
  })
  
} else {
  cat("\n--- All entries have already been processed. ---\n")
}

cat("\n--- LOCAL GEMMA (Ollama) PROCESSING COMPLETE. ---\n")
cat("--- You can now proceed to the final data assembly and analysis using the", LOCAL_RUN_OUTPUT_FILE, "file.\n")



# =============================================================================
# SCRIPT:         "Chat with Your Data" - RAG for the Thistlewood Diaries
# VERSION:        2.0 (Definitive, Self-Contained)
#
# DESCRIPTION:
# This script provides a function that allows you to query your complete
# Thistlewood dataset in natural language. It uses a Retrieval-Augmented
# Generation (RAG) workflow.
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, stringr, httr, jsonlite)

# --- USER CONFIGURATION ---
FINAL_MASTER_FILE <- "thistlewood_MASTER_DATASET_FINAL.csv"


# =============================================================================
# --- 1. DEFINE ALL NECESSARY FUNCTIONS ---
# =============================================================================

# Your proven, hardened Ollama call function


#' Builds a prompt for the RAG workflow
build_rag_prompt <- function(question, context) {
  return(paste0(
    "<start_of_turn>user\n",
    "You are a historical research assistant. Your task is to answer the user's QUESTION based ONLY on the CONTEXT provided below from an 18th-century diary. Do not use any outside knowledge. Synthesize the information into a concise, clear answer. If the answer is not in the context, state that the provided entries do not contain the information.\n\n",
    "--- CONTEXT ---\n",
    context,
    "\n\n--- QUESTION ---\n",
    question,
    "\n\n--- ANSWER ---\n",
    "<end_of_turn>\n<start_of_turn>model\n"
  ))
}

#' The main RAG query function
query_thistlewood_rag <- function(question, df, model_name) {
  
  cat("--- Received Query:", question, "---\n")
  
  # --- STEP 1: RETRIEVAL (Code-First Search) ---
  # A simple keyword extractor (can be made more sophisticated)
  keywords <- str_extract_all(question, "\\b[A-Z][a-z]+\\b")[[1]]
  if (length(keywords) == 0) stop("Could not identify a keyword (e.g., a capitalized name) in your question.")
  
  cat(" -> Identified keywords:", paste(keywords, collapse=", "), "\n")
  search_pattern <- paste(keywords, collapse = "|")
  
  # Retrieve relevant data from the harmonized master dataframe
  retrieved_data <- df %>%
    # Filter for rows where any of the final thematic columns mention our keywords
    filter(if_any(ends_with("_final"), ~ str_detect(., regex(search_pattern, ignore_case = TRUE)))) %>%
    select(diary_year, full_entry_text) %>%
    head(5) # Limit to the top 5 matches to keep the context manageable
  
  if (nrow(retrieved_data) == 0) {
    return("I could not find any diary entries matching your keywords.")
  }
  
  # --- STEP 2: AUGMENTATION (Build the Context) ---
  context_block <- retrieved_data %>%
    mutate(context_entry = paste0("--- Entry from ", diary_year, " ---\n", full_entry_text)) %>%
    pull(context_entry) %>%
    paste(collapse = "\n\n")
  
  cat(" -> Found", nrow(retrieved_data), "relevant entries. Building context for Gemma...\n")
  
  # --- STEP 3: GENERATION (Call the AI) ---
  final_prompt <- build_rag_prompt(question, context_block)
  
  cat(" -> Sending context and question to Gemma...\n")
  answer <- call_ollama_chat(final_prompt, model_name)
  
  return(answer)
}


# =============================================================================
# --- 2. USAGE EXAMPLE ---
# =============================================================================

# --- Load the master dataset ONCE ---
if (!file.exists(FINAL_MASTER_FILE)) stop("Master dataset not found.")
# It is assumed your master_df_harmonized is already loaded. If not:
# master_df_harmonized <- read_csv(FINAL_MASTER_FILE, col_types=cols(.default="c")) %>%
#    ... [full harmonization logic] ...

# --- Ask a question ---
my_question <- "What happened to a person named Derby?"
gemma_answer <- query_thistlewood_rag(my_question, master_df_harmonized, OLLAMA_MODEL_NAME)

# --- Print the final answer ---
cat("\n\n========================================\n")
cat("---          GEMMA'S ANSWER            ---\n")
cat("========================================\n\n")
cat(gemma_answer)


# =============================================================================
# SCRIPT:         "Chat with Your Data" - Definitive Tunable RAG Script
# VERSION:        2.4 (Fully Self-Contained and Corrected)
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---

# --- START OF THE DEFINITIVE FIX ---
# We explicitly load the 'fs' package, which contains the 'file_exists' function.
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, stringr, httr, jsonlite, fs)
# --- END OF THE DEFINITIVE FIX ---

# --- USER CONFIGURATION ---
FINAL_MASTER_FILE <- "thistlewood_MASTER_DATASET_FINAL.csv"
model_name<-OLLAMA_MODEL_NAME


# =============================================================================
# --- 1. DEFINE ALL NECESSARY FUNCTIONS (COMPLETE) ---
# =============================================================================

#' Sends a hardened chat request to the local Ollama /api/chat endpoint
call_ollama_chat_hardened <- function(system_prompt, user_prompt, model_name) {
  tryCatch({
    body <- list(
      model   = model_name,
      messages = list(
        list(role = "system", content = system_prompt),
        list(role = "user", content = user_prompt)
      ),
      stream  = FALSE
    )
    response <- httr::POST(
      url  = "http://localhost:11434/api/chat",
      body = body,
      encode = "json",
      httr::add_headers(`Content-Type` = "application/json"),
      httr::timeout(600)
    )
    httr::stop_for_status(response)
    raw_content <- httr::content(response, "text", encoding = "UTF-8")
    parsed_json <- fromJSON(raw_content, simplifyVector = FALSE)
    return(parsed_json$message$content)
  }, error = function(e) {
    return(paste("OLLAMA_ERROR:", e$message))
  })
}

#' The main RAG query function (now fully implemented and tunable)
query_thistlewood_rag_v3 <- function(question, df, model_name, num_entries = 15) {
  
  cat("--- Received Query:", question, "---\n")
  cat("--- Retrieving up to", num_entries, "relevant entries...\n")
  
  # --- STEP 1: RETRIEVAL ---
  keywords <- str_extract_all(question, "\\b[A-Z][a-z]+\\b")[[1]]
  if (length(keywords) == 0) {
    stop("Could not identify a keyword (e.g., a capitalized name) in your question.")
  }
  cat(" -> Identified keywords:", paste(keywords, collapse=", "), "\n")
  search_pattern <- paste(keywords, collapse = "|")
  
  retrieved_data <- df %>%
    filter(if_any(ends_with("_final"), ~ str_detect(., regex(search_pattern, ignore_case = TRUE)))) %>%
    { if (str_detect(question, "\\b\\d{4}\\b")) filter(., diary_year == str_extract(question, "\\b\\d{4}\\b")) else . } %>%
    select(diary_year, full_entry_text) %>%
    head(num_entries)
  
  if (nrow(retrieved_data) == 0) {
    return("I could not find any diary entries matching your keywords.")
  }
  
  # --- STEP 2: AUGMENTATION ---
  context_block <- retrieved_data %>%
    mutate(context_entry = paste0("--- Entry from ", diary_year, " ---\n", full_entry_text)) %>%
    pull(context_entry) %>%
    paste(collapse = "\n\n")
  
  cat(" -> Found", nrow(retrieved_data), "relevant entries. Building context...\n")
  
  # --- STEP 3: GENERATION ---
  system_prompt <- "You are a historical research assistant. Your sole purpose is to answer questions based ONLY on the context provided by the user. Do not use any external knowledge. If the answer is not in the provided text, you must state that the information is not available in the provided entries."
  user_prompt <- paste("CONTEXT:\n", context_block, "\n\nBased only on the context above, answer the following question:", question)
  
  cat(" -> Sending hardened prompt to Gemma...\n")
  answer <- call_ollama_chat_hardened(system_prompt, user_prompt, model_name)
  
  return(answer)
}


# =============================================================================
# --- 2. USAGE EXAMPLE ---
# =============================================================================

# --- Load and Harmonize the master dataset ONCE ---
if (!fs::file_exists(FINAL_MASTER_FILE)) stop("Master dataset not found.")
master_df <- read_csv(FINAL_MASTER_FILE, col_types = cols(.default = "c"))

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

# --- Ask a question, now with the new parameter ---
my_question <- "What punishments were given  in 1756?"
gemma_answer <- query_thistlewood_rag_v3(
  question = my_question,
  df = master_df_harmonized,
  model_name = OLLAMA_MODEL_NAME,
  num_entries = 25 # We are retrieving up to 25 relevant entries
)

# --- Print the final answer ---
cat("\n\n========================================\n")
cat("---          GEMMA'S ANSWER            ---\n")
cat("========================================\n\n")
cat(gemma_answer)


# =============================================================================
# SCRIPT:         "Chat with Your Data" - Definitive RAG Script (Final Corrected)
# VERSION:        2.7
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, stringr, httr, jsonlite, fs, tidyr, tidytext)

# --- USER CONFIGURATION ---
FINAL_MASTER_FILE <- "thistlewood_MASTER_DATASET_FINAL.csv"



# =============================================================================
# --- 1. DEFINE ALL NECESSARY FUNCTIONS (COMPLETE) ---
# =============================================================================

#' Sends a hardened chat request to the local Ollama /api/chat endpoint
call_ollama_chat_hardened <- function(system_prompt, user_prompt, model_name) {
  tryCatch({
    body <- list(model = model_name, messages = list(list(role = "system", content = system_prompt), list(role = "user", content = user_prompt)), stream  = FALSE)
    response <- httr::POST(url  = "http://localhost:11434/api/chat", body = body, encode = "json", httr::add_headers(`Content-Type` = "application/json"), httr::timeout(600))
    httr::stop_for_status(response)
    raw_content <- httr::content(response, "text", encoding = "UTF-8")
    parsed_json <- fromJSON(raw_content, simplifyVector = FALSE)
    return(parsed_json$message$content)
  }, error = function(e) {
    return(paste("OLLAMA_ERROR:", e$message))
  })
}

#' The main RAG query function with an advanced retrieval engine (Fully Implemented)
query_thistlewood_rag_v4 <- function(question, df, model_name, num_entries = 15) {
  
  cat("--- Received Query:", question, "---\n")
  cat("--- Retrieving up to", num_entries, "relevant entries...\n")
  
  # Step 1: Extract meaningful keywords
  question_words <- tibble(text = question) %>%
    unnest_tokens(word, text) %>%
    anti_join(stop_words, by = "word") %>%
    pull(word)
  if (length(question_words) == 0) stop("Your question does not contain any searchable keywords.")
  cat(" -> Identified keywords:", paste(question_words, collapse=", "), "\n")
  search_pattern <- paste(question_words, collapse = "|")
  
  # Step 2: Search across all relevant text columns and score the results
  retrieved_data <- df %>%
    unite("search_text", ends_with("_final"), sep = " ", na.rm = TRUE) %>%
    mutate(relevance_score = str_count(tolower(search_text), tolower(search_pattern))) %>%
    filter(relevance_score > 0) %>%
    { if (str_detect(question, "\\b\\d{4}\\b")) filter(., diary_year == str_extract(question, "\\b\\d{4}\\b")) else . } %>%
    arrange(desc(relevance_score)) %>%
    select(diary_year, full_entry_text) %>%
    head(num_entries)
  
  if (nrow(retrieved_data) == 0) {
    return("I could not find any diary entries matching your keywords.")
  }
  
  # --- START OF THE DEFINITIVE FIX: FULL AUGMENTATION & GENERATION LOGIC ---
  # STEP 2.5: AUGMENTATION
  context_block <- retrieved_data %>%
    mutate(context_entry = paste0("--- Entry from ", diary_year, " ---\n", full_entry_text)) %>%
    pull(context_entry) %>%
    paste(collapse = "\n\n")
  
  cat(" -> Found", nrow(retrieved_data), "relevant entries. Building context...\n")
  
  # STEP 3: GENERATION
  system_prompt <- "You are a historical research assistant. Your sole purpose is to answer questions based ONLY on the context provided by the user. Do not use any external knowledge. If the answer is not in the provided text, you must state that the information is not available in the provided entries."
  user_prompt <- paste("CONTEXT:\n", context_block, "\n\nBased only on the context above, answer the following question:", question)
  
  cat(" -> Sending hardened prompt to Gemma...\n")
  answer <- call_ollama_chat_hardened(system_prompt, user_prompt, model_name)
  # --- END OF THE DEFINITIVE FIX ---
  
  return(answer)
}


# =============================================================================
# --- 2. USAGE EXAMPLE ---
# =============================================================================

# --- Load and Harmonize the master dataset ONCE ---
if (!fs::file_exists(FINAL_MASTER_FILE)) stop("Master dataset not found.")
master_df <- read_csv(FINAL_MASTER_FILE, col_types = cols(.default = "c"))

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

# --- Ask a question ---
my_question <- "What punishments were given to Derby in 1756?"
gemma_answer <- query_thistlewood_rag_v4(
  question = my_question,
  df = master_df_harmonized,
  model_name = OLLAMA_MODEL_NAME,
  num_entries = 25
)

# --- Print the final answer ---
cat("\n\n========================================\n")
cat("---          GEMMA'S ANSWER            ---\n")
cat("========================================\n\n")
cat(gemma_answer)


# Load necessary libraries
library(dplyr)
library(ggplot2)

# Ensure the dataframe `master_df` is loaded in your R environment before running this script.

# --- Data Processing and Visualization ---

# Wrangle the data to create a summary of punishments per year
punishment_over_time <- master_df %>%
  # Convert diary_year to a numeric type for proper ordering on the x-axis
  mutate(diary_year = as.numeric(diary_year)) %>%
  # Create a new column 'has_punishment' which is TRUE if the 
  # 'punishment' column is not NA, and FALSE otherwise.
  mutate(has_punishment = !is.na(punishment)) %>%
  # Group by year to count entries within each year
  group_by(diary_year) %>%
  # Count the number of entries where a punishment was recorded
  summarise(punishment_count = sum(has_punishment, na.rm = TRUE)) %>%
  # Remove any potential NA years from the summary
  filter(!is.na(diary_year))

# Create the line plot
ggplot(punishment_over_time, aes(x = diary_year, y = punishment_count)) +
  geom_line(color = "red", group = 1) +  # group = 1 ensures a single line connects all points
  geom_point(color = "red") +
  labs(
    title = "Frequency of Recorded Punishments in Thistlewood's Diaries",
    x = "Year",
    y = "Number of Diary Entries with Punishment"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5), # Center the plot title
    axis.text.x = element_text(angle = 45, hjust = 1) # Angle x-axis text for readability
  )



# ===================================================================
# FINAL SCRIPT V3 - REVISED PROMPTS FOR GEMMA MODEL
# ===================================================================

# -- 1. LOAD LIBRARIES --
library(httr)
library(jsonlite)
library(dplyr)
library(glue)
library(stringr)


# -- 2. OLLAMA CONFIGURATION --
# Sticking with the user-specified model.

OLLAMA_API_URL    <- "http://localhost:11434/api/chat"


# -- 3. CORE API FUNCTION (UNCHANGED) --
# This function is robust and does not need changes.
call_ollama_chat <- function(prompt_text, model_name) {
  tryCatch({
    # No system prompt here; we are putting all instructions in the user prompt.
    body <- list(
      model   = model_name,
      messages = list(list(role = "user", content = prompt_text)),
      stream  = FALSE
    )
    response <- httr::POST(
      url    = OLLAMA_API_URL, body   = body, encode = "json",
      httr::add_headers(`Content-Type` = "application/json"), httr::timeout(600)
    )
    httr::stop_for_status(response)
    raw_content <- httr::content(response, "text", encoding = "UTF-8")
    parsed_json <- fromJSON(raw_content, simplifyVector = FALSE)
    return(trimws(parsed_json$message$content))
  }, error = function(e) {
    return(paste("OLLAMA_ERROR:", e$message))
  })
}


# ===================================================================
# -- 4. REVISED PROMPT TEMPLATES --
# ===================================================================

# -- PROMPT C: "Ultra-Focused Zero-Shot" --
# This prompt is extremely direct and removes the example to reduce complexity.
PROMPT_C_TEMPLATE <- r"(
### ROLE ###
You are an expert historical linguist.

### TASK ###
Your task is to translate the provided 18th-century diary entry into modern, plain English.

### INSTRUCTIONS ###
1.  Read the `CONTEXT` data to understand keywords and themes.
2.  Translate all archaic words, phonetic spellings, and abbreviations (e.g., 'y.' -> 'the', 'rec'd' -> 'received', '&c' -> 'etc.').
3.  Preserve the original meaning and tone without adding any new information.

### CRITICAL RULES ###
- **DO NOT** add conversational greetings, explanations, or summaries.
- **DO NOT** analyze, format, or create lists.
- **DO NOT** invent any information not present in the original text.
- **YOUR ONLY OUTPUT** must be the raw, translated text.

---
### CONTEXT ###
{context_json}

### DIARY ENTRY ###
{original_text}

### MODERN TRANSLATION ###
)"


# -- PROMPT D: "Lean Few-Shot" (RECOMMENDED) --
# This uses a short, clear example to teach the core skill without being overwhelming.
PROMPT_D_TEMPLATE <- r"(
### ROLE ###
You are an expert historical linguist. Your task is to translate the provided 18th-century diary entry into modern, plain English, following the style of the example.

### CRITICAL RULES ###
- **DO NOT** add conversational greetings, summaries, or any text besides the translation.
- **DO NOT** invent information.
- **ONLY** output the raw, translated text.

---
### EXAMPLE ###
ENTRY: "Rec'd paym't from Mr. Jones for y. sugar, amount'g to 5 Pounds."
TRANSLATION: "Received payment from Mr. Jones for the sugar, amounting to 5 Pounds."
---

### ACTUAL TASK ###
CONTEXT: {context_json}
ENTRY: "{original_text}"
TRANSLATION:
)"


# -- 5. TRANSLATION WRAPPER FUNCTION (WITH TEXT CLEANING) --
translate_entry <- function(df_row, prompt_template, model_name) {
  context_json <- toJSON(as.list(df_row), auto_unbox = TRUE, na = "null")
  
  # Pre-process the text to make it cleaner for the model
  cleaned_text <- df_row$full_entry_text %>%
    str_replace_all("[\r\n]+", " ") %>%
    str_replace_all("\\s+", " ") %>%
    trimws()
  
  # Build the final prompt using the CLEANED text
  final_prompt <- glue(
    prompt_template,
    context_json = context_json,
    original_text = cleaned_text
  )
  
  translation <- call_ollama_chat(final_prompt, model_name)
  Sys.sleep(0.5) 
  return(translation)
}


# ===================================================================
# -- 6. MAIN EXECUTION --
# ===================================================================

# NOTE: Make sure `master_df_harmonized` is loaded in your environment.
test_df <- head(master_df_harmonized, 2916)

# --- Process using Prompt C (Zero-Shot) ---
cat("--- Starting translations using Prompt C (Ultra-Focused Zero-Shot) ---\n")
translations_c <- lapply(1:nrow(test_df), function(i) {
  cat("Processing row", i, "with Prompt C...\n")
  translate_entry(test_df[i, ], PROMPT_C_TEMPLATE, OLLAMA_MODEL_NAME)
})
test_df$translation_prompt_c <- unlist(translations_c)


# --- Process using Prompt D (Lean Few-Shot) ---
cat("\n--- Starting translations using Prompt D (Lean Few-Shot) ---\n")
translations_d <- lapply(1:nrow(test_df), function(i) {
  cat("Processing row", i, "with Prompt D...\n")
  translate_entry(test_df[i, ], PROMPT_D_TEMPLATE, OLLAMA_MODEL_NAME)
})
test_df$translation_prompt_d <- unlist(translations_d)

cat("\n--- Translation Complete ---\n\n")


# -- 7. VIEW RESULTS --
cat("--- Side-by-Side Comparison of New Translations ---\n")
# Select the original text and the two new translation columns for direct comparison v
print(
  select(test_df, full_entry_text, translation_prompt_c, translation_prompt_d),
  n = Inf,
  width = Inf
)

