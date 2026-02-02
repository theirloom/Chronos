#C:\Users\josho\miniconda3


# =============================================================================
# SCRIPT:         Local Diary Processing with Gemma (Definitive Setup v3.5)
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, purrr, stringr, jsonlite, reticulate, transformers)

# --- USER CONFIGURATION ---
ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
LOCAL_RUN_OUTPUT_FILE <- "thistlewood_interpretation_GEMMA_RUN.csv"
CONDA_ENV_NAME <- "r-huggingface"

# --- PASTE THE FULL PATH TO YOUR CONDA EXECUTABLE FROM STEP 3 HERE ---
# It should end with \\Scripts\\conda.exe (use double backslashes)
# Example: "C:\\Users\\josho\\miniconda3\\Scripts\\conda.exe"
YOUR_CONDA_PATH <- "C:\\Users\\josho\\miniconda3\\Scripts\\conda.exe"

# =============================================================================
# --- 1. ACTIVATE PYTHON ENVIRONMENT & INITIALIZE MODEL ---
# =============================================================================
cat("--- Activating Python environment '", CONDA_ENV_NAME, "' and initializing Gemma model ---\n", sep="")

# --- THE DEFINITIVE FIX ---
# We are now explicitly telling reticulate where to find conda.
use_condaenv(CONDA_ENV_NAME, conda = YOUR_CONDA_PATH, required = TRUE)
# --- END OF THE DEFINITIVE FIX ---

cat("--- Initializing local Gemma model and tokenizer. This may take a while...\n")
tokenizer <- AutoTokenizer$from_pretrained("google/gemma-2b-it")
gemma_model <- AutoModelForCausalLM$from_pretrained("google/gemma-2b-it")
cat("--- Gemma model initialized successfully. ---\n")


# =============================================================================
# SCRIPT:         Local Diary Processing with Gemma (via Direct Conda Env)
# VERSION:        3.3 (Definitive, Self-Contained, Resumable)
#
# DESCRIPTION:
# This is the definitive R script for running the local Gemma analysis.
# It activates the pre-configured Conda environment, initializes the model,
# and processes the diary entries in a fully resumable loop.
# =============================================================================


# --- 0. SETUP: LIBRARIES & CONFIGURATION ---

if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, purrr, stringr, jsonlite, reticulate, transformers)

# --- USER CONFIGURATION ---
ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
LOCAL_RUN_OUTPUT_FILE <- "thistlewood_interpretation_GEMMA_RUN.csv"
CONDA_ENV_NAME <- "r-huggingface" # The environment you successfully configured


# =============================================================================
# --- 1. ACTIVATE PYTHON ENVIRONMENT & INITIALIZE MODEL ---
# =============================================================================
cat("--- Activating Python environment '", CONDA_ENV_NAME, "' and initializing Gemma model ---\n", sep="")
tryCatch({
  use_condaenv(CONDA_ENV_NAME, required = TRUE)
}, error = function(e){
  stop(paste("Failed to activate Conda environment:", CONDA_ENV_NAME, ". Please ensure it was created correctly."))
})

# Initialize the Gemma Tokenizer and Model
# This will download the model files on the first run (can be 5-10 GB).
cat("--- Initializing local Gemma model and tokenizer. This will download the model files (5-10 GB) on the first run. Please be patient...\n")
tokenizer <- AutoTokenizer$from_pretrained("google/gemma-2b-it")
gemma_model <- AutoModelForCausalLM$from_pretrained("google/gemma-2b-it")
cat("--- Gemma model initialized successfully. ---\n")


# =============================================================================
# --- 2. DEFINE LOCAL GEMMA FUNCTIONS (COMPLETE) ---
# =============================================================================

#' Calls the local Gemma model using the 'transformers' package.
call_gemma_local_v2 <- function(prompt, model, tokenizer) {
  tryCatch({
    inputs <- tokenizer$encode(prompt, return_tensors = "pt")
    outputs <- model$generate(inputs, max_new_tokens = 1024, do_sample = TRUE, temperature = 0.2)
    response_text <- tokenizer$decode(outputs[0])
    return(response_text)
  }, error = function(e) { return(paste("LOCAL_MODEL_ERROR:", e$message)) })
}

# The robust parser from our previous work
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

build_gemma_prompt <- function(text) {
  return(paste0(
    "<start_of_turn>user\n",
    "You are a data extraction bot. Your ONLY job is to analyze the user's text and return a single, raw JSON object. ",
    "The required keys are: `people`, `geography`, `economy`, `weather`, `punishment`, `slavery`, `sex_and_sexuality`, `family_matters`, and `religion`. ",
    "For each key, provide a brief summary or list of mentions from the text. If a theme is not present, return an empty string. ",
    "Do NOT add any conversational text, explanations, or markdown formatting. Respond ONLY with the JSON object.\n",
    "--- TEXT TO ANALYZE ---\n",
    text,
    "<end_of_turn>\n<start_of_turn>model\n"
  ))
}

process_entry_with_gemma_v2 <- function(entry, model, tokenizer) {
  # Proactively truncate to prevent very long processing times
  MAX_CHARS <- 8000
  if (nchar(entry$full_entry_text) > MAX_CHARS) {
    entry$full_entry_text <- substr(entry$full_entry_text, 1, MAX_CHARS)
  }
  
  prompt <- build_gemma_prompt(entry$full_entry_text)
  raw_response <- call_gemma_local_v2(prompt, model, tokenizer)
  cleaned_response <- stringr::str_remove(raw_response, stringr::fixed(prompt))
  parsed_data <- safely_parse_gemini_json_v3(cleaned_response)
  required_keys <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sex_and_sexuality", "family_matters", "religion")
  
  if (validate_response(parsed_data, required_keys) == "SUCCESS") {
    # Add a suffix to distinguish these results from code-first facts
    ai_results <- parsed_data %>% rename_with(~ paste0(., "_gemma"))
    return(bind_cols(entry %>% select(entry_id), ai_results))
  }
  return(tibble(entry_id = entry$entry_id, error_message = "Local Gemma processing failed."))
}


# =============================================================================
# --- 3. MASTER EXECUTION BLOCK (Resumable) ---
# =============================================================================

# --- Load the full list of entries to process ---
if (!file.exists(ORIGINAL_DATA_FILE)) stop("Original data file not found.")
all_entries <- readRDS(ORIGINAL_DATA_FILE)

# --- Resumable Logic ---
entries_to_process_local <- all_entries
if (file.exists(LOCAL_RUN_OUTPUT_FILE) && file.size(LOCAL_RUN_OUTPUT_FILE) > 0) {
  processed_so_far <- read_csv(LOCAL_RUN_OUTPUT_FILE, col_types = cols(.default = "c"))
  if (nrow(processed_so_far) > 0 && "entry_id" %in% names(processed_so_far)) {
    cat("  -> Found", nrow(processed_so_far), "previously processed entries. Resuming...\n")
    processed_ids <- processed_so_far %>% pull(entry_id)
    entries_to_process_local <- all_entries %>% filter(!entry_id %in% processed_ids)
  }
}

# --- The Main, Resumable Loop ---
if (nrow(entries_to_process_local) > 0) {
  cat("\n--- Starting Local Gemma Processing on", nrow(entries_to_process_local), "remaining entries ---\n")
  
  if (!file.exists(LOCAL_RUN_OUTPUT_FILE)) {
    # Define headers for the output file
    tibble(entry_id = character()) %>% write_csv(LOCAL_RUN_OUTPUT_FILE)
  }
  
  for(i in 1:nrow(entries_to_process_local)) {
    entry_to_process <- entries_to_process_local[i, ]
    cat(paste(" -> Processing entry", i, "of", nrow(entries_to_process_local), ":", entry_to_process$entry_id, "\n"))
    
    result <- process_entry_with_gemma_v2(entry_to_process, gemma_model, tokenizer)
    
    # Save progress immediately
    write_csv(result, LOCAL_RUN_OUTPUT_FILE, append = TRUE)
  }
} else {
  cat("\n--- All entries have already been processed. ---\n")
}

cat("\n--- LOCAL GEMMA PROCESSING COMPLETE. ---\n")
cat("--- You can now proceed to the final data assembly and analysis using the new", LOCAL_RUN_OUTPUT_FILE, "file.\n")

# =============================================================================
# SCRIPT:         Local Diary Processing with Gemma (Definitive Execution)
# VERSION:        3.5
#
# DESCRIPTION:
# This is the definitive R script for running the local Gemma analysis. It
# assumes the Conda environment has been successfully created and configured.
# It will activate the environment, initialize the model (downloading if
-
  # necessary), and process the diary entries in a fully resumable loop.
  # =============================================================================


# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
# We need to install transformers directly from GitHub as the CRAN version is blocked
if (!require("transformers")) {
  if (!require("devtools")) install.packages("devtools")
  devtools::install_github("r-ai/transformers")
}
pacman::p_load(transformers, dplyr, readr, purrr, stringr, jsonlite, reticulate)

# --- USER CONFIGURATION ---
ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
LOCAL_RUN_OUTPUT_FILE <- "thistlewood_interpretation_GEMMA_RUN.csv"
CONDA_ENV_NAME <- "r-huggingface"
# Provide the explicit path to your conda executable
YOUR_CONDA_PATH <- "C:\\Users\\josho\\miniconda3\\Scripts\\conda.exe"


# =============================================================================
# --- 1. ACTIVATE PYTHON ENVIRONMENT & INITIALIZE MODEL ---
# =============================================================================
cat("--- Activating Python environment '", CONDA_ENV_NAME, "'...\n", sep="")
use_condaenv(CONDA_ENV_NAME, conda = YOUR_CONDA_PATH, required = TRUE)

cat("--- Initializing local Gemma model and tokenizer. This will download the model files (5-10 GB) on the first run. Please be patient...\n")
tokenizer <- AutoTokenizer$from_pretrained("google/gemma-3b-it")
gemma_model <- AutoModelForCausalLM$from_pretrained("google/gemma-2b-it")
cat("--- Gemma model initialized successfully. ---\n")


# =============================================================================
# SCRIPT:         Local Diary Processing with Gemma (Definitive Final Version)
# VERSION:        3.6
#
# DESCRIPTION:
# This is the definitive, self-contained R script for running the local Gemma
# analysis. It handles all package installations (including from GitHub),
# activates the pre-configured Conda environment, initializes the model,
# and processes the diary entries in a fully resumable loop.
# =============================================================================


# --- 0. SETUP: LIBRARIES & CONFIGURATION ---

if (!require("pacman")) install.packages("pacman")

# First, ensure devtools is available for GitHub installation
if (!require("devtools")) install.packages("devtools")

# Now, check for transformers and install from GitHub if missing
if (!require("transformers")) {
  cat("--- 'transformers' package not found. Installing from GitHub... ---\n")
  devtools::install_github("r-ai/transformers")
}

# Load all necessary packages
pacman::p_load(transformers, dplyr, readr, purrr, stringr, jsonlite, reticulate)

# --- USER CONFIGURATION ---
ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
LOCAL_RUN_OUTPUT_FILE <- "thistlewood_interpretation_GEMMA_RUN.csv"
CONDA_ENV_NAME <- "r-huggingface"
YOUR_CONDA_PATH <- "C:\\Users\\josho\\miniconda3\\Scripts\\conda.exe" # Your explicit path


# =============================================================================
# --- 1. ACTIVATE PYTHON ENVIRONMENT & INITIALIZE MODEL ---
# =============================================================================
cat("--- Activating Python environment '", CONDA_ENV_NAME, "'...\n", sep="")
use_condaenv(CONDA_ENV_NAME, conda = YOUR_CONDA_PATH, required = TRUE)

cat("--- Initializing local Gemma model and tokenizer. This will download the model files (5-10 GB) on the first run. Please be patient...\n")
tokenizer <- AutoTokenizer$from_pretrained("google/gemma-2b-it")
gemma_model <- AutoModelForCausalLM$from_pretrained("google/gemma-2b-it")
cat("--- Gemma model initialized successfully. ---\n")


# =============================================================================
# --- 2. DEFINE LOCAL GEMMA FUNCTIONS (COMPLETE) ---
# =============================================================================

#' Calls the local Gemma model using the 'transformers' package.
call_gemma_local_v2 <- function(prompt, model, tokenizer) {
  tryCatch({
    inputs <- tokenizer$encode(prompt, return_tensors = "pt")
    outputs <- model$generate(inputs, max_new_tokens = 1024, do_sample = TRUE, temperature = 0.2)
    response_text <- tokenizer$decode(outputs[0])
    return(response_text)
  }, error = function(e) { return(paste("LOCAL_MODEL_ERROR:", e$message)) })
}

# The robust parser from our previous work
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

build_gemma_prompt <- function(text) {
  return(paste0(
    "<start_of_turn>user\n",
    "You are a data extraction bot. Your ONLY job is to analyze the user's text and return a single, raw JSON object. ",
    "The required keys are: `people`, `geography`, `economy`, `weather`, `punishment`, `slavery`, `sex_and_sexuality`, `family_matters`, and `religion`. ",
    "For each key, provide a brief summary or list of mentions from the text. If a theme is not present, return an empty string. ",
    "Do NOT add any conversational text, explanations, or markdown formatting. Respond ONLY with the JSON object.\n",
    "--- TEXT TO ANALYZE ---\n",
    text,
    "<end_of_turn>\n<start_of_turn>model\n"
  ))
}

process_entry_with_gemma_v2 <- function(entry, model, tokenizer) {
  # Proactively truncate to prevent very long processing times
  MAX_CHARS <- 8000
  if (nchar(entry$full_entry_text) > MAX_CHARS) {
    entry$full_entry_text <- substr(entry$full_entry_text, 1, MAX_CHARS)
  }
  
  prompt <- build_gemma_prompt(entry$full_entry_text)
  raw_response <- call_gemma_local_v2(prompt, model, tokenizer)
  cleaned_response <- stringr::str_remove(raw_response, stringr::fixed(prompt))
  parsed_data <- safely_parse_gemini_json_v3(cleaned_response)
  required_keys <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sex_and_sexuality", "family_matters", "religion")
  
  if (validate_response(parsed_data, required_keys) == "SUCCESS") {
    # Add a suffix to distinguish these results from code-first facts
    ai_results <- parsed_data %>% rename_with(~ paste0(., "_gemma"))
    return(bind_cols(entry %>% select(entry_id), ai_results))
  }
  return(tibble(entry_id = entry$entry_id, error_message = "Local Gemma processing failed."))
}


# =============================================================================
# --- 3. MASTER EXECUTION BLOCK (Resumable) ---
# =============================================================================

# --- Load the full list of entries to process ---
if (!file.exists(ORIGINAL_DATA_FILE)) stop("Original data file not found.")
all_entries <- readRDS(ORIGINAL_DATA_FILE)

# --- Resumable Logic ---
entries_to_process_local <- all_entries
if (file.exists(LOCAL_RUN_OUTPUT_FILE) && file.size(LOCAL_RUN_OUTPUT_FILE) > 0) {
  processed_so_far <- read_csv(LOCAL_RUN_OUTPUT_FILE, col_types = cols(.default = "c"))
  if (nrow(processed_so_far) > 0 && "entry_id" %in% names(processed_so_far)) {
    cat("  -> Found", nrow(processed_so_far), "previously processed entries. Resuming...\n")
    processed_ids <- processed_so_far %>% pull(entry_id)
    entries_to_process_local <- all_entries %>% filter(!entry_id %in% processed_ids)
  }
}

# --- The Main, Resumable Loop ---
if (nrow(entries_to_process_local) > 0) {
  cat("\n--- Starting Local Gemma Processing on", nrow(entries_to_process_local), "remaining entries ---\n")
  
  if (!file.exists(LOCAL_RUN_OUTPUT_FILE)) {
    # Define headers for the output file
    tibble(entry_id = character()) %>% write_csv(LOCAL_RUN_OUTPUT_FILE)
  }
  
  for(i in 1:nrow(entries_to_process_local)) {
    entry_to_process <- entries_to_process_local[i, ]
    cat(paste(" -> Processing entry", i, "of", nrow(entries_to_process_local), ":", entry_to_process$entry_id, "\n"))
    
    result <- process_entry_with_gemma_v2(entry_to_process, gemma_model, tokenizer)
    
    # Save progress immediately
    write_csv(result, LOCAL_RUN_OUTPUT_FILE, append = TRUE)
  }
} else {
  cat("\n--- All entries have already been processed. ---\n")
}

cat("\n--- LOCAL GEMMA PROCESSING COMPLETE. ---\n")
cat("--- You can now proceed to the final data assembly and analysis using the new", LOCAL_RUN_OUTPUT_FILE, "file.\n")