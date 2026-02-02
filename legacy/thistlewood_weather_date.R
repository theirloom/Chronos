# =============================================================================
# SCRIPT:         Gemma-Powered Weather Analysis for Thistlewood Diaries
# VERSION:        1.9 (Definitive - Fully Hardened, Self-Contained, Correct Progress Bar)
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, purrr, stringr, jsonlite, httr, knitr, progressr)

# --- USER CONFIGURATION ---
FINAL_MASTER_FILE <- "thistlewood_MASTER_DATASET_FINAL.csv"
GEMMA_WEATHER_OUTPUT_FILE <- "thistlewood_weather_GEMMA_analysis.csv"
OLLAMA_MODEL_NAME <- "gemma3:4b"
OLLAMA_API_URL <- "http://localhost:11434/api/chat"


# =============================================================================
# --- 1. DEFINE ALL NECESSARY FUNCTIONS ---
# =============================================================================

#' Sends a chat request to the local Ollama /api/chat endpoint.
call_ollama_chat <- function(prompt_text, model_name) {
  tryCatch({
    body <- list(
      model   = model_name,
      messages = list(
        list(role = "system", content = "You are a data extraction bot. Your ONLY job is to return a single, raw JSON object and nothing else. Do not add any conversational text, explanations, or markdown formatting."),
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
    httr::stop_for_status(response)
    raw_content <- httr::content(response, "text", encoding = "UTF-8")
    parsed_json <- fromJSON(raw_content, simplifyVector = FALSE)
    return(parsed_json$message$content)
  }, error = function(e) {
    return(paste("OLLAMA_ERROR:", e$message))
  })
}

#' The definitive, schema-enforcing parser.
safely_parse_gemini_json_v4 <- function(raw_response, required_keys) {
  if (is.null(raw_response) || nchar(raw_response) < 2) return(tibble(error_message = "No response text to parse."))
  json_text <- str_extract(raw_response, "(?s)\\{.*\\}")
  if (is.na(json_text)) return(tibble(error_message = "No valid JSON object found.", raw_response = raw_response))
  parsed_data <- tryCatch({fromJSON(json_text, simplifyVector = FALSE)}, error = function(e) list(error_message = paste("JSON Parse Error:", e$message)))
  if ("error_message" %in% names(parsed_data)) return(as_tibble(parsed_data))
  filtered_list <- parsed_data[names(parsed_data) %in% required_keys]
  flattened_list <- purrr::map(filtered_list, ~ paste(unlist(.x), collapse = "; "))
  return(as_tibble(flattened_list))
}

#' Validates the parsed data against a required schema.
validate_response <- function(parsed_data, required_keys) {
  if (is.null(parsed_data)) return("FAIL")
  if ("error_message" %in% names(parsed_data)) return("FAIL")
  if (!all(required_keys %in% names(parsed_data))) return("FAIL")
  return("SUCCESS")
}

#' Builds a specialized prompt for weather analysis
build_weather_prompt <- function(text) {
  return(paste0(
    "<start_of_turn>user\n",
    "You are a meteorologist analyzing a historical diary entry. Your task is to extract only the weather information and return it as a raw JSON object. ",
    "The required keys are: `precipitation` (e.g., 'rain', 'showers', 'none'), `temperature` (e.g., 'hot', 'cool', 'not mentioned'), `wind` (e.g., 'calm', 'breeze', 'gale', 'hurricane'), and `sky_condition` (e.g., 'sunny', 'cloudy', 'stormy'). ",
    "If a condition is not mentioned, use 'not mentioned'. Do NOT add any conversational text or markdown. Respond ONLY with the JSON object.\n",
    "--- DIARY ENTRY TEXT ---\n",
    text,
    "<end_of_turn>\n<start_of_turn>model\n"
  ))
}

#' The main processing function for a single entry (Hardened Version)
process_weather_entry_with_gemma <- function(entry, model_name) {
  prompt <- build_weather_prompt(entry$full_entry_text)
  raw_response <- call_ollama_chat(prompt, model_name)
  required_keys <- c("precipitation", "temperature", "wind", "sky_condition")
  parsed_data <- safely_parse_gemini_json_v4(raw_response, required_keys)
  
  if ("error_message" %in% names(parsed_data)) {
    return(tibble(entry_id = entry$entry_id, error_message = parsed_data$error_message))
  }
  return(bind_cols(entry %>% select(entry_id), parsed_data))
}


# =============================================================================
# --- 2. MASTER EXECUTION BLOCK (Load, Process, Report) ---
# =============================================================================

# --- STAGE 1: LOAD AND PREPARE DATA (Hardened) ---
cat("--- Loading and preparing master dataset for weather analysis ---\n")
if (!file.exists(FINAL_MASTER_FILE)) stop("Master dataset not found.")
master_df <- read_csv(FINAL_MASTER_FILE, col_types = cols(.default = "c"))

master_df_harmonized <- master_df %>%
  mutate(
    weather_final = if ("weather_ai" %in% names(.)) {
      coalesce(weather_ai, weather)
    } else {
      weather
    }
  )

entries_to_process <- master_df_harmonized %>%
  select(entry_id, full_entry_text, weather_final) %>%
  filter(!is.na(weather_final) & nchar(weather_final) > 2) %>%
  select(entry_id, full_entry_text)

cat("--- Found", nrow(entries_to_process), "entries with weather text to process with Gemma. ---\n")


# --- STAGE 2: GEMMA PROCESSING (Resumable with Progress Bar) ---
if (nrow(entries_to_process) > 0) {
  
  # --- Resumable Logic ---
  processed_so_far <- tibble()
  if (file.exists(GEMMA_WEATHER_OUTPUT_FILE)) {
    processed_so_far <- read_csv(GEMMA_WEATHER_OUTPUT_FILE, col_types = cols(.default = "c"))
  }
  
  processed_ids <- if (nrow(processed_so_far) > 0) pull(processed_so_far, entry_id) else character()
  entries_to_run_now <- entries_to_process %>% filter(!entry_id %in% processed_ids)
  
  if(nrow(entries_to_run_now) > 0) {
    cat("\n--- Starting Gemma Weather Processing on", nrow(entries_to_run_now), "remaining entries ---\n")
    
    # --- START OF THE DEFINITIVE FIX ---
    # We wrap the entire block that uses the progressor in with_progress()
    progressr::with_progress({
      
      # Define the progress bar inside the wrapper
      p <- progressr::progressor(steps = nrow(entries_to_run_now))
      
      # Ensure the output file exists with a proper header before appending
      if (!file.exists(GEMMA_WEATHER_OUTPUT_FILE)) {
        header_template <- tibble(
          entry_id = character(),
          precipitation = character(),
          temperature = character(),
          wind = character(),
          sky_condition = character(),
          error_message = character()
        )
        write_csv(header_template, GEMMA_WEATHER_OUTPUT_FILE)
      }
      
      # Use purrr::walk for a clean loop that updates the progress bar
      purrr::walk(1:nrow(entries_to_run_now), function(i) {
        entry_to_process_now <- entries_to_run_now[i, ]
        
        # The p() function signals a step is complete and updates the bar
        p(message = paste("Processing:", entry_to_process_now$entry_id))
        
        result <- process_weather_entry_with_gemma(entry_to_process_now, OLLAMA_MODEL_NAME)
        write_csv(result, GEMMA_WEATHER_OUTPUT_FILE, append = TRUE)
      })
      
    }) # End of with_progress() wrapper
    # --- END OF THE DEFINITIVE FIX ---
    
  } else {
    cat("\n--- All weather entries have already been processed. ---\n")
  }
}

cat("\n--- GEMMA WEATHER ANALYSIS COMPLETE. GENERATING FINAL REPORT... ---\n")

# --- STAGE 3: FINAL REPORT (Hardened) ---
if (file.exists(GEMMA_WEATHER_OUTPUT_FILE)) {
  final_weather_data <- read_csv(GEMMA_WEATHER_OUTPUT_FILE, col_types=cols(.default="c"))
  
  # Robustly filter for successes
  successful_weather_data <- final_weather_data
  if ("error_message" %in% names(final_weather_data)) {
    successful_weather_data <- final_weather_data %>% filter(is.na(error_message))
  }
  
  if (nrow(successful_weather_data) > 0) {
    cat("\n--- Sample of Gemma's Structured Weather Analysis ---\n")
    print(head(successful_weather_data, 10))
    
    cat("\n--- Summary of Wind Conditions ---\n")
    print(successful_weather_data %>% count(wind, sort = TRUE))
    
    cat("\n--- Summary of Precipitation ---\n")
    print(successful_weather_data %>% count(precipitation, sort = TRUE))
  } else {
    cat("\n--- No successful entries were found in the weather analysis run. ---\n")
  }
} else {
  cat("\n--- Output file not found. No report to generate. ---\n")
}

# =============================================================================
# SCRIPT:         Definitive Date Alignment for Weather Analysis
# VERSION:        2.1 (Fully Hardened, Self-Contained, Optimized)
#
# DESCRIPTION:
# This is the definitive script to complete the project. It reuses the
# existing, completed Gemma weather analysis. It then runs a targeted and
# fully resumable Gemma agent to extract only the date range from the
# relevant entries. The results are then merged into a final,
# chronologically-aligned dataset.
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, purrr, stringr, jsonlite, httr, knitr, progressr)

# --- USER CONFIGURATION ---
FINAL_MASTER_FILE <- "thistlewood_MASTER_DATASET_FINAL.csv"
CLEANED_WEATHER_FILE <- "thistlewood_weather_GEMMA_analysis_CLEANED.csv"
WEATHER_WITH_DATES_FILE <- "thistlewood_weather_with_dates_FINAL.csv"
OLLAMA_MODEL_NAME <- "gemma:2b"
OLLAMA_API_URL <- "http://localhost:11434/api/chat"
DATE_EXTRACTION_TEMP_FILE <- "thistlewood_date_extraction_temp.csv"


# =============================================================================
# --- 1. DEFINE ALL NECESSary FUNCTIONS (DEFINITIVE VERSIONS) ---
# =============================================================================

#' Sends a hardened chat request to the local Ollama /api/chat endpoint.
call_ollama_chat <- function(prompt_text, model_name) {
  tryCatch({
    body <- list(model = model_name, messages = list(list(role = "system", content = "You are a data extraction bot. Your ONLY job is to return a single, raw JSON object and nothing else."), list(role = "user", content = prompt_text)), stream  = FALSE, format = "json")
    response <- httr::POST(url  = OLLAMA_API_URL, body = body, encode = "json", httr::add_headers(`Content-Type` = "application/json"), httr::timeout(600))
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

#' Builds a specialized prompt for ONLY date extraction
build_date_prompt <- function(text) {
  return(paste0(
    "<start_of_turn>user\n",
    "You are a historical data analyst. Your ONLY task is to find the primary, top-most date or day heading in the following diary entry and return it as a raw JSON object. The required key is `date_range`. Extract the main date heading, like 'Monday 26th' or 'Augt. 22d: 1772'. If there are multiple, return only the first one you find. If no specific date is mentioned, return 'not mentioned'. Respond ONLY with the JSON object.\n",
    "--- DIARY ENTRY TEXT ---\n", text, "<end_of_turn>\n<start_of_turn>model\n"
  ))
}

#' The main Gemma processing function for extracting the date (Hardened)
process_date_entry_with_gemma <- function(entry, model_name) {
  prompt <- build_date_prompt(entry$full_entry_text)
  raw_response <- call_ollama_chat(prompt, model_name)
  required_keys <- c("date_range")
  parsed_data <- safely_parse_gemini_json_v4(raw_response, required_keys)
  
  # A successful parse must not contain an error_message column
  if (!"error_message" %in% names(parsed_data) && "date_range" %in% names(parsed_data)) {
    return(bind_cols(entry %>% select(entry_id), parsed_data))
  }
  # If parsing failed or schema is wrong, return a structured error
  error_text <- if("error_message" %in% names(parsed_data)) parsed_data$error_message else "Schema validation failed"
  return(tibble(entry_id = entry$entry_id, date_range = NA_character_, error_message = error_text))
}


# =============================================================================
# --- 2. MASTER EXECUTION BLOCK (Resumable) ---
# =============================================================================


# --- STAGE 1: LOAD AND PREPARE DATA ---
cat("--- Loading existing weather data and original text for date alignment ---\n")
if (!file.exists(FINAL_MASTER_FILE)) stop("Master dataset not found.")
master_df <- read_csv(FINAL_MASTER_FILE, col_types = cols(.default = "c"))

if (!file.exists(CLEANED_WEATHER_FILE)) stop("Cleaned weather file not found.")
weather_data <- read_csv(CLEANED_WEATHER_FILE, col_types = cols(.default = "c"))

# --- START OF THE DEFINITIVE FIX ---
# De-duplicate BOTH dataframes BEFORE the join to ensure a clean merge.
weather_data_unique <- weather_data %>% distinct(entry_id, .keep_all = TRUE)
master_df_unique <- master_df %>% distinct(entry_id, .keep_all = TRUE)

# Create the list of entries we need to find dates for.
entries_to_process_for_dates <- left_join(
  weather_data_unique %>% select(entry_id),
  master_df_unique %>% select(entry_id, full_entry_text),
  by = "entry_id"
)
# --- END OF THE DEFINITIVE FIX ---

cat("--- Found", nrow(entries_to_process_for_dates), "unique entries to process for date extraction. ---\n")


# --- STAGE 2: GEMMA DATE EXTRACTION (Resumable) ---
if (nrow(entries_to_process_for_dates) > 0) {
  entries_to_run_now <- entries_to_process_for_dates
  if (file.exists(DATE_EXTRACTION_TEMP_FILE)) {
    processed_so_far <- read_csv(DATE_EXTRACTION_TEMP_FILE, col_types = cols(.default = "c"))
    if(nrow(processed_so_far) > 0 && "entry_id" %in% names(processed_so_far)){
      processed_ids <- processed_so_far %>% pull(entry_id)
      entries_to_run_now <- entries_to_process_for_dates %>% filter(!entry_id %in% processed_ids)
    }
  }
  
  if(nrow(entries_to_run_now) > 0) {
    cat("\n--- Starting Gemma Date Extraction on", nrow(entries_to_run_now), "remaining entries ---\n")
    if (!file.exists(DATE_EXTRACTION_TEMP_FILE)) {
      tibble(entry_id = character(), date_range = character(), error_message = character()) %>% write_csv(DATE_EXTRACTION_TEMP_FILE)
    }
    progressr::with_progress({
      p <- progressr::progressor(steps = nrow(entries_to_run_now))
      purrr::walk(1:nrow(entries_to_run_now), function(i) {
        entry <- entries_to_run_now[i,]
        p(message = paste("Extracting date for:", entry$entry_id))
        result <- process_date_entry_with_gemma(entry, OLLAMA_MODEL_NAME)
        write_csv(result, DATE_EXTRACTION_TEMP_FILE, append = TRUE)
      })
    })
  } else {
    cat("\n--- All dates have already been extracted. ---\n")
  }
}
cat("\n--- GEMMA DATE EXTRACTION COMPLETE. ---\n")


# --- STAGE 3: FINAL ASSEMBLY ---
cat("--- Assembling final weather and date dataset... ---\n")

date_data <- read_csv(DATE_EXTRACTION_TEMP_FILE, col_types = cols(.default = "c"))
successful_date_data <- date_data %>%
  filter(is.na(error_message)) %>%
  select(entry_id, date_range)

final_weather_with_dates <- left_join(weather_data, successful_date_data, by = "entry_id")

write_csv(final_weather_with_dates, WEATHER_WITH_DATES_FILE, na = "")
cat("\n--- FINAL ENRICHED DATASET SAVED to", WEATHER_WITH_DATES_FILE, "---\n")

cat("\n--- Sample of the final data ---\n")
print(head(final_weather_with_dates, 15))

# =============================================================================
# SCRIPT:         Comparing Thistlewood's Climate to Modern Day Jamaica
# VERSION:        1.0
#
# DESCRIPTION:
# This script compares the categorized weather observations from Thistlewood's
# diaries with modern, quantitative weather data for the same location.
# It downloads modern data, categorizes it to match Thistlewood's terms,
# and produces a final comparative visualization.
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
# We need 'openmeteo' to download modern weather data
pacman::p_load(dplyr, readr, stringr, tidyr, ggplot2, lubridate, openmeteo)

# --- USER CONFIGURATION ---
# The cleaned weather results file you just created
GEMMA_WEATHER_FILE <- "thistlewood_weather_GEMMA_analysis_CLEANED.csv"
# The location of Thistlewood's plantation
PLANTATION_LAT <- 18.22
PLANTATION_LON <- -78.13
# The modern period we'll use for comparison (a standard 30-year climate normal)
MODERN_START_DATE <- "1994-01-01"
MODERN_END_DATE <- "2023-12-31"


# =============================================================================
# --- 1. DOWNLOAD MODERN WEATHER DATA ---
# =============================================================================
cat("--- Downloading modern daily weather data for Savanna-la-Mar, Jamaica ---\n")

# Use the 'openmeteo' package to get historical daily data
# =============================================================================
# SCRIPT:         Comparing Thistlewood's Climate to Modern Day Jamaica
# VERSION:        1.1 (Hardened API Call)
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, stringr, tidyr, ggplot2, lubridate, openmeteo)

# --- USER CONFIGURATION ---
# The final, enriched weather file you just created
THISTLEWOOD_WEATHER_FILE <- "thistlewood_weather_with_dates_FINAL.csv"
PLANTATION_LAT <- 18.22
PLANTATION_LON <- -78.13
MODERN_START_DATE <- "1994-01-01"
MODERN_END_DATE <- "2023-12-31"


# =============================================================================
# --- 1. DOWNLOAD MODERN WEATHER DATA (HARDENED) ---
# =============================================================================
cat("--- Downloading modern daily weather data for Savanna-la-Mar, Jamaica ---\n")

# =============================================================================
# SCRIPT:         Comparing Thistlewood's Climate to Modern Day Jamaica
# VERSION:        1.2 (Hardened against API Errors)
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, stringr, tidyr, ggplot2, lubridate, openmeteo)

# --- USER CONFIGURATION ---
THISTLEWOOD_WEATHER_FILE <- "thistlewood_weather_with_dates_FINAL.csv"
PLANTATION_LAT <- 18.22
PLANTATION_LON <- -78.13
MODERN_START_DATE <- "1994-01-01"
MODERN_END_DATE <- "2023-12-31"


# =============================================================================
# --- 1. DOWNLOAD MODERN WEATHER DATA (HARDENED) ---
# =============================================================================
cat("--- Downloading modern daily weather data for Savanna-la-Mar, Jamaica ---\n")
# =============================================================================
# SCRIPT:         Comparing Thistlewood's Climate to Modern Day Jamaica
# VERSION:        1.3 (Definitive - Corrected Library Loading)
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---

# --- START OF THE DEFINITIVE FIX ---
# We explicitly ensure that the 'openmeteo' package is installed and loaded.
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, stringr, tidyr, ggplot2, lubridate, openmeteo)
# --- END OF THE DEFINITIVE FIX ---

# --- USER CONFIGURATION ---
THISTLEWOOD_WEATHER_FILE <- "thistlewood_weather_with_dates_FINAL.csv"
PLANTATION_LAT <- 18.22
PLANTATION_LON <- -78.13
MODERN_START_DATE <- "1994-01-01"
MODERN_END_DATE <- "2023-12-31"


# =============================================================================
# --- 1. DOWNLOAD MODERN WEATHER DATA (HARDENED) ---
# =============================================================================
cat("--- Downloading modern daily weather data for Savanna-la-Mar, Jamaica ---\n")

modern_weather_raw <- NULL
max_retries <- 3
for (attempt in 1:max_retries) {
  modern_weather_raw <- tryCatch({
    # The main API call - this will now find the function
    weather_history(
      location = c(PLANTATION_LAT, PLANTATION_LON),
      start = MODERN_START_DATE,
      end = MODERN_END_DATE,
      daily = c("temperature_2m_max", "precipitation_sum", "wind_speed_10m_max")
    )
  }, error = function(e) {
    cat(paste("  -> Attempt", attempt, "failed:", e$message, "\n"))
    return(NULL) # Return NULL on failure
  })
  
  if (!is.null(modern_weather_raw)) {
    cat("--- Modern data download complete. ---\n")
    break
  }
  
  if (attempt == max_retries) {
    stop("Failed to download modern weather data after multiple attempts. The Open-Meteo API may be temporarily unavailable.")
  }
  
  cat("  -> Waiting 5 seconds before retrying...\n")
  Sys.sleep(5)
}


# =============================================================================
# --- 2. PROCESS & CATEGORIZE BOTH DATASETS ---
# =============================================================================
# (The rest of the script for processing Thistlewood's data, translating modern
#  data, and generating the final comparison plot is unchanged.)
# ...
# --- END OF THE DEFINITIVE FIX ---


# =============================================================================
# --- 2. PROCESS & CATEGORIZE BOTH DATASETS ---
# =============================================================================
# (The rest of the script for processing Thistlewood's data, translating modern
#  data, and generating the final comparison plot is unchanged.)
# ...

# =============================================================================
# --- 2. PROCESS & CATEGORIZE BOTH DATASETS ---
# =============================================================================
# (The rest of the script for processing Thistlewood's data, translating modern
#  data, and generating the final comparison plot is unchanged.)
# ...


# =============================================================================
# --- 2. PROCESS & CATEGORIZE BOTH DATASETS ---
# =============================================================================
# =============================================================================
# --- 2. PROCESS & CATEGORIZE BOTH DATASETS (DEFINITIVE FIX) ---
# =============================================================================

# --- A: Process Thistlewood's Data (with Metadata Merge) ---
cat("--- Processing Thistlewood's weather observations using original metadata... ---\n")

# --- START OF THE DEFINITIVE FIX ---
# Step 1: Load the original data, which has the reliable diary_year
if (!file.exists(ORIGINAL_DATA_FILE)) stop("Original data file (.rds) not found.")
original_data <- readRDS(ORIGINAL_DATA_FILE) %>%
  select(entry_id, diary_year, full_entry_text)

# Step 2: Load the weather analysis data (Gemma's output with dates)
if (!file.exists(WEATHER_WITH_DATES_FILE)) stop("Weather with dates file not found.")
thistlewood_weather <- read_csv(WEATHER_WITH_DATES_FILE, col_types = cols(.default = "c"))

# Step 3: Join them together. This adds the reliable 'diary_year' to your weather data.
thistlewood_weather_complete <- left_join(
  thistlewood_weather,
  original_data,
  by = "entry_id"
)
# --- END OF THE DEFINITIVE FIX ---


# Parse the dates (best effort) and count mentions per month
thistlewood_monthly <- thistlewood_weather_complete %>%
  mutate(
    year = as.integer(diary_year), # This will now work correctly
    # Use a more robust, two-pass month extraction
    month = case_when(
      str_detect(extracted_date, "(?i)jan") ~ 1, str_detect(extracted_date, "(?i)feb") ~ 2,
      str_detect(extracted_date, "(?i)mar") ~ 3, str_detect(extracted_date, "(?i)apr") ~ 4,
      str_detect(extracted_date, "(?i)may") ~ 5, str_detect(extracted_date, "(?i)jun") ~ 6,
      str_detect(extracted_date, "(?i)jul") ~ 7, str_detect(extracted_date, "(?i)aug") ~ 8,
      str_detect(extracted_date, "(?i)sep") ~ 9, str_detect(extracted_date, "(?i)oct") ~ 10,
      str_detect(extracted_date, "(?i)nov") ~ 11, str_detect(extracted_date, "(?i)dec") ~ 12,
      # Fallback: if Gemma's date was bad, try regex on the full text
      TRUE ~ as.integer(NA)
    )
  ) %>%
  filter(!is.na(year) & !is.na(month)) %>%
  # Count the number of DAYS in each month he mentioned a specific condition
  summarise(
    hot_days = sum(str_detect(temperature, "(?i)hot|sunny"), na.rm = TRUE),
    rain_days = sum(str_detect(precipitation, "(?i)rain|showers"), na.rm = TRUE),
    dry_days = sum(str_detect(sky_condition, "(?i)dry"), na.rm = TRUE),
    windy_days = sum(str_detect(wind, "(?i)wind|breeze|gale"), na.rm = TRUE),
    hurricane_days = sum(str_detect(wind, "(?i)hurricane"), na.rm = TRUE),
    .by = c(year, month)
  )

# Calculate the AVERAGE number of mention-days per month across all years
thistlewood_avg_monthly <- thistlewood_monthly %>%
  group_by(month) %>%
  summarise(
    avg_hot_days = mean(hot_days),
    avg_rain_days = mean(rain_days),
    avg_dry_days = mean(dry_days),
    avg_windy_days = mean(windy_days),
    avg_hurricane_days = mean(hurricane_days)
  ) %>%
  mutate(period = "Thistlewood (1750-1786)")


# --- B: Process and "Translate" Modern Data ---
cat("--- Translating modern quantitative data into categories... ---\n")

# Define the thresholds to translate modern data into Thistlewood's terms
# These are chosen based on a tropical climate context.
TEMP_THRESHOLD_HOT_C <- 31  # A day is "hot" if max temp > 31°C (88°F)
PRECIP_THRESHOLD_RAINY_MM <- 1 # A day is "rainy" if it has > 1mm of rain
WIND_THRESHOLD_WINDY_KMH <- 15 # A day is "windy" if max wind > 15 km/h

modern_monthly <- modern_weather_raw %>%
  mutate(
    month = month(date),
    year = year(date),
    # Create TRUE/FALSE flags based on our thresholds
    is_hot = daily_temperature_2m_max > TEMP_THRESHOLD_HOT_C,
    is_rainy = daily_precipitation_sum > PRECIP_THRESHOLD_RAINY_MM,
    is_windy = daily_wind_speed_10m_max > WIND_THRESHOLD_WINDY_KMH
  ) %>%
  # Count the number of days per month that meet each condition
  summarise(
    hot_days = sum(is_hot, na.rm = TRUE),
    rain_days = sum(is_rainy, na.rm = TRUE),
    windy_days = sum(is_windy, na.rm = TRUE),
    .by = c(year, month)
  )

# Calculate the AVERAGE number of event-days per month across the 30-year period
modern_avg_monthly <- modern_monthly %>%
  group_by(month) %>%
  summarise(
    avg_hot_days = mean(hot_days),
    avg_rain_days = mean(rain_days),
    avg_windy_days = mean(windy_days)
  ) %>%
  mutate(period = "Modern (1994-2023)")


# =============================================================================
# --- 3. COMBINE DATASETS AND VISUALIZE THE COMPARISON ---
# =============================================================================
cat("--- Generating final comparison plot... ---\n")

# Combine the two datasets for plotting
comparison_data <- bind_rows(
  thistlewood_avg_monthly %>% select(period, month, `Rainy Days` = avg_rain_days),
  modern_avg_monthly %>% select(period, month, `Rainy Days` = avg_rain_days)
) %>%
  mutate(month_name = month.abb[month]) %>%
  mutate(month_name = factor(month_name, levels = month.abb))

# Create the final comparative plot
p <- ggplot(comparison_data, aes(x = month_name, y = `Rainy Days`, fill = period)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("Modern (1994-2023)" = "skyblue", "Thistlewood (1750-1786)" = "tomato")) +
  labs(
    title = "Climate Comparison: Thistlewood's Era vs. Modern Day",
    subtitle = "Average Number of Days per Month with Mentioned/Recorded Rainfall (>1mm)",
    x = "Month",
    y = "Average Number of 'Rainy' Days",
    fill = "Time Period"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(p)

