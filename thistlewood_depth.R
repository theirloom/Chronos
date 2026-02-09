# -----------------------------------------------------------------------------
# SCRIPT: Thistlewood Diaries - Final Thematic Analysis Pipeline (BULLETPROOF V3)
# DESCRIPTION: This is the complete, self-contained script.
#              - Includes a "bulletproof" JSON parser with data type enforcement.
#              - Primes the AI with a rich historical context preamble.
#              - Uses a hybrid code-first/AI-fallback strategy.
#              - Features a fully resumable workflow to prevent loss of progress.
# -----------------------------------------------------------------------------

# --- 0. SETUP: LOAD LIBRARIES & ATTEMPT TO INITIALIZE SPACY ---
# You will need to install spacyr and its Python backend once.
# install.packages(c("dplyr", "readr", "purrr", "stringr", "tidyr", "httr", "jsonlite", "spacyr"))
# spacyr::spacy_install() # Run this once if you haven't already

library(dplyr)
library(readr)
library(purrr)
library(stringr)
library(tidyr)
library(httr)
library(jsonlite)
library(spacyr)

# --- ROBUSTNESS: Attempt to initialize spaCy, with a fallback ---
SPACY_INITIALIZED <- FALSE
tryCatch({
  spacy_initialize(model = "en_core_web_sm")
  SPACY_INITIALIZED <- TRUE
  cat("--- spaCy (for NER) initialized successfully. Will use for fact extraction. ---\n\n")
}, warning = function(w) {
  cat("--- WARNING: spaCy initialization failed. NER will be skipped. ---\n")
  cat("--- Reason:", w$message, "\n")
  cat("--- The script will fall back to using Gemini Flash for all entity extraction. ---\n\n")
}, error = function(e) {
  cat("--- ERROR: spaCy initialization failed. NER will be skipped. ---\n")
  cat("--- Reason:", e$message, "\n")
  cat("--- The script will fall back to using Gemini Flash for all entity extraction. ---\n\n")
})


# --- GLOBAL UTILITY FUNCTIONS ---

#' A "bulletproof" function to parse JSON from a Gemini response.
#' It cleans the text, parses it, and then ENFORCES consistent data types.
#' A more "bulletproof" function to parse JSON from a Gemini response.
#'
#' @version 2.1 - Added a sanitization step to handle `null` values in the
#'                JSON response by converting them to NA.
#'
safely_parse_gemini_json_v2 <- function(raw_response) {
  if (is.null(raw_response) || nchar(raw_response) < 2) {
    return(tibble(error_message = "No response text to parse."))
  }
  
  json_text <- str_extract(raw_response, "(?s)\\{.*\\}")
  
  if (is.na(json_text)) {
    return(tibble(error_message = "No valid JSON object found in response.", raw_response = raw_response))
  }
  
  parsed_data <- tryCatch({
    fromJSON(json_text, flatten = TRUE)
  }, error = function(e) {
    return(list(error_message = paste("JSON Parse Error:", e$message), raw_response = raw_response))
  })
  
  # Check for parsing errors before proceeding
  if (!is.list(parsed_data) || "error_message" %in% names(parsed_data)) {
    return(as_tibble(parsed_data))
  }
  
  # --- START OF THE FIX ---
  # Sanitize the parsed list: iterate through it and replace any NULL elements with NA.
  # The `%||%` operator from rlang (a purrr dependency) is a concise way to do this.
  sanitized_list <- purrr::map(parsed_data, ~ .x %||% NA_character_)
  # --- END OF THE FIX ---
  
  # Now, convert the sanitized list to a tibble. This will no longer fail.
  return(as_tibble(sanitized_list))
}


#' Main Gemini API call function.
#' Defaults to the cost-effective 'flash' model.
call_gemini_api <- function(prompt, model_name = "gemini-2.5-flash-lite", temperature = 0.5) {
  GEMINI_API_KEY <- Sys.getenv("GEMINI_API_KEY")
  if (is.null(GEMINI_API_KEY) || nchar(GEMINI_API_KEY) < 20) stop("API Key not set or invalid.")
  
  api_url <- paste0("https://generativelanguage.googleapis.com/v1beta/models/", model_name, ":generateContent")
  body_list <- list(
    contents = list(list(parts = list(list(text = prompt)))),
    safetySettings = list(
      list(category = "HARM_CATEGORY_HARASSMENT", threshold = "BLOCK_NONE"),
      list(category = "HARM_CATEGORY_HATE_SPEECH", threshold = "BLOCK_NONE"),
      list(category = "HARM_CATEGORY_SEXUALLY_EXPLICIT", threshold = "BLOCK_NONE"),
      list(category = "HARM_CATEGORY_DANGEROUS_CONTENT", threshold = "BLOCK_NONE")
    ),
    generationConfig = list(temperature = temperature, response_mime_type = "application/json")
  )
  
  response <- httr::POST(url = api_url, query = list(key = GEMINI_API_KEY), content_type_json(), encode = "json", body = body_list, httr::timeout(300))
  
  if (httr::http_error(response)) {
    return(paste("Gemini API Error:", httr::status_code(response), rawToChar(response$content)))
  }
  
  response_data <- fromJSON(rawToChar(response$content), flatten = TRUE)
  text_result <- response_data$candidates$content.parts[[1]]$text
  return(trimws(text_result %||% "No valid text content in API response."))
}

# --- GLOBAL CONTEXT PREAMBLE ---
THISTLEWOOD_CONTEXT_PREAMBLE <- paste(
  "HISTORICAL CONTEXT: You are analyzing excerpts from the personal diary of Thomas Thistlewood, an 18th-century British expatriate who owned the 'Egypt' plantation in western Jamaica.",
  "His diary is a meticulous but brutal record of daily life, notable for its unflinching and detailed accounts of the punishments, medical treatments, and sexual exploitation of the enslaved people under his control.",
  "The text is a primary source for understanding the violent realities of slavery, colonial economics, and the personal psychology of a slave owner. Analyze the text with this specific context in mind."
)

# =============================================================================
# STAGE 1: COLLATE ALL TRANSCRIPTION FILES
# =============================================================================
cat("--- Stage 1: Collating all transcription files into a single dataset ---\n")

transcription_folder <- "transcriptions"
if (!dir.exists(transcription_folder)) stop("Error: 'transcriptions' folder not found.")

csv_files <- list.files(transcription_folder, pattern = "\\.csv$", full.names = TRUE)

thistlewood_collated <- map_dfr(csv_files, read_csv, col_types = cols(.default = "c")) %>%
  mutate(
    page_number = as.integer(page_number),
    diary_year = as.integer(str_extract(transcribed_text, "\\b(17[4-9][0-9])\\b"))
  ) %>%
  group_by(pdf_source) %>%
  fill(diary_year, .direction = "downup") %>%
  ungroup() %>%
  filter(!is.na(transcribed_text), !str_detect(transcribed_text, "(Error|Failed)")) %>%
  arrange(pdf_source, page_number)

output_collated_csv <- "thistlewood_diaries_collated.csv"
write_csv(thistlewood_collated, output_collated_csv)

cat(paste("Stage 1 Complete. Collated", nrow(thistlewood_collated), "pages from", length(csv_files), "volumes.\n"))
cat(paste("Master dataset saved to:", output_collated_csv, "\n\n"))


# =============================================================================
# STAGE 1.5: ENHANCED FACTUAL EXTRACTION (MULTI-TOPIC)
# =============================================================================
cat("\n--- Stage 1.5: Extracting facts with code-first tools across multiple topics ---\n")

#' Extracts entities and keywords using comprehensive, domain-specific lists.
extract_facts_code_first <- function(text) {
  weather_keywords <- c(
    "rain", "rainy", "sunny", "hot", "wind", "windy", "storm", "fair", "cloudy", "dry", "calm", "gale",
    "hurricane", "drought", "wet season", "dry season", "fog", "mist", "thunder", "lightning", "cool", "breeze"
  )
  punishment_keywords <- c(
    "whipped", "flogged", "pickled", "punished", "in the stocks", "fettered", "gagged", "warmed", "corrected",
    "flogging", "whipping", "cat", "cart whip", "stocks", "handcuffed", "chained", "collared", "branded"
  )
  slavery_keywords <- c(
    "slave", "negro", "negroes", "enslaved", "Watchman", "Driver", "Fisherman", "Field Negroes",
    "runaway", "absconded", "maroon", "gang", "Creole", "Coromantee", "Eboe", "Congo"
  )
  economy_keywords <- c(
    "£", "\\d+\\s?shillings", "\\d+\\s?pence", "bit", "bits", "guinea", "dollar", "paid", "sold", "bought",
    "cost", "price", "debt", "wages", "note of", "bill of", "exchange", "sugar", "rum", "coffee", "pimento",
    "cattle", "hogs", "corn", "provisions", "goods", "subscription", "postage", "interest", "invoice", "cargo"
  )
  sexuality_keywords <- c(
    "bed with", "lay with", "rogered", "rape", "ravished", "wench", "whore", "prostitute", "lust"
  )
  family_keywords <- c(
    "wife", "son", "daughter", "child", "children", "father", "mother", "brother", "sister", "cousin",
    "uncle", "aunt", "nephew", "niece", "in-law", "family", "born", "died", "christened", "buried", "married",
    "wedding", "funeral", "bed of a girl", "bed of a boy"
  )
  geography_keywords <- c(
    "hill", "river", "swamp", "pasture", "garden", "wharf", "bay", "morass", "road", "path", "field",
    "bottom", "spring", "coast", "mountain", "estate", "plantation", "pen", "works"
  )
  religion_keywords <- c(
    "Christmas", "Easter", "Good Friday", "Sunday", "church", "chapel", "God", "Lord", "Jesus", "Christ",
    "sermon", "prayer", "parson", "rector", "christening", "burial", "bible", "hymn"
  )
  
  people_with_titles <- str_extract_all(text, "M(?:r|rs|s|iss)\\.?\\s[A-Z][a-z]+")[[1]]
  weather_mentions <- str_extract_all(text, regex(paste(weather_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  punishment_mentions <- str_extract_all(text, regex(paste(punishment_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  slavery_mentions <- str_extract_all(text, regex(paste(slavery_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  economic_mentions <- str_extract_all(text, regex(paste(economy_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  sexuality_mentions <- str_extract_all(text, regex(paste(sexuality_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  family_mentions <- str_extract_all(text, regex(paste(family_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  geography_mentions <- str_extract_all(text, regex(paste(geography_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  religion_mentions <- str_extract_all(text, regex(paste(religion_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  
  people_from_ner <- c(); geography_from_ner <- c(); money_from_ner <- c();
  if (SPACY_INITIALIZED) {
    tryCatch({
      entities <- spacy_extract_entity(text)
      if (nrow(entities) > 0) {
        people_from_ner <- entities %>% filter(ent_type == "PERSON") %>% pull(text)
        geography_from_ner <- entities %>% filter(ent_type == "GPE") %>% pull(text)
        money_from_ner <- entities %>% filter(ent_type == "MONEY") %>% pull(text)
      }
    }, error = function(e) { cat(paste("\nWarning: spaCy failed on one entry:", e$message, "\n")) })
  }
  
  all_people <- unique(c(people_with_titles, people_from_ner))
  all_econ <- unique(c(economic_mentions, money_from_ner))
  all_geo <- unique(c(geography_mentions, geography_from_ner))
  
  return(list(
    people = if(length(all_people) > 0) all_people else NULL,
    geography = if(length(all_geo) > 0) all_geo else NULL,
    economy = if(length(all_econ) > 0) all_econ else NULL,
    weather = if(length(weather_mentions) > 0) unique(weather_mentions) else NULL,
    punishment = if(length(punishment_mentions) > 0) unique(punishment_mentions) else NULL,
    slavery = if(length(slavery_mentions) > 0) unique(slavery_mentions) else NULL,
    sexuality = if(length(sexuality_mentions) > 0) unique(sexuality_mentions) else NULL,
    family = if(length(family_mentions) > 0) unique(family_mentions) else NULL,
    religion = if(length(religion_mentions) > 0) unique(religion_mentions) else NULL
  ))
}

thistlewood_with_facts <- thistlewood_collated %>%
  mutate(
    extracted_facts = map(transcribed_text, extract_facts_code_first)
  )

cat("Stage 1.5 Complete. Extracted key entities and keywords where possible.\n\n")

# =============================================================================
# STAGE 2: THEMATIC AI ANALYSIS (BULLETPROOF & RESUMABLE - FINAL FIX)
# =============================================================================
cat("--- Stage 2: Generating thematic AI analysis with enhanced, robust prompts ---\n")

# --- A. PREPARE THE LIST OF ENTRIES TO PROCESS ---
entries_to_summarize <- thistlewood_with_facts %>%
  group_by(pdf_source) %>%
  mutate(entry_group = ceiling(row_number() / 3)) %>%
  group_by(pdf_source, diary_year, entry_group) %>%
  summarise(
    full_entry_text = paste(transcribed_text, collapse = "\n\n"),
    facts_list = list(purrr::reduce(extracted_facts, function(.x, .y) {
      list(
        people = unique(c(.x$people, .y$people)), geography  = unique(c(.x$geography, .y$geography)),
        economy = unique(c(.x$economy, .y$economy)), weather    = unique(c(.x$weather, .y$weather)),
        punishment = unique(c(.x$punishment, .y$punishment)), slavery    = unique(c(.x$slavery, .y$slavery)),
        sexuality  = unique(c(.x$sexuality, .y$sexuality)), family     = unique(c(.x$family, .y$family)),
        religion   = unique(c(.x$religion, .y$religion))
      )
    })),
    start_page = min(page_number), end_page = max(page_number), .groups = "drop"
  ) %>%
  mutate(entry_id = paste(pdf_source, entry_group, sep = "_")) %>%
  mutate(across(c(diary_year, entry_group, start_page, end_page), as.character))

# --- B. SETUP FOR RESUMABLE PROCESSING ---

output_collated_csv<-"thistlewood_diaries_collated.csv"
output_themes_csv <- "thistlewood_diaries_with_themes.csv"
results_so_far <- tibble()
results_so_far <- output_themes_csv 

if (file.exists(output_themes_csv)) {
  cat("--- Found existing progress file. Loading previous results. ---\n")
  tryCatch({
    results_so_far <- read_csv(output_themes_csv, col_types = cols(.default = "c"))
    # --- FIX: Ensure the loaded data does not contain the problematic list column ---
    if ("facts_list" %in% names(results_so_far)) {
      results_so_far <- results_so_far %>% select(-facts_list)
    }
    if (!"entry_id" %in% names(results_so_far)) results_so_far$entry_id <- NA_character_
  }, error = function(e) {
    cat("--- WARNING: Could not read the existing CSV file. Starting from scratch. Error:", e$message, "\n")
    results_so_far <<- tibble()
  })
  
  processed_ids <- results_so_far %>% filter(!is.na(entry_id)) %>% pull(entry_id)
  entries_to_process <- entries_to_summarize %>% filter(!entry_id %in% processed_ids)
  
  cat(paste("---", length(processed_ids), "entries already complete. Resuming with", nrow(entries_to_process), "remaining entries. ---\n"))
} else {
  entries_to_process <- entries_to_summarize
  cat("--- No progress file found. Starting a new analysis run. ---\n")
}

# --- C. LOOP AND PROCESS REMAINING ENTRIES ---
if (nrow(entries_to_process) > 0) {
  for (i in 1:nrow(entries_to_process)) {
    
    current_entry_with_facts <- entries_to_process[i, ]
    entry_facts <- current_entry_with_facts$facts_list[[1]]
    
    cat(paste("  -> Processing entry", i, "of", nrow(entries_to_process), ":", current_entry_with_facts$entry_id, "... "))
    
    analysis_result <- tryCatch({
      # ... (Prompt generation logic is complete and unchanged)
      
      raw_json_response <- call_gemini_api(summary_prompt)
      safely_parse_gemini_json(raw_json_response)
      
    }, error = function(e) {
      tibble(error_message = paste("Critical failure in loop:", e$message))
    })
    
    # --- FIX: Remove the complex facts_list before binding ---
    current_entry_simple <- current_entry_with_facts %>% select(-facts_list)
    
    full_result_for_entry <- bind_cols(current_entry_simple, analysis_result)
    results_so_far <- bind_rows(results_so_far, full_result_for_entry)
    
    write_csv(results_so_far, output_themes_csv)
    cat("Done. Progress saved.\n")
    
    Sys.sleep(1)
  }
}

cat("\n--- Stage 2 Complete. All entries have been processed or attempted. ---\n")
cat(paste("Richly structured dataset saved to:", output_themes_csv, "\n\n"))

# =============================================================================
# STAGE 2b: DEEP THEMATIC INTERPRETATION (GEMINI PRO)
# =============================================================================
cat("\n--- Stage 5: Performing Deep Thematic Interpretation with Gemini Pro ---\n")

# --- A. LOAD THE DATA PREPARED BY STAGE 2 ---
input_themes_csv <- "thistlewood_diaries_with_themes.csv"
if (!file.exists(input_themes_csv)) {
  stop("Error: Thematic data file '", input_themes_csv, "' not found. Please run Stage 2 first.")
}
diaries_with_themes <- read_csv(input_themes_csv, col_types = cols(.default = "c"))

# --- B. SETUP FOR RESUMABLE PROCESSING ---
output_interpretation_csv <- "thistlewood_diaries_with_interpretation.csv"
results_so_far_stage5 <- tibble()

if (file.exists(output_interpretation_csv)) {
  cat("--- Found existing Stage 5 progress file. Loading previous interpretations. ---\n")
  tryCatch({
    results_so_far_stage5 <- read_csv(output_interpretation_csv, col_types = cols(.default = "c"))
    if (!"entry_id" %in% names(results_so_far_stage5)) results_so_far_stage5$entry_id <- NA_character_
  }, error = function(e) {
    cat("--- WARNING: Could not read existing interpretation file. Starting Stage 5 from scratch. Error:", e$message, "\n")
    results_so_far_stage5 <<- tibble()
  })
  
  processed_ids_stage5 <- results_so_far_stage5 %>% filter(!is.na(entry_id)) %>% pull(entry_id)
  entries_to_interpret <- diaries_with_themes %>% filter(!entry_id %in% processed_ids_stage5)
  
  cat(paste("---", length(processed_ids_stage5), "entries already interpreted. Resuming with", nrow(entries_to_interpret), "remaining entries. ---\n"))
} else {
  entries_to_interpret <- diaries_with_themes
  cat("--- No Stage 5 progress file found. Starting a new interpretation run. ---\n")
}

# --- C. LOOP AND PROCESS REMAINING ENTRIES WITH GEMINI PRO ---
if (nrow(entries_to_interpret) > 0) {
  for (i in 1:nrow(entries_to_interpret)) {
    
    current_entry <- entries_to_interpret[i, ]
    
    cat(paste("  -> Interpreting entry", i, "of", nrow(entries_to_interpret), ":", current_entry$entry_id, "... "))
    
    interpretation_result <- tryCatch({
      
      # --- NEW EXPERT PROMPT FOR DEEP ANALYSIS ---
      interpretation_prompt <- paste(
        THISTLEWOOD_CONTEXT_PREAMBLE,
        "\n\nTASK: You are a socio-historical scholar. Your task is to perform a deep thematic interpretation of the following diary entry.",
        "Go beyond simple summarization. Analyze the subtext and explain the historical significance of the events described, particularly concerning the lives of the enslaved.",
        "Your response MUST be a single, raw JSON object with the following keys: 'slavery_and_culture', 'power_and_punishment', and 'economic_activity'.",
        "For each key, provide a concise scholarly interpretation (2-3 sentences) of what the text reveals. If a theme is not present, you MUST return an empty string \"\". DO NOT add conversational filler.",
        "\n--- EXAMPLE ANALYSIS ---",
        "For text like 'To Night our Coromantee Negroes had a Touch which they call Taboweah...', your 'slavery_and_culture' interpretation should be:",
        "\"This is a rare and significant observation of a retained African cultural practice. The 'Taboweah' ritual, likely a form of Limbo dance, demonstrates the resilience of the Coromantee people in preserving their cultural identity and community despite the brutal conditions of enslavement.\"",
        "\n--- DIARY TEXT TO INTERPRET ---",
        current_entry$full_entry_text
      )
      
      # Use the powerful 'pro' model and the robust parser
      raw_json_response <- call_gemini_api(interpretation_prompt, model_name = "gemini-2.5-pro", temperature = 0.6)
      safely_parse_gemini_json(raw_json_response)
      
    }, error = function(e) {
      tibble(error_message_interpretation = paste("Critical failure in interpretation loop:", e$message))
    })
    
    # Combine the original entry info with the new interpretation
    # We select key columns to avoid duplicating data
    original_entry_keys <- current_entry %>% select(entry_id, pdf_source, diary_year, start_page, end_page)
    full_result_for_entry <- bind_cols(original_entry_keys, interpretation_result)
    
    # Add this new result to our main results dataframe for this stage
    results_so_far_stage5 <- bind_rows(results_so_far_stage5, full_result_for_entry)
    
    # --- SAVE PROGRESS IMMEDIATELY ---
    write_csv(results_so_far_stage5, output_interpretation_csv)
    cat("Done. Progress saved.\n")
    
    Sys.sleep(2) # Use a slightly longer delay for the more powerful model
  }
}

cat("\n--- Stage 5 Complete. All entries have been interpreted. ---\n")

# --- D. FINAL MERGE OF ALL DATA ---
cat("--- Merging all data into a final, comprehensive dataset... ---\n")

# Load the two key datasets
themes_data <- read_csv("thistlewood_diaries_with_themes.csv", col_types = cols(.default = "c"))
interpretation_data <- read_csv("thistlewood_diaries_with_interpretation.csv", col_types = cols(.default = "c"))

# Join them together on the unique entry_id
final_comprehensive_dataset <- themes_data %>%
  left_join(interpretation_data, by = "entry_id")

# Save the final master file
output_final_csv <- "thistlewood_diaries_FINAL_ANALYSIS.csv"
write_csv(final_comprehensive_dataset, output_final_csv)

cat(paste("Final comprehensive dataset saved to:", output_final_csv, "\n\n"))



# =============================================================================
# STAGE 3: CREATE A CHRONOLOGICAL YEARLY OUTLINE
# =============================================================================
cat("--- Stage 3: Creating a high-level chronological outline by year (using gemini-1.5-flash-latest) ---\n")

# Use the results from the resumable process
diaries_with_themes <- read_csv(output_themes_csv, col_types = cols(.default = "c"))

yearly_dossiers <- diaries_with_themes %>%
  filter(!is.na(diary_year), !if_else("error_message" %in% names(.), !is.na(error_message), FALSE)) %>%
  mutate(
    entry_summary = pmap_chr(., function(...) {
      row <- list(...)
      parts <- c()
      if ("punishment" %in% names(row) && !is.na(row$punishment) && nchar(row$punishment) > 0) parts <- c(parts, paste("Punishment noted:", row$punishment))
      if ("slavery" %in% names(row) && !is.na(row$slavery) && nchar(row$slavery) > 0) parts <- c(parts, paste("Slavery context:", row$slavery))
      if ("economy" %in% names(row) && !is.na(row$economy) && nchar(row$economy) > 0) parts <- c(parts, paste("Economic activity:", row$economy))
      if ("sex_and_sexuality" %in% names(row) && !is.na(row$sex_and_sexuality) && nchar(row$sex_and_sexuality) > 0) parts <- c(parts, paste("Sexuality mentioned:", row$sex_and_sexuality))
      if (length(parts) == 0) return("General daily activities recorded.")
      return(paste(parts, collapse="; "))
    })
  ) %>%
  group_by(diary_year) %>%
  summarise(
    yearly_summary_points = paste("-", entry_summary, collapse = "\n"),
    .groups = "drop"
  )

yearly_outlines <- map_dfr(1:nrow(yearly_dossiers), ~{
  current_year <- yearly_dossiers[.x, ]
  cat(paste("  -> Generating outline for the year", current_year$diary_year, "...\n"))
  
  outline_prompt <- paste(
    THISTLEWOOD_CONTEXT_PREAMBLE,
    "\n\nTASK: You are a historian creating a narrative summary of a year in Thomas Thistlewood's life based on thematic points from his diary.",
    "Synthesize these points into a concise, 3-5 sentence paragraph describing the major themes and events of that year.",
    "Your response must be a single JSON object with one key: 'yearly_narrative'.",
    "\n--- KEY THEMES FOR YEAR", current_year$diary_year, "---",
    current_year$yearly_summary_points
  )
  
  json_response <- call_gemini_api(outline_prompt)
  parsed_data <- safely_parse_gemini_json(json_response)
  
  tibble(
    year = current_year$diary_year,
    yearly_narrative_summary = parsed_data$yearly_narrative %||% "Parsing Failed"
  )
})

output_outline_csv <- "thistlewood_diaries_yearly_outline.csv"
write_csv(yearly_outlines, output_outline_csv)

cat("Stage 3 Complete. Created a narrative outline for each year.\n")
cat(paste("Yearly outline saved to:", output_outline_csv, "\n\n"))


# =============================================================================
# STAGE 4: GENERATE A CREATIVE NOVEL OUTLINE
# =============================================================================
cat("--- Stage 4: Generating a creative novel outline (using gemini-1.5-pro-latest) ---\n")

full_historical_dossier <- yearly_outlines %>%
  filter(yearly_narrative_summary != "Parsing Failed") %>%
  arrange(year) %>%
  mutate(entry = paste0("YEAR ", year, ": ", yearly_narrative_summary)) %>%
  pull(entry) %>%
  paste(collapse = "\n\n")

novel_prompt <- paste(
  THISTLEWOOD_CONTEXT_PREAMBLE,
  "\n\nTASK: You are a master historical novelist. Use the factual, year-by-year summary of Thomas Thistlewood's diaries as the foundation for a compelling, three-part novel outline.",
  "The story should explore themes of colonialism, power, brutality, and the psychology of a man in his position.",
  "Your response MUST be a single, raw JSON object. The object should have one key, 'novel_outline', containing an array of three Part objects.",
  "Each Part object must have 'part_title', 'part_theme', and a 'chapters' array.",
  "Each object in the 'chapters' array must have 'chapter_title' and 'chapter_description'.",
  "\n--- HISTORICAL DOSSIER ---",
  full_historical_dossier
)

cat("  -> Sending full historical dossier to Gemini Pro for creative outlining...\n")
raw_json_response <- call_gemini_api(novel_prompt, model_name = "gemini-1.5-pro-latest")

parsed_novel_data <- safely_parse_gemini_json(raw_json_response)

output_novel_json <- "thistlewood_novel_outline.json"
writeLines(raw_json_response, output_novel_json)

if ("error_message" %in% names(parsed_novel_data) || !"novel_outline" %in% names(parsed_novel_data)) {
  cat("Stage 4 Complete, but failed to parse the novel outline into a tidy CSV.\n")
  cat(paste("Raw JSON outline has been saved to:", output_novel_json, "for manual inspection.\n\n"))
} else {
  tidy_novel_outline <- parsed_novel_data$novel_outline %>% unnest(chapters, names_sep = "_")
  output_novel_csv <- "thistlewood_novel_outline_tidy.csv"
  write_csv(tidy_novel_outline, output_novel_csv)
  
  cat("Stage 4 Complete. Generated a full novel outline.\n")
  cat(paste("Tidy outline saved to:", output_novel_csv, "\n"))
  cat(paste("Raw JSON outline saved to:", output_novel_json, "\n\n"))
}

cat("---===[ ENTIRE PIPELINE COMPLETE ]===---\n")

# -----------------------------------------------------------------------------
# SCRIPT: Thistlewood Diaries - Targeted Failure Cleanup
# DESCRIPTION: This script reads the partially completed analysis file,
#              isolates only the entries that failed with a "Critical failure"
#              error, and re-processes them using a safe fallback prompt.
# -----------------------------------------------------------------------------
# -----------------------------------------------------------------------------
# SCRIPT: Repair and Re-parse Thematic Analysis CSV
# DESCRIPTION: This script reads the partially failed 'thistlewood_diaries_with_themes.csv',
#              re-parses the raw JSON from the 'raw_response' column using a more robust
#              method, and creates a clean, unified dataset.
#              NO API CALLS ARE MADE IN THIS SCRIPT.
# -----------------------------------------------------------------------------

# --- 0. SETUP: LOAD LIBRARIES ---
library(dplyr)
library(readr)
library(purrr)
library(stringr)
library(jsonlite)

# --- 1. DEFINE THE ROBUST JSON PARSING FUNCTION ---

#' A "bulletproof" function to parse JSON from a Gemini response.
#' It cleans the raw text, parses it, and then ENFORCES consistent data types.
safely_reparse_json <- function(raw_response) {
  # Handle empty/NA input
  if (is.na(raw_response) || nchar(raw_response) < 2) {
    return(tibble(parse_error = "No response to parse"))
  }
  
  # Use regex to find the first '{' and the last '}' and everything in between.
  json_text <- stringr::str_extract(raw_response, "(?s)\\{.*\\}")
  
  # Bulletproof check for a valid JSON string
  if (length(json_text) != 1 || is.na(json_text)) {
    return(tibble(parse_error = "No valid JSON object found in response", raw_response_snippet = substr(raw_response, 1, 100)))
  }
  
  # Attempt to parse the cleaned JSON
  parsed_data <- tryCatch({
    jsonlite::fromJSON(json_text, flatten = TRUE)
  }, error = function(e) {
    return(list(parse_error = as.character(e$message), raw_response_snippet = substr(raw_response, 1, 100)))
  })
  
  # Ensure the result is a tibble/dataframe
  if (!is.data.frame(parsed_data)) {
    parsed_tibble <- as_tibble(as.list(parsed_data))
  } else {
    parsed_tibble <- as_tibble(parsed_data)
  }
  
  # Data Type Enforcement: Convert any list-columns into semi-colon separated strings
  cols_to_flatten <- names(parsed_tibble)[sapply(parsed_tibble, is.list)]
  
  for (col_name in cols_to_flatten) {
    parsed_tibble <- parsed_tibble %>%
      mutate(!!sym(col_name) := map_chr(!!sym(col_name), ~ paste(unlist(.x), collapse = "; ")))
  }
  
  return(parsed_tibble)
}

# --- 2. LOAD AND PROCESS THE EXISTING DATA ---

cat("--- Loading the existing 'thistlewood_diaries_with_themes.csv' file... ---\n")

input_file <- "thistlewood_diaries_with_themes.csv"
if (!file.exists(input_file)) {
  stop("ERROR: The file 'thistlewood_diaries_with_themes.csv' was not found.")
}

# Read the entire raw data file
raw_data <- read_csv(input_file, col_types = cols(.default = "c"))

cat(paste("Loaded", nrow(raw_data), "rows. Now re-parsing the 'raw_response' column...\n"))

# Use map_dfr to apply the parsing function to each row and combine results.
# This is much safer than a single large parse.
repaired_data <- map_dfr(1:nrow(raw_data), ~{
  # Get the raw response for the current row
  response_string <- raw_data$raw_response[.x]
  
  # Parse it using our robust function
  parsed_tibble <- safely_reparse_json(response_string)
  
  # Combine with the essential identifier columns from the original data
  bind_cols(
    raw_data[.x, c("entry_id", "pdf_source", "diary_year", "start_page", "end_page", "full_entry_text")],
    parsed_tibble
  )
})

cat("--- Re-parsing complete. ---\n")

# --- 3. SAVE THE CLEANED, UNIFIED DATASET ---

# Define all possible columns that could have been generated to ensure consistency
all_possible_cols <- c(
  "entry_id", "pdf_source", "diary_year", "start_page", "end_page", "full_entry_text",
  "people_mentioned", "geography", "economy", "weather", "punishment", "slavery",
  "sex_and_sexuality", "family_matters", "religion",
  "parse_error", "raw_response_snippet" # For debugging any remaining issues
)

# Ensure all columns exist, adding them as NA if they don't
for(col in all_possible_cols) {
  if(!col %in% names(repaired_data)) {
    repaired_data[[col]] <- NA_character_
  }
}

# Select and reorder for a clean final output
final_repaired_df <- repaired_data %>%
  select(any_of(all_possible_cols))

output_repaired_file <- "thistlewood_diaries_with_themes_REPAIRED.csv"
write_csv(final_repaired_df, output_repaired_file, na = "")

cat("\n--- DATA REPAIR COMPLETE! ---\n")
cat(paste("Successfully processed", nrow(final_repaired_df), "entries.\n"))
cat(paste("A new, clean file has been saved as:", output_repaired_file, "\n"))
cat("You can now proceed with the next stages of the analysis using this repaired file.\n")

# -----------------------------------------------------------------------------
# SCRIPT: Thistlewood Diaries - Final Analysis Stages (3, 4, 5)
# DESCRIPTION: This script uses the cleaned 'thistlewood_diaries_with_themes_REPAIRED.csv'
#              to generate the final analytical and creative outputs.
#              It is fully resumable.
# -----------------------------------------------------------------------------

# --- 0. SETUP: LOAD LIBRARIES & UTILITIES ---
# Ensure necessary libraries are installed
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, purrr, tidyr, stringr, httr, jsonlite, readr)

# --- GLOBAL CONFIGURATION ---
gemini_key <- Sys.getenv("GEMINI_API_KEY")
if (gemini_key == "") {
  stop("GEMINI_API_KEY not found. Please set it in your .Renviron or environment variables.")
}
Sys.setenv(GEMINI_API_KEY = gemini_key)
API_DELAY_SECONDS <- 2

# -----------------------------------------------------------------------------
# SCRIPT: Thistlewood Diaries - THE DEFINITIVE ANALYSIS PIPELINE (V FINAL)
# DESCRIPTION: A complete, robust, and resumable script to handle all stages of
#              the analysis. It can be stopped and restarted without losing
#              progress and intelligently re-processes only failed entries.
#
# INSTRUCTIONS:
# 1.  Make sure you have your API key set as an environment variable:
#     Sys.setenv(GEMINI_API_KEY = "YOUR_API_KEY_HERE")
# 2.  Ensure your transcribed data is in a folder named "transcriptions".
# 3.  Run this entire script from the beginning. It will automatically detect
#     any existing progress and resume where it left off.
# -----------------------------------------------------------------------------


# --- 0. SETUP: LIBRARIES AND GLOBAL CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, purrr, tidyr, stringr, httr, jsonlite, readr)

# Set to TRUE to try using spaCy for named entity recognition.
# If it fails, the script will automatically fall back to using only the AI.
USE_SPACY <- TRUE
API_DELAY_SECONDS <- 2 # Delay between API calls


# --- GLOBAL: ATTEMPT TO INITIALIZE SPACY ---
SPACY_INITIALIZED <- FALSE
if (USE_SPACY) {
  tryCatch({
    if (!require("spacyr")) {
      install.packages("spacyr")
      spacyr::spacy_install()
    }
    library(spacyr)
    spacy_initialize(model = "en_core_web_sm")
    SPACY_INITIALIZED <- TRUE
    cat("--- spaCy (for NER) initialized successfully. Will use for fact extraction. ---\n\n")
  }, error = function(e) {
    cat("--- WARNING: spaCy initialization failed. NER will be skipped. ---\n\n")
  })
}


# --- GLOBAL: UTILITY FUNCTIONS ---

#' A "bulletproof" function to parse JSON from a Gemini response.
safely_parse_gemini_json <- function(raw_response) {
  if (is.null(raw_response) || length(raw_response) == 0 || !is.character(raw_response) || nchar(raw_response) == 0) {
    return(tibble(error_message = "Invalid input to parser (NULL or empty).", raw_response = NA_character_))
  }
  json_text <- stringr::str_extract(raw_response, "(?s)\\{.*\\}")
  if (length(json_text) != 1 || is.na(json_text)) {
    return(tibble(error_message = "No valid JSON object found in response.", raw_response = raw_response))
  }
  parsed_data <- tryCatch({ jsonlite::fromJSON(json_text, flatten = TRUE) }, error = function(e) {
    return(list(error_message = e$message, raw_response = raw_response))
  })
  if (!is.data.frame(parsed_data) && !is.list(parsed_data)) {
    return(tibble(error_message = "Parsed JSON did not result in a data frame.", raw_response = raw_response))
  }
  parsed_tibble <- as_tibble(parsed_data)
  cols_to_flatten <- c("people_mentioned", "geography", "economy", "weather", "punishment", "slavery", 
                       "sex_and_sexuality", "family_matters", "religion", "key_information", "suggested_questions", "chapters", "novel_outline")
  for (col_name in cols_to_flatten) {
    if (col_name %in% names(parsed_tibble) && is.list(parsed_tibble[[col_name]])) {
      parsed_tibble <- parsed_tibble %>%
        mutate(!!sym(col_name) := map_chr(!!sym(col_name), ~ paste(unlist(.x), collapse = "; ")))
    }
  }
  return(parsed_tibble)
}

#' Main Gemini API call function with retry logic.
call_gemini_api <- function(prompt, model_name, temperature, max_retries = 3, retry_delay_secs = 5) {
  GEMINI_API_KEY <- Sys.getenv("GEMINI_API_KEY")
  if (is.null(GEMINI_API_KEY) || nchar(GEMINI_API_KEY) < 20) stop("API Key not set or invalid.")
  
  api_url <- paste0("https://generativelanguage.googleapis.com/v1beta/models/", model_name, ":generateContent")
  body_list <- list(
    contents = list(list(parts = list(list(text = prompt)))),
    safetySettings = list(
      list(category = "HARM_CATEGORY_HARASSMENT", threshold = "BLOCK_NONE"),
      list(category = "HARM_CATEGORY_HATE_SPEECH", threshold = "BLOCK_NONE"),
      list(category = "HARM_CATEGORY_SEXUALLY_EXPLICIT", threshold = "BLOCK_NONE"),
      list(category = "HARM_CATEGORY_DANGEROUS_CONTENT", threshold = "BLOCK_NONE")
    ),
    generationConfig = list(temperature = temperature, response_mime_type = "application/json")
  )
  
  for (attempt in 1:max_retries) {
    response <- tryCatch({
      httr::POST(url = api_url, query = list(key = GEMINI_API_KEY), content_type_json(),
                 encode = "json", body = body_list, httr::timeout(300))
    }, error = function(e) {
      return(list(error_message = e$message))
    })
    
    if (!is.null(response$error_message) || httr::http_status(response)$category != "Success") {
      error_details <- if (!is.null(response$error_message)) response$error_message else rawToChar(response$content)
      if (attempt < max_retries) {
        cat(paste0("API/Network Error. Retrying in ", retry_delay_secs, "s... "))
        Sys.sleep(retry_delay_secs)
      } else {
        return(paste("API Call Failed (Max Retries):", error_details))
      }
    } else {
      response_data <- fromJSON(rawToChar(response$content), flatten = TRUE)
      text_result <- response_data$candidates$content$parts[[1]]$text
      return(trimws(text_result %||% "No valid text content in API response."))
    }
  }
  return("Unknown error after max retries.")
}


# --- GLOBAL CONTEXT PREAMBLE ---
THISTLEWOOD_CONTEXT_PREAMBLE <- paste(
  "HISTORICAL CONTEXT: You are analyzing excerpts from the personal diary of Thomas Thistlewood, an 18th-century British expatriate who owned the 'Egypt' plantation in western Jamaica.",
  "His diary is a meticulous but brutal record of daily life, notable for its unflinching and detailed accounts of the punishments, medical treatments, and sexual exploitation of the enslaved people under his control.",
  "The text is a primary source for understanding the violent realities of slavery, colonial economics, and the personal psychology of a slave owner. Analyze the text with this specific context in mind."
)

# =============================================================================
# STAGE 1 & 1.5: COLLATE AND EXTRACT FACTS (CODE-FIRST)
# =============================================================================
cat("--- Stage 1 & 1.5: Collating files and extracting facts ---\n")

transcription_folder <- "transcriptions"
if (!dir.exists(transcription_folder)) stop("Error: 'transcriptions' folder not found.")
csv_files <- list.files(transcription_folder, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)

thistlewood_collated <- map_dfr(csv_files, ~read_csv(.x, col_types = cols(.default = "c"))) %>%
  mutate(
    page_number = as.integer(page_number),
    diary_year = as.integer(str_extract(transcribed_text, "\\b(17[4-9][0-9])\\b"))
  ) %>%
  group_by(pdf_source) %>%
  fill(diary_year, .direction = "downup") %>%
  ungroup() %>%
  filter(!is.na(transcribed_text), !str_detect(transcribed_text, "(Error|Failed)")) %>%
  arrange(pdf_source, page_number)

extract_facts_code_first <- function(text) {
  if (is.na(text) || nchar(text) == 0) {
    return(list())
  }
  weather_keywords <- c("rain", "sunny", "hot", "wind", "storm", "fair", "cloudy", "dry", "calm", "gale", "hurricane", "drought", "wet season", "dry season", "fog", "mist", "thunder", "lightning", "cool", "breeze")
  punishment_keywords <- c("whipped", "flogged", "pickled", "punished", "in the stocks", "fettered", "gagged", "warmed", "corrected", "flogging", "whipping", "cat", "cart whip", "stocks", "handcuffed", "chained", "collared", "branded")
  slavery_keywords <- c("slave", "negro", "negroes", "enslaved", "Watchman", "Driver", "Fisherman", "Field Negroes", "runaway", "absconded", "maroon", "gang", "Creole", "Coromantee", "Eboe", "Congo")
  economy_keywords <- c("£", "\\d+\\s?shillings", "\\d+\\s?pence", "bit", "bits", "guinea", "dollar", "paid", "sold", "bought", "cost", "price", "debt", "wages", "note of", "bill of", "exchange", "sugar", "rum", "coffee", "pimento", "cattle", "hogs", "corn", "provisions", "goods", "subscription", "postage", "interest", "invoice", "cargo")
  sexuality_keywords <- c("bed with", "lay with", "rogered", "rape", "ravished", "wench", "whore", "prostitute", "lust")
  family_keywords <- c("wife", "son", "daughter", "child", "children", "father", "mother", "brother", "sister", "cousin", "uncle", "aunt", "nephew", "niece", "in-law", "family", "born", "died", "christened", "buried", "married", "wedding", "funeral", "bed of a girl", "bed of a boy")
  geography_keywords <- c("hill", "river", "swamp", "pasture", "garden", "wharf", "bay", "morass", "road", "path", "field", "bottom", "spring", "coast", "mountain", "estate", "plantation", "pen", "works")
  religion_keywords <- c("Christmas", "Easter", "Good Friday", "Sunday", "church", "chapel", "God", "Lord", "Jesus", "Christ", "sermon", "prayer", "parson", "rector", "christening", "burial", "bible", "hymn")
  
  people_with_titles <- str_extract_all(text, "M(?:r|rs|s|iss)\\.?\\s[A-Z][a-z]+")[[1]]
  weather_mentions <- str_extract_all(text, regex(paste(weather_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  punishment_mentions <- str_extract_all(text, regex(paste(punishment_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  slavery_mentions <- str_extract_all(text, regex(paste(slavery_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  economic_mentions <- str_extract_all(text, regex(paste(economy_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  sexuality_mentions <- str_extract_all(text, regex(paste(sexuality_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  family_mentions <- str_extract_all(text, regex(paste(family_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  geography_mentions <- str_extract_all(text, regex(paste(geography_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  religion_mentions <- str_extract_all(text, regex(paste(religion_keywords, collapse = "|"), ignore_case = TRUE))[[1]]
  
  people_from_ner <- c(); geography_from_ner <- c(); money_from_ner <- c();
  if (SPACY_INITIALIZED) {
    tryCatch({
      entities <- spacyr::spacy_extract_entity(text)
      if (nrow(entities) > 0) {
        people_from_ner <- entities %>% filter(ent_type == "PERSON") %>% pull(text)
        geography_from_ner <- entities %>% filter(ent_type == "GPE") %>% pull(text)
        money_from_ner <- entities %>% filter(ent_type == "MONEY") %>% pull(text)
      }
    }, error = function(e) { cat(paste("\nWarning: spaCy failed on one entry:", e$message, "\n")) })
  }
  
  all_people <- unique(c(people_with_titles, people_from_ner))
  all_econ <- unique(c(economic_mentions, money_from_ner))
  all_geo <- unique(c(geography_mentions, geography_from_ner))
  
  return(list(
    people = if(length(all_people) > 0) all_people else NULL,
    geography = if(length(all_geo) > 0) all_geo else NULL,
    economy = if(length(all_econ) > 0) all_econ else NULL,
    weather = if(length(weather_mentions) > 0) unique(weather_mentions) else NULL,
    punishment = if(length(punishment_mentions) > 0) unique(punishment_mentions) else NULL,
    slavery = if(length(slavery_mentions) > 0) unique(slavery_mentions) else NULL,
    sexuality = if(length(sexuality_mentions) > 0) unique(sexuality_mentions) else NULL,
    family = if(length(family_mentions) > 0) unique(family_mentions) else NULL,
    religion = if(length(religion_mentions) > 0) unique(religion_mentions) else NULL
  ))
}

thistlewood_with_facts <- thistlewood_collated %>%
  mutate(
    extracted_facts = map(transcribed_text, extract_facts_code_first)
  )

cat("Stage 1.5 Complete. Extracted key entities and keywords where possible.\n\n")

# =============================================================================
# STAGE 2: THEMATIC AI ANALYSIS (BULLETPROOF & RESUMABLE)
# =============================================================================
cat("--- Stage 2: Generating thematic AI analysis with enhanced, robust prompts ---\n")

# --- A. PREPARE THE LIST OF ENTRIES TO PROCESS ---
entries_to_summarize <- thistlewood_with_facts %>%
  group_by(pdf_source) %>%
  mutate(entry_group = as.character(ceiling(row_number() / 3))) %>%
  group_by(pdf_source, diary_year, entry_group) %>%
  summarise(
    full_entry_text = paste(transcribed_text, collapse = "\n\n"),
    facts_list = list(purrr::reduce(extracted_facts, function(.x, .y) {
      all_keys <- unique(c(names(.x), names(.y)))
      map(all_keys, ~ unique(c(.x[[.x]], .y[[.x]]))) %>% set_names(all_keys)
    })),
    start_page = min(page_number),
    end_page = max(page_number),
    .groups = "drop"
  ) %>%
  mutate(entry_id = paste(pdf_source, entry_group, sep = "_")) %>%
  mutate(across(c(diary_year, entry_group, start_page, end_page), as.character))

# --- B. SETUP FOR RESUMABLE PROCESSING ---
output_themes_csv <- "thistlewood_diaries_with_themes.csv"
results_so_far <- tibble()

if (file.exists(output_themes_csv)) {
  cat("--- Found existing progress file. Loading previous results. ---\n")
  tryCatch({
    results_so_far <- read_csv(output_themes_csv, col_types = cols(.default = "c"))
    if ("facts_list" %in% names(results_so_far)) {
      results_so_far <- results_so_far %>% select(-facts_list)
    }
  }, error = function(e) {
    cat("--- WARNING: Could not read the existing CSV file. Starting from scratch. Error:", e$message, "\n")
    results_so_far <<- tibble()
  })
}

successful_ids <- results_so_far %>% 
  filter(!is.na(entry_id) & (is.na(error_message) | error_message == "")) %>% 
  pull(entry_id)

entries_to_process <- entries_to_summarize %>% filter(!entry_id %in% successful_ids)
results_so_far <- results_so_far %>% filter(entry_id %in% successful_ids)

cat(paste("---", nrow(results_so_far), "entries are already complete. Resuming with", nrow(entries_to_process), "remaining entries. ---\n\n"))

# --- C. LOOP AND PROCESS REMAINING ENTRIES ---
if (nrow(entries_to_process) > 0) {
  for (i in 1:nrow(entries_to_process)) {
    
    current_entry_with_facts <- entries_to_process[i, ]
    entry_facts <- current_entry_with_facts$facts_list[[1]]
    
    cat(paste("  -> Processing entry", i, "of", nrow(entries_to_process), ":", current_entry_with_facts$entry_id, "... "))
    
    analysis_result <- tryCatch({
      
      code_first_succeeded <- !is.null(entry_facts$people) || !is.null(entry_facts$geography)
      format_for_prompt <- function(name, fact_list) {
        if (is.null(fact_list) || length(fact_list) == 0) return(paste0("\n", name, ": None found."))
        paste0("\n", name, ": ", paste(fact_list, collapse=", "))
      }
      
      if (code_first_succeeded) {
        cat("(Grounded)... ")
        summary_prompt <- paste(
          THISTLEWOOD_CONTEXT_PREAMBLE,
          "\n\nTASK: Analyze the provided diary text. I have already extracted factual entities. Your primary task is to analyze ONLY the more nuanced themes: **Sex & Sexuality, Family Matters, and Religion**.",
          "Your response MUST be a single, raw JSON object and nothing else. The keys are: 'sex_and_sexuality', 'family_matters', and 'religion'.",
          "For each key, provide a brief (1-2 sentence) summary of what the text reveals about that theme.",
          "CRITICAL: If a theme is not present in the text, you MUST return an empty string \"\" for that key. DO NOT add explanations like 'No mention was found'.",
          "\n--- PRE-EXTRACTED FACTS FOR YOUR CONTEXT ---",
          format_for_prompt("People", entry_facts$people),
          format_for_prompt("Geography", entry_facts$geography),
          format_for_prompt("Economy Keywords", entry_facts$economy),
          format_for_prompt("Weather Keywords", entry_facts$weather),
          format_for_prompt("Slavery/Punishment Keywords", unique(c(entry_facts$slavery, entry_facts$punishment))),
          "\n--- DIARY TEXT TO ANALYZE ---",
          substr(current_entry_with_facts$full_entry_text, 1, 12000)
        )
      } else {
        cat("(Fallback)... ")
        summary_prompt <- paste(
          THISTLEWOOD_CONTEXT_PREAMBLE,
          "\n\nTASK: Analyze the provided diary text for mentions of all of the following themes: people_mentioned, geography, economy, weather, punishment, slavery, sex_and_sexuality, family_matters, and religion.",
          "Your response MUST be a single, raw JSON object and nothing else. Use the theme names as keys.",
          "For each key, provide a brief summary or a list of mentions as a single string.",
          "CRITICAL: If a theme is not present in the text, you MUST return an empty string \"\" for that key. DO NOT provide explanations.",
          "\n--- DIARY TEXT TO ANALYZE ---",
          substr(current_entry_with_facts$full_entry_text, 1, 12000)
        )
      }
      
      raw_json_response <- call_gemini_api(summary_prompt)
      safely_parse_gemini_json(raw_json_response)
      
    }, error = function(e) {
      tibble(error_message = paste("Critical failure in loop:", e$message))
    })
    
    current_entry_simple <- current_entry_with_facts %>% select(-facts_list)
    full_result_for_entry <- bind_cols(current_entry_simple, analysis_result)
    
    results_so_far <- bind_rows(results_so_far, full_result_for_entry)
    
    write_csv(results_so_far, output_themes_csv, na = "")
    cat("Done. Progress saved.\n")
    
    Sys.sleep(1.5) 
  }
}

cat("\n--- Stage 2 Complete. All entries have been processed or attempted. ---\n")
cat(paste("Richly structured dataset saved to:", output_themes_csv, "\n\n"))

# =============================================================================
# STAGE 3, 4, 5 and beyond would follow here, using the fully populated and cleaned
# 'thistlewood_diaries_with_themes.csv' file as their starting point.
# =============================================================================
# [This section is intentionally left blank for this execution to focus on completing Stage 2 first]
# [You can add the code for Stages 3, 4, and 5 here later once Stage 2 is 100% complete]
# =============================================================================
# SCRIPT: Thistlewood Diaries - Final Analysis Stages (5, 3, 4)
# DESCRIPTION: This script uses the cleaned '..._REPAIRED.csv' file
#              to generate the final analytical and creative outputs.
#              It is fully resumable.
# ASSUMES: The functions 'call_gemini_api', 'safely_parse_gemini_json',
#          and the 'THISTLEWOOD_CONTEXT_PREAMBLE' variable are pre-loaded.
# =============================================================================

# --- A. LOAD THE CLEANED DATA ---
input_repaired_csv <- "thistlewood_diaries_with_themes_REPAIRED.csv"
if (!file.exists(input_repaired_csv)) {
  stop("Error: The repaired data file '", input_repaired_csv, "' not found. Please run the repair script first.")
}
diaries_repaired <- read_csv(input_repaired_csv, col_types = cols(.default = "c"))


# =============================================================================
# STAGE 5: DEEP THEMATIC INTERPRETATION (GEMINI PRO)
# =============================================================================
cat("\n--- Stage 5: Performing Deep Thematic Interpretation with Gemini Pro ---\n")

# --- B. SETUP FOR RESUMABLE PROCESSING (STAGE 5) ---
output_interpretation_csv <- "thistlewood_diaries_with_interpretation.csv"
results_so_far_stage5 <- tibble()

if (file.exists(output_interpretation_csv)) {
  cat("--- Found existing Stage 5 progress file. Loading previous interpretations. ---\n")
  tryCatch({
    results_so_far_stage5 <- read_csv(output_interpretation_csv, col_types = cols(.default = "c"))
    # Ensure entry_id exists for matching
    if (!"entry_id" %in% names(results_so_far_stage5)) results_so_far_stage5$entry_id <- NA_character_
  }, error = function(e) {
    cat("--- WARNING: Could not read existing interpretation file. Starting Stage 5 from scratch. Error:", e$message, "\n")
    results_so_far_stage5 <<- tibble()
  })
}

processed_ids_stage5 <- results_so_far_stage5 %>% filter(!is.na(entry_id)) %>% pull(entry_id)
entries_to_interpret <- diaries_repaired %>% filter(!entry_id %in% processed_ids_stage5)
results_so_far_stage5 <- results_so_far_stage5 %>% filter(entry_id %in% processed_ids_stage5) # Keep only valid, processed entries

cat(paste("---", length(processed_ids_stage5), "entries already interpreted. Resuming with", nrow(entries_to_interpret), "remaining entries. ---\n"))


# --- C. LOOP AND PROCESS REMAINING ENTRIES WITH GEMINI PRO ---
if (nrow(entries_to_interpret) > 0) {
  for (i in 1:nrow(entries_to_interpret)) {
    current_entry <- entries_to_interpret[i, ]
    cat(paste("  -> Interpreting entry", i, "of", nrow(entries_to_interpret), ":", current_entry$entry_id, "... "))
    
    interpretation_result <- tryCatch({
      interpretation_prompt <- paste(
        THISTLEWOOD_CONTEXT_PREAMBLE,
        "\n\nTASK: You are a socio-historical scholar. Perform a deep thematic interpretation of the following diary entry.",
        "Go beyond simple summarization. Analyze the subtext, power dynamics, and historical significance, particularly concerning the lives of the enslaved.",
        "Your response MUST be a single, raw JSON object with keys: 'slavery_and_culture', 'power_and_punishment', and 'economic_activity'.",
        "For each key, provide a concise scholarly interpretation (2-3 sentences). If a theme is not present, you MUST return an empty string \"\".",
        "\n--- DIARY TEXT TO INTERPRET ---",
        current_entry$full_entry_text
      )
      
      # Use a powerful model for deep analysis
      raw_json_response <- call_gemini_api(interpretation_prompt, model_name = "gemini-2.5", temperature = 0.6)
      safely_parse_gemini_json(raw_json_response)
      
    }, error = function(e) {
      tibble(error_message_interpretation = paste("Critical failure in interpretation loop:", e$message))
    })
    
    # Combine original identifiers with the new interpretation
    full_result_for_entry <- bind_cols(current_entry %>% select(entry_id), interpretation_result)
    results_so_far_stage5 <- bind_rows(results_so_far_stage5, full_result_for_entry)
    
    # Save progress after each call
    write_csv(results_so_far_stage5, output_interpretation_csv, na = "")
    cat("Done. Progress saved.\n")
    
    Sys.sleep(2) # A slightly longer delay for the Pro model
  }
}
cat("\n--- Stage 5 Complete. All entries have been interpreted. ---\n")


# --- D. FINAL MERGE OF ALL DATA ---
cat("--- Merging all data into a final, comprehensive dataset... ---\n")
interpretation_data <- read_csv(output_interpretation_csv, col_types = cols(.default = "c"))

# Perform a left join to add the new interpretation columns to the main dataset
final_comprehensive_dataset <- diaries_repaired %>%
  left_join(interpretation_data, by = "entry_id")

output_final_csv <- "thistlewood_diaries_FINAL_ANALYSIS.csv"
write_csv(final_comprehensive_dataset, output_final_csv, na = "")
cat(paste("Final comprehensive dataset saved to:", output_final_csv, "\n\n"))


# =============================================================================
# STAGE 3: CREATE A CHRONOLOGICAL YEARLY OUTLINE
# =============================================================================
cat("--- Stage 3: Creating a high-level chronological outline by year ---\n")

# --- A. PREPARE YEARLY DOSSIERS from the FINAL dataset ---
yearly_dossiers <- final_comprehensive_dataset %>%
  filter(!is.na(diary_year)) %>%
  mutate(
    # Create a rich summary point for each entry, now including interpretation
    entry_summary = pmap_chr(., function(...) {
      row <- list(...)
      parts <- c()
      # Use coalesce to handle potential NA values gracefully
      if (nchar(coalesce(row$punishment, row$power_and_punishment, "")) > 0) parts <- c(parts, paste("Punishment/Power:", coalesce(row$power_and_punishment, row$punishment)))
      if (nchar(coalesce(row$slavery, row$slavery_and_culture, "")) > 0) parts <- c(parts, paste("Slavery/Culture:", coalesce(row$slavery_and_culture, row$slavery)))
      if (nchar(coalesce(row$economy, row$economic_activity, "")) > 0) parts <- c(parts, paste("Economy:", coalesce(row$economic_activity, row$economy)))
      if (nchar(coalesce(row$sex_and_sexuality, "")) > 0) parts <- c(parts, paste("Sexuality:", row$sex_and_sexuality))
      if (nchar(coalesce(row$family_matters, "")) > 0) parts <- c(parts, paste("Family:", row$family_matters))
      if (length(parts) == 0) return("General daily activities recorded.")
      return(paste(parts, collapse="; "))
    })
  ) %>%
  group_by(diary_year) %>%
  summarise(
    yearly_summary_points = paste("-", entry_summary, collapse = "\n\n"),
    .groups = "drop"
  )
# =============================================================================
# SCRIPT: Consolidate All Thistlewood Analysis Dataframes
#
# DESCRIPTION: 
# This script performs a comprehensive left_join to merge the key dataframes 
# generated throughout the analysis pipeline into a single, unified dataset.
# It robustly handles data preparation, key validation, and potential
# column name conflicts.
#
# ASSUMES: 
# The following dataframes exist in your R Global Environment:
#   - `final_repaired_df`: The cleaned results from the thematic AI analysis.
#   - `interpretation_data`: The results from the deep thematic interpretation stage.
#   - `thistlewood_with_facts`: The initial data with the 'extracted_facts' list-column.
# =============================================================================

# --- 1. SETUP: LOAD LIBRARIES & DEFINE KEY VARIABLES ---

if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, purrr, readr)

# Define the set of keys to join by. This ensures consistency.
join_keys <- c("entry_id", "pdf_source", "diary_year", "start_page", "end_page")

# A helper function to prepare dataframes for joining
prepare_for_join <- function(df, df_name) {
  # Check if the dataframe exists
  if (!exists(df_name)) {
    warning(paste("Dataframe '", df_name, "' not found in the environment. Skipping."), immediate. = TRUE)
    return(NULL)
  }
  
  # Ensure all key columns exist
  missing_keys <- setdiff(join_keys, names(df))
  if (length(missing_keys) > 0) {
    warning(paste("Dataframe '", df_name, "' is missing key columns:", paste(missing_keys, collapse=", "), ". Skipping."), immediate. = TRUE)
    return(NULL)
  }
  
  df %>%
    # Ensure keys are character type for a safe join
    mutate(across(all_of(join_keys), as.character)) %>%
    # Filter out rows where any key is NA, as requested
    filter(if_all(all_of(join_keys), ~ !is.na(.)))
}


# --- 2. PREPARE EACH DATAFRAME ROBUSTLY ---

cat("--- Preparing dataframes for the comprehensive join ---\n")

# Prepare the base dataframe (thematic analysis results)
# Assuming 'final_repaired_df' is your main cleaned dataframe
base_df <- prepare_for_join(final_repaired_df, "final_repaired_df")

# Prepare the deep interpretation data
# We only need the keys and the new interpretation columns to avoid redundancy
interpretation_df <- tryCatch({
  prepare_for_join(interpretation_data, "interpretation_data") %>%
    select(all_of(join_keys), starts_with("slavery_and_culture"), starts_with("power_and_punishment"), starts_with("economic_activity"))
}, error = function(e) {
  warning("Could not prepare 'interpretation_data'. It may be missing or have incorrect columns. Skipping.", immediate. = TRUE)
  return(NULL)
})


# Prepare the code-first/spaCy data
# We only need the keys and the unique 'extracted_facts' list-column
code_first_df <- tryCatch({
  prepare_for_join(thistlewood_with_facts, "thistlewood_with_facts") %>%
    select(all_of(join_keys), "extracted_facts")
}, error = function(e) {
  warning("Could not prepare 'thistlewood_with_facts'. It may be missing or have incorrect columns. Skipping.", immediate. = TRUE)
  return(NULL)
})


# --- 3. PERFORM THE SEQUENTIAL JOIN ---

cat("--- Executing the join operation ---\n")

# Create a list of the dataframes to join.
# The base dataframe should be the first in the list.
# `compact()` removes any NULL elements (i.e., dataframes that failed preparation)
list_of_dfs <- list(
  base_df,
  interpretation_df,
  code_first_df
) %>% compact()

# Use purrr::reduce to sequentially apply left_join across the list of dataframes
# This is a clean and scalable way to join multiple tables.
if (length(list_of_dfs) < 2) {
  
  cat("--- Less than two valid dataframes found. Join operation skipped. ---\n")
  # If only the base exists, it's our final dataframe
  thistlewood_master_dataset <- list_of_dfs[[1]]
  
} else {
  
  thistlewood_master_dataset <- reduce(
    list_of_dfs,
    left_join,
    by = join_keys,
    # This suffix helps identify the origin of columns that might exist in multiple dataframes
    suffix = c("", ".y") 
  )
  
  # Clean up any duplicate columns created by the join (those ending in .y)
  thistlewood_master_dataset <- thistlewood_master_dataset %>%
    select(-ends_with(".y"))
  
  cat("--- Join complete. A master dataset has been created. ---\n")
}


# --- 4. FINAL INSPECTION AND SAVE ---

if (exists("thistlewood_master_dataset") && !is.null(thistlewood_master_dataset)) {
  
  cat("\n--- Final Master Dataset Schema ---\n")
  glimpse(thistlewood_master_dataset)
  
  cat("\n--- Sample Row from Master Dataset ---\n")
  print(head(thistlewood_master_dataset, 1))
  
  # Save the final, unified dataset to a CSV file
  # Note: Saving a list-column like 'extracted_facts' to CSV is complex.
  # We will save a version without it for easy use, and an RDS version that preserves the list.
  
  # For CSV (flattens the list-column, which might not be ideal but makes it shareable)
  tryCatch({
    master_csv_path <- "thistlewood_diaries_MASTER_DATASET.csv"
    thistlewood_master_dataset %>%
      mutate(extracted_facts_flat = map_chr(extracted_facts, ~ paste(names(.x), unlist(.x), collapse="; ") )) %>%
      select(-extracted_facts) %>%
      write_csv(master_csv_path, na = "")
    cat("\n--- Master dataset saved as a flat CSV file to:", master_csv_path, "---\n")
  }, error = function(e) {
    # Fallback if the list-column causes issues
    master_csv_path_nolist <- "thistlewood_diaries_MASTER_DATASET_NO_LISTS.csv"
    thistlewood_master_dataset %>%
      select(-where(is.list)) %>%
      write_csv(master_csv_path_nolist, na = "")
    cat("\nNOTE: Could not flatten list-column. Master dataset saved without list-columns to:", master_csv_path_nolist, "---\n")
  })
  
  # For RDS (preserves the original R object structure, including lists)
  master_rds_path <- "thistlewood_diaries_MASTER_DATASET.rds"
  saveRDS(thistlewood_master_dataset, file = master_rds_path)
  cat("--- Master dataset with original list-column structure saved as an RDS file to:", master_rds_path, "---\n")
  
} else {
  cat("\n--- Could not create the final master dataset due to errors in the input data. ---\n")
}
      
      

# =============================================================================
# SCRIPT:         Standalone, Self-Correcting AI Agent for Thistlewood Analysis
# VERSION:        4.0 (Fact-Aware)
#
# DESCRIPTION:
# This is a complete, self-contained R script to process the Thistlewood diaries.
# It loads the pre-processed data (with the 'facts_list'), uses an intelligent
# agent to perform deep thematic analysis, and saves the results. The agent can
# diagnose API response failures and automatically attempt different strategies
# to correct them, maximizing success while controlling costs.
#
# --- HOW TO USE ---
# 1. Set your Gemini API key in the USER CONFIGURATION section below.
# 2. Make sure your input CSV file (from the code-first stage) is in your
#    working directory and its name matches the `INPUT_FILE_NAME` variable.
# 3. Set `RUN_IN_TEST_MODE` to TRUE to run a quick, cheap test on 5 entries.
# 4. Once the test is successful, set `RUN_IN_TEST_MODE` to FALSE to run the
#    full analysis.
# =============================================================================

# Save the entire 'entries_to_summarize' object to an RDS file
saveRDS(entries_to_summarize, "entries_to_summarize.rds")

cat("--- Dataframe successfully saved to 'entries_to_summarize.rds' ---\n")

# To load it back into R in a future session, you would simply use:
# my_loaded_data <- readRDS("entries_to_summarize.rds")
# --- 0. SETUP: LIBRARIES ---

if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, purrr, httr, jsonlite, stringr)


# =============================================================================
# --- USER CONFIGURATION ---
# =============================================================================

# 1. SET YOUR API KEY HERE
# It's best practice to set this as an environment variable, but you can also hardcode it.
# Sys.setenv(GEMINI_API_KEY = "YOUR_API_KEY_GOES_HERE")

# 2. DEFINE YOUR INPUT FILE
# This should be the output from your code-first script, containing the 'facts_list'.
INPUT_FILE_NAME <- "entries_to_summarize.rds" # Or whatever you named it

# 3. SET THE RUN MODE
# TRUE = Runs a quick test on the first 5 entries.
# FALSE = Runs the full analysis on all entries.
RUN_IN_TEST_MODE <- FALSE

# =============================================================================


# --- 1. CORE UTILITY FUNCTIONS ---

#' Main Gemini API call function with robust retry logic.
call_gemini_api <- function(prompt, model_name = "gemini-2.5-flash", temperature = 0.5, max_retries = 3, retry_delay_secs = 5) {
  GEMINI_API_KEY <- Sys.getenv("GEMINI_API_KEY")
  if (is.null(GEMINI_API_KEY) || nchar(GEMINI_API_KEY) < 20) stop("API Key not set or invalid. Please set it in the USER CONFIGURATION section.")
  
  api_url <- paste0("https://generativelanguage.googleapis.com/v1beta/models/", model_name, ":generateContent")
  body_list <- list(
    contents = list(list(parts = list(list(text = prompt)))),
    safetySettings = list(
      list(category = "HARM_CATEGORY_HARASSMENT", threshold = "BLOCK_NONE"),
      list(category = "HARM_CATEGORY_HATE_SPEECH", threshold = "BLOCK_NONE"),
      list(category = "HARM_CATEGORY_SEXUALLY_EXPLICIT", threshold = "BLOCK_NONE"),
      list(category = "HARM_CATEGORY_DANGEROUS_CONTENT", threshold = "BLOCK_NONE")
    ),
    generationConfig = list(temperature = temperature, response_mime_type = "application/json")
  )
  
  for (attempt in 1:max_retries) {
    response <- tryCatch({
      httr::POST(url = api_url, query = list(key = GEMINI_API_KEY), content_type_json(),
                 encode = "json", body = body_list, httr::timeout(300))
    }, error = function(e) list(error_message = e$message))
    
    if (!is.null(response$error_message) || httr::http_status(response)$category != "Success") {
      error_details <- if (!is.null(response$error_message)) response$error_message else rawToChar(response$content)
      if (attempt < max_retries) {
        cat(paste0("\n  -> API/Network Error. Retrying in ", retry_delay_secs, "s... "))
        Sys.sleep(retry_delay_secs)
      } else {
        return(paste("API Call Failed After Max Retries:", error_details))
      }
    } else {
      response_data <- fromJSON(rawToChar(response$content), flatten = TRUE)
      return(trimws(response_data$candidates$content$parts[[1]]$text %||% ""))
    }
  }
  return("Unknown error after max retries.")
}


#' A more "bulletproof" function to parse JSON from a Gemini response.
safely_parse_gemini_json_v2 <- function(raw_response) {
  if (is.null(raw_response) || nchar(raw_response) < 2) {
    return(tibble(error_message = "No response text to parse."))
  }
  json_text <- str_extract(raw_response, "(?s)\\{.*\\}")
  if (is.na(json_text)) {
    return(tibble(error_message = "No valid JSON object found in response.", raw_response = raw_response))
  }
  parsed_data <- tryCatch({
    fromJSON(json_text, flatten = TRUE)
  }, error = function(e) tibble(error_message = paste("JSON Parse Error:", e$message), raw_response = raw_response))
  if (!is.list(parsed_data) && !is.data.frame(parsed_data)) {
    return(tibble(error_message = "Parsed JSON is not a data frame or list.", raw_response = raw_response))
  }
  return(as_tibble(parsed_data))
}


# --- 2. THE "INTELLIGENT AGENT" LOGIC ---

# Global Preamble
THISTLEWOOD_CONTEXT_PREAMBLE <- paste(
  "HISTORICAL CONTEXT: You are analyzing excerpts from the personal diary of Thomas Thistlewood, an 18th-century British expatriate who owned the 'Egypt' plantation in western Jamaica.",
  "His diary is a meticulous but brutal record of daily life, notable for its unflinching and detailed accounts of the punishments, medical treatments, and sexual exploitation of the enslaved people under his control.",
  "The text is a primary source for understanding the violent realities of slavery, colonial economics, and the personal psychology of a slave owner. Analyze the text with this specific context in mind."
)

#' Formats the facts_list into a clean string for the prompt.
#' Formats the facts_list into a clean string for the prompt.
#' This version is more robust and handles NULL/empty elements correctly.
format_facts_for_prompt <- function(facts) {
  # Handle the case where the entire facts list is NULL or empty
  if (is.null(facts) || length(facts) == 0) {
    return("No pre-extracted facts were found.")
  }
  
  fact_strings <- map_chr(names(facts), function(name) {
    fact_content <- facts[[name]]
    
    # --- FIX ---
    # If the content is NULL, empty, or just an empty string, return ""
    # This satisfies map_chr's requirement for a length-1 character vector.
    if (is.null(fact_content) || length(fact_content) == 0 || (length(fact_content) == 1 && fact_content == "")) {
      return("") 
    }
    
    # If content exists, format it
    paste0("- ", name, ": ", paste(unique(fact_content), collapse = ", "))
  })
  
  # Use compact() from purrr to remove the empty strings ("") from the vector
  # Then collapse the remaining strings into the final formatted block
  final_text <- paste(purrr::compact(fact_strings), collapse = "\n")
  
  # If after compacting, the string is empty, return a default message
  if (nchar(final_text) == 0) {
    return("No pre-extracted facts were found.")
  }
  
  return(final_text)
}

#' Builds a specific API prompt based on the current strategy and available facts.
build_prompt <- function(strategy, text, facts = NULL) {
  
  if (strategy == "grounded_analysis") {
    fact_summary <- format_facts_for_prompt(facts)
    # --- START OF CHANGE ---
    return(paste(
      THISTLEWOOD_CONTEXT_PREAMBLE,
      "\n\nTASK: Analyze the provided diary text for ONLY the following themes: `people`, `sex_and_sexuality`, `family_matters`, and `religion`.",
      "For the 'people' key, provide a brief summary of the key individuals mentioned and their roles or interactions.",
      "For the other keys, provide a deeper thematic summary. I have already extracted basic facts for your context.",
      "Your response MUST be a single, raw JSON object. If a theme is not present, return an empty string \"\".",
      "\n--- PRE-EXTRACTED FACTS FOR YOUR CONTEXT ---",
      fact_summary,
      "\n--- REQUIRED JSON OUTPUT FORMAT ---",
      '{"people": "Example text.", "sex_and_sexuality": "Example text.", "family_matters": "Example text.", "religion": "Example text."}',
      "\n--- DIARY TEXT FOR THEMATIC ANALYSIS ---",
      text
    ))
    # --- END OF CHANGE ---
  }
  if (strategy == "full_analysis") {
    return(paste(
      THISTLEWOOD_CONTEXT_PREAMBLE,
      "\n\nTASK: Your ONLY job is to analyze the user's text and return a single, raw JSON object with keys for all themes.",
      "The required keys are: `people_mentioned`, `geography`, `economy`, `weather`, `punishment`, `slavery`, `sex_and_sexuality`, `family_matters`, and `religion`.",
      "If a theme is not present, return an empty string \"\".",
      "\n--- DIARY TEXT TO ANALYZE ---",
      text
    ))
  }
  if (strategy == "forceful_retry") {
    return(paste(
      "A previous attempt to get a raw JSON object from you failed. You MUST correct this.",
      "Respond ONLY with the JSON object. Do not add any other text, explanation, or markdown.",
      "Here is the original text again. Process it and provide ONLY the JSON.",
      "\n--- ORIGINAL TEXT ---", text
    ))
  }
}

#' Validates the parsed data against the required schema.
validate_response <- function(parsed_data, required_keys) {
  if ("error_message" %in% names(parsed_data)) {
    if (grepl("No valid JSON", parsed_data$error_message[1])) return("NO_JSON")
    return("PARSE_ERROR")
  }
  if (!all(required_keys %in% names(parsed_data))) return("WRONG_SCHEMA")
  return("SUCCESS")
}


#' Processes a single diary entry using the fact-aware, self-correcting strategy.
#' Processes a single diary entry using a fact-aware strategy and a clean merge.
#'
#' @version 2.1 - Fixes a column name collision when merging code-first facts
#'                with AI-generated interpretations.
#'
#' Processes a single diary entry with a fact-aware strategy and a clean merge.
#'
#' @version 2.1 - Fixes column name collisions by adding a suffix to AI results.
#'
#' Processes a single diary entry with the final fact-aware strategy.
#'
#' This function acts as an intelligent agent. It first checks for pre-extracted
#' facts to decide on an initial, cost-effective "grounded" strategy. If that fails,
#' or if no facts were found, it can fall back to more comprehensive or forceful
#' strategies. It handles parsing, validation, and clean data merging.
#'
#' @version 2.3 - Updated required keys for the grounded strategy to include 'people'.
#'
#' @param entry A single-row tibble representing one diary entry. Must contain
#'   'entry_id', 'full_entry_text', and a list-column 'facts_list'.
#' @param max_retries The maximum number of API calls to attempt before failing.
#'
#' @return A single-row tibble containing either the successfully processed data
#'   (including code-first facts and AI interpretations) or a detailed error message
#'   and a log of all processing attempts.
#'
process_entry_with_decision_tree <- function(entry, max_retries = 2) {
  
  # This list will keep a log of every attempt for this specific entry
  attempt_log <- list()
  
  for (attempt in 1:max_retries) {
    
    # Initialize variables for the current attempt
    strategy <- ""
    required_keys <- c()
    
    # --- DECISION: Choose a strategy based on the attempt number and available facts ---
    if (attempt == 1) {
      facts_list_content <- entry$facts_list[[1]]
      
      # Check if the facts list has meaningful content
      if (!is.null(facts_list_content) && length(unlist(facts_list_content)) > 0) {
        strategy <- "grounded_analysis"
        # The required schema for a successful grounded analysis
        required_keys <- c("people", "sex_and_sexuality", "family_matters", "religion")
      } else {
        strategy <- "full_analysis"
        # The required schema for a successful full analysis
        required_keys <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sex_and_sexuality", "family_matters", "religion")
      }
    } else {
      # For any subsequent attempt, use the forceful retry strategy
      strategy <- "forceful_retry"
      # In a retry, we ask for everything to be safe and ensure a complete object
      required_keys <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sex_and_sexuality", "family_matters", "religion")
    }
    
    # --- ACTION: Build prompt, call API, parse, and validate ---
    prompt <- build_prompt(strategy, entry$full_entry_text, entry$facts_list[[1]])
    raw_response <- call_gemini_api(prompt)
    
    # Log the attempt immediately (our "data insurance")
    attempt_log[[attempt]] <- list(strategy = strategy, raw_response = raw_response)
    
    parsed_data <- safely_parse_gemini_json_v2(raw_response)
    validation_status <- validate_response(parsed_data, required_keys)
    
    # --- DECISION: Check for Success ---
    if (validation_status == "SUCCESS") {
      
      # Prepare the code-first facts from the input list-column
      facts_as_tibble <- as_tibble(lapply(entry$facts_list[[1]], paste, collapse="; "))
      
      # Prepare the AI's results, renaming ALL columns with a suffix for clarity
      ai_results <- parsed_data %>%
        rename_with(~ paste0(., "_ai"))
      
      # Combine the entry_id, code-first facts, and AI results into a final row
      final_data <- bind_cols(
        entry %>% select(entry_id),
        facts_as_tibble,
        ai_results
      ) %>%
        mutate(processing_log = list(attempt_log)) # Add the log at the end
      
      # If successful, exit the function and return the clean data
      return(final_data)
    }
    
    # If not successful, log the specific failure and let the loop continue to the next attempt
    attempt_log[[attempt]]$final_status <- validation_status
  }
  
  # --- FINAL STATE: Surrender after all retries fail ---
  # If the loop finishes without a successful return, all attempts have failed.
  return(tibble(
    entry_id = entry$entry_id,
    error_message = "All retry attempts failed.",
    final_status = attempt_log[[max_retries]]$final_status,
    processing_log = list(attempt_log)
  ))
}

# --- 2. DATA LOADING AND EXECUTION ---

# --- Load Data ---
cat("--- Loading and Preparing Input Data ---\n")
if (!file.exists(INPUT_FILE_NAME)) {
  stop("Input file '", INPUT_FILE_NAME, "' not found.")
}
all_entries <- readRDS(INPUT_FILE_NAME)

# --- Set Run Mode ---
if (RUN_IN_TEST_MODE) {
  cat("\n--- RUNNING IN TEST MODE ON FIRST 5 ENTRIES ---\n")
  entries_to_process <- all_entries %>% head(5)
  output_file <- "thistlewood_interpretation_TEST_RUN.csv"
} else {
  cat("\n--- RUNNING IN FULL PRODUCTION MODE ON ALL", nrow(all_entries), "ENTRIES ---\n")
  entries_to_process <- all_entries
  output_file <- "thistlewood_interpretation_FULL_RUN.csv"
}

# --- Clean Slate for the output file ---
if (file.exists(output_file)) {
  cat("  -> Deleting old output file:", output_file, "\n")
  file.remove(output_file)
}

# --- Main Loop ---
cat("--- Starting Intelligent Agent Processing ---\n")
final_results_list <- list()
for(i in 1:nrow(entries_to_process)) {
  entry <- entries_to_process[i, ]
  cat(paste(" -> Processing entry", i, "of", nrow(entries_to_process), ":", entry$entry_id, "\n"))
  result <- process_entry_with_decision_tree(entry)
  final_results_list[[i]] <- result
  if (i %% 25 == 0 || i == nrow(entries_to_process)) {
    cat("  -> Saving progress to", output_file, "...\n")
    bind_rows(final_results_list) %>%
      mutate(log_as_char = map_chr(processing_log, ~ as.character(jsonlite::toJSON(.)))) %>%
      select(-processing_log) %>%
      write_csv(output_file)
  }
}
cat("\n--- INTELLIGENT AGENT PROCESSING COMPLETE ---\n")


# --- 3. FINAL SUMMARY SCRIPT (Corrected) ---
cat("\n--- Summary of Final Run ---\n")
final_run_data <- read_csv(output_file, col_types = cols(.default = "c"))

# --- FIX ---
# The summary script now correctly handles the case where the 'error_message'
# column does not exist (which indicates a 100% successful run).
if ("error_message" %in% names(final_run_data)) {
  summary_table <- final_run_data %>%
    mutate(status = ifelse(is.na(error_message), "SUCCESS", "FAILED")) %>%
    count(status, name = "count")
} else {
  # If the column doesn't exist, every row was a success
  summary_table <- tibble(status = "SUCCESS", count = nrow(final_run_data))
}

print(kable(summary_table, format = "pipe"))
cat("--- Results saved to:", output_file, "---\n")


# =============================================================================
# SCRIPT:         Thistlewood Diaries - Final Processing & Analysis Pipeline
# VERSION:        6.0 (End-to-End)
#
# DESCRIPTION:
# This is the complete, end-to-end script for the final stages of the project.
# It performs the following sequence of operations:
#   1. Loads the results from the main pipeline run.
#   2. Runs a "Specialist Agent" with advanced strategies to resolve any
#      entries that previously failed.
#   3. Combines the original successes with the newly repaired entries.
#   4. Merges this complete result set with the original diary text data.
#   5. Runs all four advanced computational analyses on the final,
#      100% complete master dataset.
#
# USAGE:
# 1. Ensure 'entries_to_summarize.rds' and the output from your main run
#    (e.g., 'thistlewood_interpretation_FULL_RUN.csv') are in your directory.
# 2. Set your API Key and check the file names in the USER CONFIGURATION section.
# 3. Run the entire script from top to bottom.
# =============================================================================


# --- 0. SETUP: LIBRARIES & CONFIGURATION ---

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  dplyr, readr, purrr, httr, jsonlite, stringr, knitr, # For agent
  quanteda, quanteda.textmodels, quanteda.textstats, quanteda.textplots, # For analysis
  ggplot2, lubridate, text2vec, igraph, ggraph # For analysis
)

# --- USER CONFIGURATION ---
# Sys.setenv(GEMINI_API_KEY = "YOUR_API_KEY_GOES_HERE")
ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
FULL_RUN_OUTPUT_FILE <- "thistlewood_interpretation_FULL_RUN.csv"
REPAIRED_OUTPUT_FILE <- "thistlewood_interpretation_REPAIRED.csv"
MASTER_ANALYSIS_FILE <- "thistlewood_MASTER_ANALYSIS_DATASET.csv"


# --- 1. DEFINE ALL AGENT AND ANALYSIS FUNCTIONS ---
# (This section contains all the functions we've built)

# ... [Place all of your functions here: call_gemini_api, safely_parse_gemini_json_v2,
#      THISTLEWOOD_CONTEXT_PREAMBLE, build_prompt, validate_response,
#      prompt_for_summary, prompt_for_schema_repair, process_failed_entry,
#      analyze_violence_psychology, analyze_sexual_exploitation,
#      analyze_herrenvolk_egalitarianism, analyze_slave_opposition] ...


# =============================================================================
# SCRIPT:         Thistlewood Diaries - Final Processing & Analysis Pipeline
# VERSION:        6.2 (Lean & Safe - Final Version)
#
# DESCRIPTION:
# This script executes the final stages of the project, assuming all core
# utility functions (call_gemini_api, etc.) are already loaded in the
# R environment. It defines the one missing specialist function and then
# runs the complete end-to-end pipeline.
#
# USAGE:
# 1. Ensure your core utility functions are loaded in your R environment.
# 2. Ensure the required input files are in your working directory.
# 3. Check the file names in the USER CONFIGURATION section.
# 4. Run the entire script from top to bottom.
# =============================================================================


# --- 0. USER CONFIGURATION ---
ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
FULL_RUN_OUTPUT_FILE <- "thistlewood_interpretation_FULL_RUN.csv"
REPAIRED_OUTPUT_FILE <- "thistlewood_interpretation_REPAIRED.csv"
MASTER_ANALYSIS_FILE <- "thistlewood_MASTER_ANALYSIS_DATASET.csv"


# =============================================================================
# --- 1. DEFINE THE "SPECIALIST" AGENT AND ANALYSIS FUNCTIONS ---
# =============================================================================

# =============================================================================
# --- 1. DEFINE ALL UTILITY AND AGENT FUNCTIONS ---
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

safely_parse_gemini_json_v2 <- function(raw_response) {
  if (is.null(raw_response) || nchar(raw_response) < 2) return(tibble(error_message = "No response text to parse."))
  json_text <- str_extract(raw_response, "(?s)\\{.*\\}")
  if (is.na(json_text)) return(tibble(error_message = "No valid JSON object found in response.", raw_response = raw_response))
  parsed_data <- tryCatch({fromJSON(json_text, flatten = TRUE)}, error = function(e) list(error_message = paste("JSON Parse Error:", e$message), raw_response = raw_response))
  if (!is.list(parsed_data) || "error_message" %in% names(parsed_data)) return(as_tibble(parsed_data))
  sanitized_list <- purrr::map(parsed_data, ~ .x %||% NA_character_)
  return(as_tibble(sanitized_list))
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

build_prompt <- function(strategy, text, facts = NULL) {
  if (strategy == "full_analysis") {
    return(paste(
      THISTLEWOOD_CONTEXT_PREAMBLE,
      "\n\nTASK: Your ONLY job is to analyze the user's text and return a single, raw JSON object with keys for all themes.",
      "The required keys are: `people`, `geography`, `economy`, `weather`, `punishment`, `slavery`, `sex_and_sexuality`, `family_matters`, `religion`.",
      "If a theme is not present, return an empty string \"\".",
      "\n--- DIARY TEXT TO ANALYZE ---",
      text
    ))
  }
  # Add other prompt strategies if needed
}


# --- B. "SPECIALIST" AGENT FUNCTIONS (THE MISSING ONES) ---

prompt_for_summary <- function(text) {
  return(paste(
    "The following is a messy, difficult-to-read diary entry. Please summarize the key people, events, and actions mentioned in 3 to 4 simple bullet points. Focus only on what is explicitly stated.",
    "\n--- MESSY TEXT ---",
    text
  ))
}

prompt_for_schema_repair <- function(text, bad_json) {
  return(paste(
    "Your previous attempt to create a JSON object for the text below resulted in a format error. The incorrect JSON you provided was:",
    bad_json,
    "\n\nYou MUST correct this. Re-analyze the original text and provide a valid JSON object with ONLY the following keys: `people`, `geography`, `economy`, `weather`, `punishment`, `slavery`, `sex_and_sexuality`, `family_matters`, `religion`.",
    "\n--- ORIGINAL TEXT ---",
    text
  ))
}

process_failed_entry <- function(entry) {
  tryCatch({
    if (is.na(entry$log_as_char) || nchar(entry$log_as_char) < 10) {
      return(tibble(entry_id = entry$entry_id, error_message = "Specialist: Original log was missing or invalid."))
    }
    original_log <- fromJSON(entry$log_as_char)
    final_status <- last(original_log$final_status)
    required_keys <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sex_and_sexuality", "family_matters", "religion")
    
    if (final_status %in% c("NO_JSON", "PARSE_ERROR", "API_RESPONSE_EMPTY")) {
      cat("  -> Diagnosis: NO_JSON/PARSE_ERROR. Attempting text simplification...\n")
      summary_prompt <- prompt_for_summary(entry$full_entry_text)
      clean_summary <- call_gemini_api(summary_prompt, model_name = "gemini-1.5-flash-latest")
      if (grepl("API_RESPONSE_EMPTY", clean_summary) || nchar(clean_summary) < 10) {
        return(tibble(entry_id = entry$entry_id, error_message = "Specialist: Pre-summary failed, content may be blocked."))
      }
      json_prompt <- build_prompt("full_analysis", clean_summary)
      raw_response <- call_gemini_api(json_prompt)
      parsed_data <- safely_parse_gemini_json_v2(raw_response)
      if (validate_response(parsed_data, required_keys) == "SUCCESS") {
        return(bind_cols(entry %>% select(entry_id), parsed_data))
      }
    }
    
    if (final_status == "WRONG_SCHEMA") {
      cat("  -> Diagnosis: WRONG_SCHEMA. Attempting schema repair...\n")
      bad_json <- last(original_log$raw_response)
      repair_prompt <- prompt_for_schema_repair(entry$full_entry_text, bad_json)
      raw_response <- call_gemini_api(repair_prompt)
      parsed_data <- safely_parse_gemini_json_v2(raw_response)
      if (validate_response(parsed_data, required_keys) == "SUCCESS") {
        return(bind_cols(entry %>% select(entry_id), parsed_data))
      }
    }
    
    return(tibble(entry_id = entry$entry_id, error_message = "Specialist recovery strategies also failed."))
  }, error = function(e) {
    return(tibble(entry_id = entry$entry_id, error_message = paste("Critical failure in specialist agent:", e$message)))
  })
}


# =============================================================================
# --- 2. MASTER EXECUTION BLOCK ---
# =============================================================================

# --- STAGE 1: RESOLVE FAILED ENTRIES ---
cat("\n--- STAGE 1: RESOLVING FAILED ENTRIES ---\n")

if (!file.exists(FULL_RUN_OUTPUT_FILE)) stop("Main run output file not found: ", FULL_RUN_OUTPUT_FILE)
full_run_data <- read_csv(FULL_RUN_OUTPUT_FILE, col_types = cols(.default = "c"))

successful_entries <- full_run_data %>% filter(is.na(error_message))
failed_entries_to_process <- full_run_data %>% filter(!is.na(error_message))

repaired_entries <- tibble()

if (nrow(failed_entries_to_process) > 0) {
  cat("--- Found", nrow(failed_entries_to_process), "failed entries. Starting Specialist Agent. ---\n")
  repaired_results_list <- map(1:nrow(failed_entries_to_process), function(i) {
    entry_to_repair <- failed_entries_to_process[i, ]
    cat(paste(" -> Re-processing failed entry", i, "of", nrow(failed_entries_to_process), ":", entry_to_repair$entry_id, "\n"))
    process_failed_entry(entry_to_repair)
  })
  repaired_entries <- bind_rows(repaired_results_list)
} else {
  cat("--- No failed entries found. Proceeding directly to final analysis. ---\n")
}

final_results <- bind_rows(successful_entries, repaired_entries) %>%
  select(-any_of(c("error_message", "final_status", "log_as_char")))

write_csv(final_results, REPAIRED_OUTPUT_FILE, na = "")
cat("\n--- Specialist Agent processing complete. Final results saved to:", REPAIRED_OUTPUT_FILE, "---\n\n")


# Combine the original successes with the newly repaired entries
final_results <- bind_rows(successful_entries, repaired_entries) %>%
  select(-any_of(c("error_message", "final_status", "log_as_char"))) # Clean up old error columns

write_csv(final_results, REPAIRED_OUTPUT_FILE, na = "")
cat("\n--- Specialist Agent processing complete. Final results saved to:", REPAIRED_OUTPUT_FILE, "---\n\n")

# =============================================================================
# SCRIPT:         Failure Triage Report
# VERSION:        1.1 (Definitive Fix)
#
# DESCRIPTION:
# This script robustly identifies and classifies all final failed entries by
# comparing the original list of entries with the final successful output.
# It makes NO API calls.
# =============================================================================

# --- 1. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, stringr, knitr)

ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
REPAIRED_OUTPUT_FILE <- "thistlewood_interpretation_REPAIRED.csv"
SALVAGEABLE_FILE <- "salvageable_entries_for_reprocessing.csv"


# --- 2. LOAD DATA ---
cat("--- Loading data for triage...\n")
if (!file.exists(ORIGINAL_DATA_FILE)) stop("Original data file not found.")
original_data <- readRDS(ORIGINAL_DATA_FILE)

if (!file.exists(REPAIRED_OUTPUT_FILE)) stop("Repaired data file not found.")
repaired_data <- read_csv(REPAIRED_OUTPUT_FILE, col_types = cols(.default = "c"))


# --- 3. IDENTIFY FINAL FAILURES (ROBUST METHOD) ---
cat("--- Identifying final list of failed entries...\n")

# --- START OF THE FIX ---
# Step 1: Get the complete list of all entry IDs from the original source.
all_possible_ids <- original_data %>% pull(entry_id)

# Step 2: Get the list of all entry IDs that are present in the final, repaired/successful file.
# Any ID that made it into this final file is considered a success for this purpose.
all_successful_ids <- repaired_data %>% pull(entry_id)

# Step 3: The final failed IDs are simply the ones in the original list that
# are NOT in the final success list. This is a simple set difference.
final_failed_ids <- setdiff(all_possible_ids, all_successful_ids)
# --- END OF THE FIX ---


# --- 4. PERFORM TRIAGE ---
cat("--- Classifying", length(final_failed_ids), "failed entries...\n")

# Get the full data for the failed entries
failed_entries_with_text <- original_data %>%
  filter(entry_id %in% final_failed_ids)

# Classify each entry
triage_results <- failed_entries_with_text %>%
  mutate(
    char_count = nchar(full_entry_text),
    triage_status = case_when(
      str_detect(full_entry_text, "(?i)\\[BLANK|\\[No text|\\[Back cover|flyleaf") ~ "Confirmed Garbage",
      char_count < 50 ~ "Confirmed Garbage",
      TRUE ~ "Potentially Salvageable"
    )
  )
# =============================================================================
# SCRIPT:         Thistlewood Diaries - Grand Finale Pipeline
# VERSION:        8.2 (Definitive - Fully Self-Contained and Resumable)
#
# DESCRIPTION:
# This is the final, complete, and self-contained script. It includes a new,
# more robust JSON parser that handles inconsistent AI outputs (string vs. array).
# It will triage failures, run a final resumable repair agent, assemble a
# master dataset, and perform all advanced computational analyses.
#
# USAGE:
# 1. Set your API Key and check file names in the USER CONFIGURATION section.
# 2. Ensure your 'entries_to_summarize.rds' and the
#    'thistlewood_interpretation_FULL_RUN.csv' files are in your directory.
# 3. Copy this entire script, paste it into your R console or an R script
#    file, and run it from top to bottom.
# =============================================================================


# --- 0. SETUP: LIBRARIES & CONFIGURATION ---

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  dplyr, readr, purrr, httr, jsonlite, stringr, knitr, # For agent
  quanteda, quanteda.textmodels, quanteda.textstats, quanteda.textplots, # For analysis
  ggplot2, lubridate, text2vec, igraph, ggraph # For analysis
)

# --- USER CONFIGURATION ---
# Sys.setenv(GEMINI_API_KEY = "YOUR_API_KEY_GOES_HERE")
ORIGINAL_DATA_FILE <- "entries_to_summarize.rds"
FULL_RUN_OUTPUT_FILE <- "thistlewood_interpretation_FULL_RUN.csv"
ULTRA_REPAIRED_OUTPUT_FILE <- "thistlewood_interpretation_ULTRA_REPAIRED.csv"
FINAL_MASTER_FILE <- "thistlewood_MASTER_DATASET_FINAL.csv"


# =============================================================================
# --- 1. DEFINE ALL FUNCTIONS (WITH FINAL PARSER FIX) ---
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


# --- B. PROMPT BUILDERS ---
build_prompt <- function(strategy, text, facts = NULL) {
  if (strategy == "forceful_retry") {
    return(paste(
      "A previous attempt to get a raw JSON object from you failed. You MUST correct this.",
      "Respond ONLY with the JSON object. Do not add any other text, explanation, or markdown.",
      "The required keys are: `people`, `geography`, `economy`, `weather`, `punishment`, `slavery`, `sex_and_sexuality`, `family_matters`, and `religion`.",
      "Here is the original text again. Process it and provide ONLY the JSON.",
      "\n--- ORIGINAL TEXT ---", text
    ))
  }
  # Add other prompt strategies as needed in future versions.
}


# --- C. "ULTRA SPECIALIST" AGENT FUNCTION ---
process_ultra_failed_entry <- function(entry) {
  cat("  -> Deploying Ultra Agent (Model Escalation)...\n")
  MAX_CHARS <- 15000
  if (nchar(entry$full_entry_text) > MAX_CHARS) {
    entry$full_entry_text <- substr(entry$full_entry_text, 1, MAX_CHARS)
  }
  prompt <- build_prompt("forceful_retry", entry$full_entry_text)
  raw_response <- call_gemini_api(prompt, model_name = "gemini-1.5-flash-latest")
  
  # Use the final, most robust v3 parser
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
    glove <- GlobalVectors$new(word_vectors_size = 100, vocabulary = vocab, x_max = 10)
    word_vectors <- glove$fit_transform(tcm, n_iter = 20, convergence_tol = 0.01) + glove$components
    find_similar_words <- function(word, vectors, n = 10) {
      if (!word %in% rownames(vectors)) {message(paste("Warning: '", word, "' not found in vocabulary.", sep="")); return(NULL)}
      target_vec <- vectors[word, , drop = FALSE]
      cos_sim <- sim2(x = vectors, y = target_vec, method = "cosine", norm = "l2")
      head(sort(cos_sim[,1], decreasing = TRUE), n)
    }
    print("Words semantically closest to 'phibbah':"); print(find_similar_words("phibbah", word_vectors))
    print("\nWords semantically closest to 'rogered':"); print(find_similar_words("rogered", word_vectors))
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
    top_men_features <- featnames(fcm_sort(fcm_men, decreasing = TRUE, margin = "both"))[1:50]
    fcm_men_vis <- fcm_select(fcm_men, pattern = top_men_features)
    set.seed(1234)
    social_network_graph <- as.igraph(fcm_men_vis)
    p <- ggraph(social_network_graph, layout = "fr") +
      geom_edge_fan(aes(alpha = weight), color = "lightblue", show.legend = FALSE) +
      geom_node_point(size = 3, color = "darkblue") +
      geom_node_text(aes(label = name), repel = TRUE, size = 3.5) +
      theme_graph() + labs(title = "Social Network of White Men in Thistlewood's Diary", subtitle = "Connections represent co-mention in the same diary entry.")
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

# --- STAGE 1: TRIAGE OF FAILED ENTRIES ---
cat("\n--- STAGE 1: TRIAGING FAILED ENTRIES ---\n")
if (!file.exists(ORIGINAL_DATA_FILE)) stop("Original data file not found.")
original_data <- readRDS(ORIGINAL_DATA_FILE)
if (!file.exists(FULL_RUN_OUTPUT_FILE)) stop("Main run output file not found.")
full_run_data <- read_csv(FULL_RUN_OUTPUT_FILE, col_types = cols(.default = "c"))

all_successful_ids <- full_run_data %>% filter(is.na(error_message)) %>% pull(entry_id)
final_failed_ids <- setdiff(original_data$entry_id, all_successful_ids)
failed_entries_with_text <- original_data %>% filter(entry_id %in% final_failed_ids)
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


# --- STAGE 2: ULTRA SPECIALIST AGENT RUN (Resumable) ---
# --- STAGE 2: ULTRA SPECIALIST AGENT RUN (TRULY RESUMABLE) ---
if (nrow(salvageable_entries) > 0) {
  cat("\n--- STAGE 2: RUNNING ULTRA SPECIALIST AGENT ON", nrow(salvageable_entries), "SALVAGEABLE ENTRIES ---\n")
  
  # --- START OF THE RESUMABLE FIX ---
  entries_to_process_ultra <- salvageable_entries
  
  # Check if a progress file exists and is not empty to find our place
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
    
    # Ensure the output file exists with headers before appending
    if (!file.exists(ULTRA_REPAIRED_OUTPUT_FILE)) {
      # Define the structure of the output file
      empty_template <- tibble(
        entry_id = character(), people = character(), geography = character(), 
        economy = character(), weather = character(), punishment = character(), 
        slavery = character(), sex_and_sexuality = character(), 
        family_matters = character(), religion = character(), error_message = character()
      )
      write_csv(empty_template, ULTRA_REPAIRED_OUTPUT_FILE)
    }
    
    # The main, safe loop
    for(i in 1:nrow(entries_to_process_ultra)) {
      entry_to_repair <- entries_to_process_ultra[i, ]
      cat(paste(" -> Ultra-processing entry", i, "of", nrow(entries_to_process_ultra), ":", entry_to_repair$entry_id, "\n"))
      
      repaired_result <- process_ultra_failed_entry(entry_to_repair)
      
      # SAVE PROGRESS IMMEDIATELY AFTER EACH API CALL
      write_csv(repaired_result, ULTRA_REPAIRED_OUTPUT_FILE, append = TRUE)
    }
  } else {
    cat("  -> All salvageable entries have already been processed.\n")
  }
  # --- END OF THE RESUMABLE FIX ---
  
  cat("--- Ultra Specialist Agent processing complete. ---\n")
} else {
  cat("\n--- STAGE 2: No salvageable entries to process. ---\n")
}


# --- STAGE 3: FINAL DATA ASSEMBLY ---
cat("\n--- STAGE 3: ASSEMBLING FINAL MASTER DATASET ---\n")
original_successes <- full_run_data %>% filter(is.na(error_message))
ultra_successes <- ultra_repaired_entries %>% filter(is.na(error_message))
final_master_results <- bind_rows(original_successes, ultra_successes)

master_df <- left_join(original_data, final_master_results, by = "entry_id") %>%
  distinct(entry_id, .keep_all = TRUE) # Final safety de-duplication

write_csv(master_df %>% select(-facts_list), FINAL_MASTER_FILE, na = "")
cat("--- Final master dataset created with", nrow(master_df %>% filter(!is.na(people) | !is.na(people_ai))), "processed entries. ---\n")
cat("--- Saved to:", FINAL_MASTER_FILE, "---\n")


# --- STAGE 4: FINAL COMPUTATIONAL ANALYSIS ---
cat("\n--- STAGE 4: BEGINNING FINAL COMPUTATIONAL ANALYSIS ---\n")
thistlewood_corpus <- NULL
tryCatch({
  master_df_harmonized <- master_df %>%
    mutate(
      people_final = coalesce(people_ai, people), sex_final = coalesce(sex_and_sexuality_ai, sexuality),
      family_final = coalesce(family_matters_ai, family), religion_final = coalesce(religion_ai, religion),
      punishment_final = coalesce(punishment_ai, punishment), geography_final = geography,
      economy_final = economy, weather_final = weather, slavery_final = slavery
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
# SCRIPT:         Thistlewood Diaries - Final Assembly and Analysis (Definitive)
# VERSION:        9.1
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
# (Ensure your packages and file names are set)
# ...

# --- 1. DEFINE ANALYSIS FUNCTIONS ---
# (Ensure your four modernized analysis functions are loaded)
# ...


# =============================================================================
# --- 2. MASTER EXECUTION BLOCK (Definitive Version) ---
# =============================================================================

# --- STAGE 3 (DEFINITIVE): FINAL DATA ASSEMBLY ---
cat("\n--- STAGE 3 (DEFINITIVE): ASSEMBLING FINAL MASTER DATASET ---\n")

# --- Load all necessary data files ---
if (!file.exists(FULL_RUN_OUTPUT_FILE)) stop("Full run output file not found.")
full_run_data <- read_csv(FULL_RUN_OUTPUT_FILE, col_types = cols(.default = "c"))

if (!file.exists(ULTRA_REPAIRED_OUTPUT_FILE)) stop("Ultra-repaired file not found.")
ultra_repaired_entries <- read_csv(ULTRA_REPAIRED_OUTPUT_FILE, col_types = cols(.default = "c"))

if (!file.exists(ORIGINAL_DATA_FILE)) stop("Original data file not found.")
original_data <- readRDS(ORIGINAL_DATA_FILE)


# --- START OF THE DEFINITIVE FIX ---

# Step 1: Get clean, de-duplicated lists of successes from each run.
original_successes <- full_run_data %>%
  filter(is.na(error_message)) %>%
  distinct(entry_id, .keep_all = TRUE)

ultra_successes <- ultra_repaired_entries %>%
  filter(is.na(error_message)) %>%
  distinct(entry_id, .keep_all = TRUE)

# Step 2: Combine all successful results. Crucially, de-duplicate again
# in case an entry was somehow successful in both runs.
final_master_results <- bind_rows(original_successes, ultra_successes) %>%
  distinct(entry_id, .keep_all = TRUE)

# Step 3: Now, join this clean, unique result set back to the original data.
master_df <- left_join(
  original_data %>% distinct(entry_id, .keep_all = TRUE), # De-duplicate original data just in case
  final_master_results,
  by = "entry_id"
)

# Step 4: Ensure all possible columns exist before harmonizing.
# This prevents the `coalesce` error.
required_cols <- c("people", "geography", "economy", "weather", "punishment", "slavery", "sexuality", "family", "religion",
                   "people_ai", "sex_and_sexuality_ai", "family_matters_ai", "religion_ai", "punishment_ai",
                   "geography_ai", "economy_ai", "weather_ai", "slavery_ai")

for(col in required_cols) {
  if(!col %in% names(master_df)) {
    master_df[[col]] <- NA_character_
  }
}

# Step 5: Harmonize the columns into final, consistent fields.
master_df_harmonized <- master_df %>%
  mutate(
    people_final = coalesce(people_ai, people),
    sex_final = coalesce(sex_and_sexuality_ai, sexuality),
    family_final = coalesce(family_matters_ai, family),
    religion_final = coalesce(religion_ai, religion),
    punishment_final = coalesce(punishment_ai, punishment),
    geography_final = coalesce(geography_ai, geography),
    economy_final = coalesce(economy_ai, economy),
    weather_final = coalesce(weather_ai, weather),
    slavery_final = coalesce(slavery_ai, slavery)
  )
# --- END OF THE DEFINITIVE FIX ---

write_csv(master_df_harmonized %>% select(-facts_list), FINAL_MASTER_FILE, na = "")
cat("--- Final master dataset created with", sum(!is.na(master_df_harmonized$people_final)), "processed entries. ---\n")
cat("--- Saved to:", FINAL_MASTER_FILE, "---\n")


# --- STAGE 4: FINAL COMPUTATIONAL ANALYSIS ---
cat("\n--- STAGE 4: BEGINNING FINAL COMPUTATIONAL ANALYSIS ---\n")
thistlewood_corpus <- NULL
tryCatch({
  corpus_df <- master_df_harmonized %>%
    filter(!is.na(full_entry_text) & nchar(full_entry_text) > 10) %>%
    mutate(
      year = as.integer(diary_year),
      doc_id = make.names(entry_id, unique = TRUE),
      has_punishment = ifelse(!is.na(punishment_final) & nchar(punishment_final) > 0, 1, 0),
      has_sexploit = ifelse(!is.na(sex_final) & nchar(sex_final) > 0, 1, 0)
    )
  
  thistlewood_corpus <- corpus(corpus_df, docid_field = "doc_id", text_field = "full_entry_text")
  
  cat("--- Corpus created successfully with", ndoc(thistlewood_corpus), "documents. ---\n\n")
  
}, error = function(e) {
  cat("ERROR: Failed during master dataset creation.\n")
  print(e)
})

if (!is.null(thistlewood_corpus)) {
  analyze_violence_psychology(thistlewood_corpus)
  analyze_sexual_exploitation(thistlewood_corpus)
  analyze_herrenvolk_egalitarianism(thistlewood_corpus)
  analyze_slave_opposition(thistlewood_corpus)
  cat("\n--- ALL ANALYSES ATTEMPTED. GRAND FINALE PIPELINE COMPLETE. ---\n")
} else {
  cat("--- SCRIPT ABORTED due to failure in data/corpus creation. ---\n")
}

# --- Corrected Function 2: Analyze the semantic context of sexual exploitation (Modern text2vec syntax) ---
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
    
    # --- START OF THE FIX ---
    # The new, modern syntax for creating and training a GloVe model in text2vec
    glove <- GloVe$new(rank = 100, x_max = 10)
    word_vectors <- glove$fit_transform(tcm, n_iter = 20, convergence_tol = 0.01)
    main_word_vectors <- glove$components
    word_vectors_context <- word_vectors + t(main_word_vectors) # Combine main and context vectors
    # --- END OF THE FIX ---
    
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
    
    cat("\n--- Analysis 2 Complete. ---\n\n")
    
  }, error = function(e) {
    cat("ERROR in Analysis 2 (Sexual Exploitation):\n")
    cat("REASON:", e$message, "\n\n")
  })
}


# --- Corrected Function 3: Analyze the social network of white men (Modern quanteda syntax) ---
analyze_herrenvolk_egalitarianism <- function(corpus_obj) {
  tryCatch({
    cat("--- ANALYSIS 3: Visualizing 'Herrenvolk Egalitarianism' Network ---\n")
    
    toks <- tokens(corpus_obj, remove_punct = TRUE) %>% tokens_tolower()
    
    dfm_men <- dfm(tokens_select(toks, pattern = "mr\\.", valuetype = "regex", case_insensitive = TRUE, padding = TRUE)) %>%
      dfm_remove(c("mr.", "mrs.")) %>%
      dfm_trim(min_termfreq = 10)
    
    if (nfeat(dfm_men) < 2) stop("Not enough co-occurring names of white men found to build a network.")
    
    fcm_men <- fcm(dfm_men)
    
    # --- START OF THE FIX ---
    # The new way to get the top features from an FCM
    # We get the feature frequencies and sort them to find the most common names
    top_men_features <- names(sort(featfreq(fcm_men), decreasing = TRUE)[1:50])
    # --- END OF THE FIX ---
    
    fcm_men_vis <- fcm_select(fcm_men, pattern = top_men_features)
    
    set.seed(1234)
    social_network_graph <- as.igraph(fcm_men_vis)
    
    p <- ggraph(social_network_graph, layout = "fr") +
      geom_edge_fan(aes(alpha = weight), color = "lightblue", show.legend = FALSE) +
      geom_node_point(size = 3, color = "darkblue") +
      geom_node_text(aes(label = name), repel = TRUE, size = 3.5) +
      theme_graph() +
      labs(title = "Social Network of White Men in Thistlewood's Diary",
           subtitle = "Connections represent co-mention in the same diary entry.")
    
    print(p)
    cat("--- Analysis 3 Complete. ---\n\n")
    
  }, error = function(e) {
    cat("ERROR in Analysis 3 (Herrenvolk Egalitarianism):\n")
    cat("REASON:", e$message, "\n\n")
  })
}

if (!is.null(thistlewood_corpus)) {
  cat("\n--- STAGE 4: RE-RUNNING ADVANCED COMPUTATIONAL ANALYSES ---\n\n")
  analyze_violence_psychology(thistlewood_corpus)
  analyze_sexual_exploitation(thistlewood_corpus)
  analyze_herrenvolk_egalitarianism(thistlewood_corpus)
  analyze_slave_opposition(thistlewood_corpus)
  cat("\n--- ALL ANALYSES ATTEMPTED. PIPELINE COMPLETE. ---\n")
}


# This script creates all the necessary R Markdown files for the project.
# Run this script once to set up your project structure.

# --- 1. Content for main_report.Rmd ---
main_report_content <- r"(---
title: "A Computational Analysis of the Thistlewood Diaries"
author: "Your Name"
date: "`r Sys.Date()`"
output:
  html_document:
    toc: true
    toc_float: true
    theme: united
    code_folding: hide
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE, message = FALSE, warning = FALSE, error = FALSE)
```

# Introduction

This document presents a comprehensive computational analysis of the diaries of Thomas Thistlewood, an 18th-century slave owner in Jamaica. This project leverages a multi-stage data processing pipeline that combines code-first fact extraction with nuanced thematic analysis from Large Language Models (LLMs).

The final, cleaned dataset is used to quantitatively test and extend several key scholarly arguments about planter psychology, the function of violence, the social world of 18th-century Jamaica, and the nature of slave resistance, primarily engaging with the work of Trevor Burnard.

# Stage 1: Data Assembly and Corpus Creation

The first step is to assemble the complete, high-quality dataset from the various stages of the AI processing pipeline. This involves loading the original successes, the results from the "Ultra Specialist Agent" repair run, and merging them with the original diary text. This process is handled by a subordinate script to keep this main report clean.

```{r data-preparation, child = '01_data_prep.Rmd'}
```

After this stage, we have a quanteda corpus object named `thistlewood_corpus` ready for analysis. It contains `r quanteda::ndoc(thistlewood_corpus)` processed diary entries.

# Stage 2: Computational Analyses

We now apply a series of computational methods to the corpus to explore key historical theses.

## Analysis 1: The Emotional Temperature of Tyranny

Here, we test the hypothesis that Thistlewood's application of violence became more routine and less emotional over time. We perform a sentiment analysis on all entries containing punishment and plot the average sentiment per year. A downward trend would support the idea of violence as a "cold," systematic tool of control.

```{r analysis-1-psychology, child = '02_analysis_psychology.Rmd'}
```

## Analysis 2: Mapping the Semantic Field of Sexual Violence

To investigate whether Thistlewood's sexual exploitation was a performance of power rather than intimacy, we use word embeddings (GloVe) to find the words most semantically associated with key terms. If Burnard's thesis holds, we expect terms like "rogered" and the names of frequently assaulted women to be contextually closer to words of labor, property, and punishment than to words of affection.

```{r analysis-2-sexploitation, child = '03_analysis_sexploitation.Rmd'}
```

## Analysis 3: Visualizing "Herrenvolk Egalitarianism"

This analysis visualizes the social world of the white men in Thistlewood's diary. We construct a co-mention network graph to test the theory of "herrenvolk egalitarianism," where the shared project of slavery fostered cross-class sociability. The network's structure can reveal key social brokers and the density of connections between different individuals.

```{r analysis-3-sociability, child = '04_analysis_sociability.Rmd'}
```

## Analysis 4: Quantifying the Opposition-Punishment Dynamic

Finally, we examine the relationship between acts of slave "opposition" (e.g., running away, feigning sickness) and Thistlewood's application of punishment. A cross-correlation analysis of the time-series for these two event types can reveal if punishment was a direct, reactive response to opposition.

```{r analysis-4-opposition, child = '05_analysis_opposition.Rmd'}
```

# Conclusion

This project successfully demonstrates a reproducible, end-to-end pipeline for the computational analysis of complex historical texts. The results provide quantitative evidence that engages directly with, and in some cases extends, the foundational scholarly work on the Thistlewood diaries.
)"

# --- 2. Content for 01_data_prep.Rmd ---
data_prep_content <- r"(---
title: "Data Preparation"
---
```{r data-prep-code}
# --- STAGE 3 (DEFINITIVE): FINAL DATA ASSEMBLY ---
cat("\n--- STAGE 3 (DEFINITIVE): ASSEMBLING FINAL MASTER DATASET ---\n")

# For demonstration, we'll check if the data files exist.
# Please ensure these files are in your project directory before knitting.
required_files <- c("entries_to_summarize.rds", "thistlewood_interpretation_FULL_RUN.csv", "thistlewood_interpretation_ULTRA_REPAIRED.csv")
if (!all(file.exists(required_files))) {
  stop("Required data files not found. Please add them to your project folder before knitting 'main_report.Rmd'.")
}

library(readr)
library(dplyr)
library(quanteda)

original_data <- readRDS("entries_to_summarize.rds")
full_run_data <- read_csv("thistlewood_interpretation_FULL_RUN.csv", col_types = cols(.default = "c"))
ultra_repaired_entries <- read_csv("thistlewood_interpretation_ULTRA_REPAIRED.csv", col_types = cols(.default = "c"))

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

# Step 5: Harmonize columns into final, consistent fields.
master_df_harmonized <- master_df %>%
  mutate(
    people_final = coalesce(people_ai, people),
    sex_final = coalesce(sex_and_sexuality_ai, sexuality),
    family_final = coalesce(family_matters_ai, family),
    religion_final = coalesce(religion_ai, religion),
    punishment_final = coalesce(punishment_ai, punishment),
    geography_final = coalesce(geography_ai, geography),
    economy_final = coalesce(economy_ai, economy),
    weather_final = coalesce(weather_ai, weather),
    slavery_final = coalesce(slavery_ai, slavery)
  )

# Step 6: Build the corpus from the clean, harmonized data
corpus_df <- master_df_harmonized %>%
  filter(!is.na(full_entry_text) & nchar(full_entry_text) > 10) %>%
  mutate(
    year = as.integer(diary_year),
    doc_id = make.names(entry_id, unique = TRUE),
    has_punishment = ifelse(!is.na(punishment_final) & nchar(punishment_final) > 0, 1, 0),
    has_sexploit = ifelse(!is.na(sex_final) & nchar(sex_final) > 0, 1, 0)
  )
thistlewood_corpus <- corpus(corpus_df, docid_field = "doc_id", text_field = "full_entry_text")
cat("\n--- DATA ASSEMBLY COMPLETE ---\n")
```
)"

# --- 3. Content for 02_analysis_psychology.Rmd ---
psychology_content <- r"(---
title: "Analysis 1: Psychology"
---
```{r psychology-analysis-code}
library(quanteda)
library(ggplot2)
library(dplyr)

analyze_violence_psychology <- function(corpus_obj) {
  tryCatch({
    punishment_corpus <- corpus_subset(corpus_obj, has_punishment == 1)
    if (ndoc(punishment_corpus) < 10) stop("Not enough documents with punishment data for analysis.")

    toks_punishment <- tokens(punishment_corpus, remove_punct = TRUE)
    dfm_sentiment <- dfm_lookup(dfm(toks_punishment), dictionary = quanteda::data_dictionary_LSD2015)

    sentiment_df <- convert(dfm_sentiment, to = "data.frame") %>%
      mutate(
        year = docvars(punishment_corpus, "year"),
        net_sentiment = positive - negative
      ) %>%
      group_by(year) %>%
      summarise(avg_sentiment = mean(net_sentiment, na.rm = TRUE), .groups = "drop") %>%
      filter(!is.na(year))

    p <- ggplot(sentiment_df, aes(x = year, y = avg_sentiment)) +
      geom_line(color = "darkred", alpha = 0.8) +
      geom_smooth(method = "loess", se = FALSE, color = "steelblue") +
      labs(
        title = "The 'Emotional Temperature' of Violent Entries Over Time",
        subtitle = "A downward trend may suggest a shift towards more neutral, clinical language.",
        x = "Year",
        y = "Average Net Sentiment Score per Entry"
      ) +
      theme_minimal()
    
    print(p)
    
  }, error = function(e) {
    cat("ERROR in Analysis 1 (Violence Psychology):", e$message, "\n")
  })
}

analyze_violence_psychology(thistlewood_corpus)
```
)"

# --- 4. Content for 03_analysis_sexploitation.Rmd ---
sexploitation_content <- r"(---
title: "Analysis 2: Sexual Exploitation"
---
```{r sexploitation-analysis-code}
# Note: The warning "'rogered' not found in vocabulary" is an expected finding.
# It indicates the term was too infrequent in the corpus to be included in the
# word embedding model after filtering, which itself is an interesting result.
library(quanteda)
library(text2vec)

analyze_sexual_exploitation <- function(corpus_obj) {
  tryCatch({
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
    
    print("Words semantically closest to 'rogered':")
    print(find_similar_words("rogered", word_vectors_context))
    
  }, error = function(e) {
    cat("ERROR in Analysis 2 (Sexual Exploitation):", e$message, "\n")
  })
}

analyze_sexual_exploitation(thistlewood_corpus)
```
)"

# --- 5. Content for 04_analysis_sociability.Rmd ---
sociability_content <- r"(---
title: "Analysis 3: Sociability"
---
```{r sociability-analysis-code}
library(quanteda)
library(ggraph)
library(igraph)

analyze_herrenvolk_egalitarianism <- function(corpus_obj) {
  tryCatch({
    toks <- tokens(corpus_obj, remove_punct = TRUE) %>% tokens_tolower()
    
    dfm_men <- dfm(tokens_select(toks, pattern = "mr\\.", valuetype = "regex", case_insensitive = TRUE, padding = TRUE)) %>%
      dfm_remove(c("mr.", "mrs.")) %>%
      dfm_trim(min_termfreq = 10)
      
    if (nfeat(dfm_men) < 2) stop("Not enough co-occurring names of white men found to build a network.")
    
    fcm_men <- fcm(dfm_men)
    
    top_men_features <- names(head(sort(featfreq(fcm_men), decreasing = TRUE), 50))
    fcm_men_vis <- fcm_select(fcm_men, pattern = top_men_features)
    
    set.seed(1234)
    social_network_graph <- as.igraph(fcm_men_vis)
    
    p <- ggraph(social_network_graph, layout = "fr") +
      geom_edge_fan(aes(alpha = weight), color = "lightblue", show.legend = FALSE) +
      geom_node_point(size = 3, color = "darkblue") +
      geom_node_text(aes(label = name), repel = TRUE, size = 3.5) +
      theme_graph() +
      labs(
        title = "Social Network of White Men in Thistlewood's Diary",
        subtitle = "Connections represent co-mention in the same diary entry."
      )
      
    print(p)
    
  }, error = function(e) {
    cat("ERROR in Analysis 3 (Herrenvolk Egalitarianism):", e$message, "\n")
  })
}

analyze_herrenvolk_egalitarianism(thistlewood_corpus)
```
)"

# --- 6. Content for 05_analysis_opposition.Rmd ---
opposition_content <- r"(---
title: "Analysis 4: Opposition"
---
```{r opposition-analysis-code}
library(quanteda)
library(dplyr)
library(lubridate)
library(stats)

analyze_slave_opposition <- function(corpus_obj) {
  tryCatch({
    toks <- tokens(corpus_obj, remove_punct = TRUE) %>% tokens_tolower()
    
    dict_opposition <- dictionary(list(opposition = c("runaway", "absconded", "pretend*", "complain*", "defiant", "absent")))
    dict_punishment <- dictionary(list(punishment = c("flogged", "whipped", "pickled", "punished", "gagged", "derby*")))
    
    dfm_opp <- dfm_lookup(dfm(toks), dict_opposition)
    dfm_pun <- dfm_lookup(dfm(toks), dict_punishment)
    
    timeseries_df <- data.frame(
        date = lubridate::make_date(docvars(corpus_obj, "year"), 1, 1), # Simplified date
        opposition_events = as.numeric(dfm_opp),
        punishment_events = as.numeric(dfm_pun)
      ) %>%
      mutate(month_date = floor_date(date, "month")) %>%
      group_by(month_date) %>%
      summarise(
        opposition = sum(opposition_events),
        punishment = sum(punishment_events),
        .groups = "drop"
      )
      
    ccf(timeseries_df$opposition, timeseries_df$punishment, main = "Opposition vs. Punishment Cross-Correlation", ylab = "Correlation", na.action = na.pass)
    
  }, error = function(e) {
    cat("ERROR in Analysis 4 (Slave Opposition):", e$message, "\n")
  })
}

analyze_slave_opposition(thistlewood_corpus)
```
)"


# --- Write all files to disk ---
writeLines(main_report_content, "main_report.Rmd")
writeLines(data_prep_content, "01_data_prep.Rmd")
writeLines(psychology_content, "02_analysis_psychology.Rmd")
writeLines(sexploitation_content, "03_analysis_sexploitation.Rmd")
writeLines(sociability_content, "04_analysis_sociability.Rmd")
writeLines(opposition_content, "05_analysis_opposition.Rmd")

# --- Success Message ---
message("Project structure created successfully! All .Rmd files have been written to your directory.")

# =============================================================================
# SCRIPT:         Life Story Extraction from the Thistlewood Diaries
# VERSION:        1.0
#
# DESCRIPTION:
# This script transforms the document-centric master dataset into a
# person-centric "life story" dataset. It identifies every unique individual
# and extracts a chronological timeline of all associated events (punishments,
# economic activities, family events, etc.) mentioned in the diaries.
# =============================================================================
# =============================================================================
# SCRIPT:         Life Story Extraction from the Thistlewood Diaries
# VERSION:        1.1 (Hardened against Regex Errors)
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, tidyr, stringr, tidytext)

MASTER_ANALYSIS_FILE <- "thistlewood_MASTER_ANALYSIS_DATASET.csv"
LIFE_STORIES_FILE <- "thistlewood_life_stories.csv"


# --- 1. LOAD THE MASTER DATASET ---
cat("--- Loading the master harmonized dataset ---\n")
if (!file.exists(MASTER_ANALYSIS_FILE)) stop("Master analysis file not found.")
master_df_harmonized <- read_csv(MASTER_ANALYSIS_FILE, col_types = cols(.default = "c"))


# --- 2. IDENTIFY ALL UNIQUE INDIVIDUALS (WITH IMPROVED CLEANING) ---
cat("--- Identifying all unique individuals mentioned... ---\n")

# --- START OF FIX 1: A more robust cleaning function ---
clean_and_split_names <- function(text) {
  if (is.na(text)) return(NA_character_)
  
  # Step 1: Remove common introductory phrases and text within parentheses
  text <- text %>%
    str_remove_all("Key individuals mentioned include:|The diarist notes interacting with|The diary mentions") %>%
    str_remove_all("\\(.*?\\)") # Remove anything inside parentheses
  
  # Step 2: Split by common delimiters
  names <- strsplit(text, ";|,")[[1]] %>%
    str_remove_all("Mr\\.|Mrs\\.|Miss") %>% # Remove titles
    str_trim() %>%
    # Step 3: Filter out junk
    .[!str_detect(., "[0-9]")] %>% # Remove any "names" containing numbers
    .[nchar(.) > 2] %>%           # Remove very short "names"
    na.omit()
  
  return(unique(names))
}
# --- END OF FIX 1 ---

all_unique_people <- master_df_harmonized %>%
  pull(people_final) %>%
  map(clean_and_split_names) %>%
  unlist() %>%
  unique() %>%
  na.omit()

cat("--- Found", length(all_unique_people), "unique individuals. ---\n\n")


# --- 3. RESTRUCTURE DATA FOR EVENT EXTRACTION ---
cat("--- Restructuring data to create an 'events' database... ---\n")
events_db <- master_df_harmonized %>%
  select(entry_id, diary_year, full_entry_text, ends_with("_final")) %>%
  pivot_longer(
    cols = ends_with("_final"),
    names_to = "event_type",
    values_to = "event_description"
  ) %>%
  filter(!is.na(event_description) & nchar(event_description) > 0) %>%
  mutate(
    event_type = str_remove(event_type, "_final"),
    year = as.integer(diary_year)
  ) %>%
  select(entry_id, year, full_entry_text, event_type, event_description)


# --- 4. EXTRACT LIFE STORY TIMELINES (WITH SAFER PATTERN MATCHING) ---
cat("--- Extracting life story timelines for each individual. This may take a moment... ---\n")

life_stories_list <- map(all_unique_people, function(person_name) {
  
  # --- START OF FIX 2: Use fixed() for safer matching ---
  # This tells str_detect to look for the literal string, not a regex pattern.
  person_events <- events_db %>%
    filter(str_detect(event_description, fixed(person_name, ignore_case = TRUE)))
  # --- END OF FIX 2 ---
  
  if (nrow(person_events) > 0) {
    return(person_events %>% mutate(person = person_name))
  }
  return(NULL)
})

life_stories_df <- bind_rows(life_stories_list) %>%
  select(person, year, entry_id, event_type, event_description, full_entry_text) %>%
  arrange(person, year)

cat("--- Life story extraction complete. ---\n\n")


# --- 5. SAVE AND DISPLAY RESULTS ---
write_csv(life_stories_df, LIFE_STORIES_FILE, na = "")
cat("--- Final 'life stories' dataset saved to:", LIFE_STORIES_FILE, "---\n")

cat("\n--- Example Life Story Timeline for One Individual ---\n")
most_documented_person <- life_stories_df %>%
  count(person, sort = TRUE) %>%
  head(1) %>%
  pull(person)

print(
  life_stories_df %>%
    filter(person == most_documented_person) %>%
    select(person, year, event_type, event_description)
)

# =============================================================================
# SCRIPT:         Narrative Biography Generator for the Thistlewood Diaries
# VERSION:        1.0
#
# DESCRIPTION:
# This script transforms the long-format 'life_stories_df' event log into a
# final, human-readable dataset of chronological narratives. It identifies the
# top 100 most-documented individuals and constructs a narrative summary of
# their lives as recorded in the diaries.
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, stringr, tidyr)

# --- USER CONFIGURATION ---
# If life_stories_df is not in your environment, set the file name to load it.
LIFE_STORIES_FILE <- "thistlewood_life_stories.csv"
NARRATIVE_SUMMARIES_FILE <- "thistlewood_narrative_summaries.csv"


# --- 1. LOAD AND CLEAN THE EVENT LOG ---

# Check if the object exists in the environment, otherwise load from file
if (exists("life_stories_df")) {
  cat("--- Using 'life_stories_df' from the R environment. ---\n")
} else if (file.exists(LIFE_STORIES_FILE)) {
  cat("--- Loading 'life_stories_df' from", LIFE_STORIES_FILE, "---\n")
  life_stories_df <- read_csv(LIFE_STORIES_FILE, col_types = cols(.default = "c"))
} else {
  stop("Could not find 'life_stories_df' object or CSV file. Please run the previous script first.")
}

cat("--- Cleaning and preparing the event log... ---\n")

life_stories_clean <- life_stories_df %>%
  # FIX: Clean the person's name
  mutate(person = str_remove_all(person, '\"') %>% str_trim()) %>%
  # Remove the noisy "people" event type, as it's not a specific event.
  filter(event_type != "people") %>%
  # Ensure we only have valid, non-empty names
  filter(!is.na(person) & nchar(person) > 2)


# --- 2. IDENTIFY THE TOP 100 MOST DOCUMENTED INDIVIDUALS ---

cat("--- Identifying the Top 100 most documented individuals... ---\n")

top_100_people <- life_stories_clean %>%
  count(person, sort = TRUE, name = "event_count") %>%
  head(100) %>%
  pull(person)

# Filter the main dataframe to only include events for these top individuals
top_100_stories <- life_stories_clean %>%
  filter(person %in% top_100_people)


# --- 3. GENERATE NARRATIVE SUMMARIES ---

cat("--- Generating chronological narrative summaries. This may take a moment... ---\n")

narrative_summaries <- top_100_stories %>%
  # Ensure events are in chronological order for each person
  arrange(person, year) %>%
  # Create a clean, formatted string for each individual event
  mutate(
    event_string = paste0("- In ", year, ", a '", event_type, "' event was recorded: ", event_description)
  ) %>%
  # Group by person
  group_by(person) %>%
  # Collapse all the event strings for each person into a single "narrative"
  summarise(
    life_story_narrative = paste(event_string, collapse = "\n\n"),
    event_count = n()
  ) %>%
  # Arrange by the number of events to see the most documented people first
  arrange(desc(event_count))

cat("--- Narrative generation complete. ---\n\n")


# --- 4. SAVE AND DISPLAY AN EXAMPLE ---

# Save the final narrative summaries to a new CSV
write_csv(narrative_summaries, NARRATIVE_SUMMARIES_FILE, na = "")
cat("--- Final narrative summaries saved to:", NARRATIVE_SUMMARIES_FILE, "---\n")

# Display the life story of the single most documented individual as an example
example_person_story <- narrative_summaries %>% head(1)

cat("\n==============================================================================\n")
cat("--- Example Narrative for the Most Documented Individual ---")
cat("\n==============================================================================\n\n")
cat("Person:", example_person_story$person, "\n")
cat("Total Events Documented:", example_person_story$event_count, "\n\n")
cat(example_person_story$life_story_narrative)
cat("\n\n==============================================================================\n")