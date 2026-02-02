# =============================================================================
# SCRIPT:         Definitive Life Story Generator (Top Sentences Agent)
# VERSION:        8.1 (Final)
# =============================================================================

# --- 0. SETUP: LIBRARIES & CONFIGURATION ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, tidyr, stringr, tidytext, phonics, knitr, udpipe, httr, jsonlite, progressr, zoo, lubridate)

# --- USER CONFIGURATION ---
FINAL_MASTER_FILE <- "thistlewood_MASTER_DATASET_FINAL.csv"
LIFE_STORIES_FINAL_FILE <- "thistlewood_life_stories_FINAL_SUMMARIES.csv"
OLLAMA_MODEL_NAME <- "gemma:2b"
# ... (all other necessary configurations)


# =============================================================================
# --- 1. DEFINE ALL NECESSARY FUNCTIONS ---
# =============================================================================
# ... [udpipe setup, call_ollama_chat are the same] ...

# --- THE NEW, "TOP SENTENCES" PROMPT BUILDER ---
build_top_sentences_prompt <- function(person_name, top_sentences) {
  return(paste0(
    "<start_of_turn>user\n",
    "You are a historian and biographer. Your ONLY task is to synthesize the following key sentences from an 18th-century diary into a single, concise, one-paragraph biographical summary about an individual named '", person_name, "'.\n\n",
    "Do NOT invent any information. Base your summary ONLY on the sentences provided below. Write in a neutral, academic tone.\n\n",
    "--- KEY SENTENCES FOR ", person_name, " ---\n",
    top_sentences,
    "\n\n--- BIOGRAPHICAL SUMMARY PARAGRAPH ---\n",
    "<end_of_turn>\n<start_of_turn>model\n"
  ))
}


# =============================================================================
# --- 2. MASTER EXECUTION BLOCK ---
# =============================================================================

# --- START WITH A CLEAN SLATE ---
if (file.exists(LIFE_STORIES_FINAL_FILE)) {
  cat("--- Deleting old, potentially corrupt summary file to ensure a clean run. ---\n")
  file.remove(LIFE_STORIES_FINAL_FILE)
}

# --- STAGE 1, 2, 3: LOAD DATA, EXTRACT/STEM NAMES, BUILD EVENT DATABASE ---
# ... [These stages are the same, creating `all_sentences_events_dated` and `name_thesaurus`] ...

top_100_canonical_names <- name_thesaurus %>%
  count(canonical_name, sort = TRUE) %>%
  head(100) %>%
  pull(canonical_name)


# --- STAGE 4: "TOP SENTENCES" AGENT & GEMMA SUMMARY (DEFINITIVE) ---
cat("\n--- STAGE 4: Selecting Top Sentences and Generating Final Biographies ---\n")

# Use a standard for loop for robust saving
for (c_name in top_100_canonical_names) {
  if (is.na(c_name)) next
  
  cat(paste(" -> Summarizing life of:", c_name, "\n"))
  
  # --- START OF THE DEFINITIVE FIX ---
  # 1. Build the person's full event dossier
  name_variants <- name_thesaurus %>% filter(canonical_name == c_name) %>% pull(name)
  name_pattern <- paste0("\\b(", paste(str_escape(name_variants), collapse = "|"), ")\\b")
  person_events <- all_sentences_events_dated %>%
    filter(str_detect(sentence, regex(name_pattern, ignore_case = TRUE)))
  
  if (nrow(person_events) == 0) next
  
  # 2. "Top Sentences" Selection
  impact_keywords <- "punish|flog|whip|sick|fever|died|born|child|wife|son|daughter|sold|bought|paid|runaway|master"
  top_sentences_text <- person_events %>%
    # Score sentences by the presence of impact keywords
    mutate(impact_score = str_count(tolower(sentence), impact_keywords)) %>%
    arrange(desc(impact_score), final_date) %>%
    # Take the top 15 most impactful sentences
    slice_head(n = 15) %>%
    mutate(dated_sentence = paste0("- (", format(final_date, "%Y-%m-%d"), "): ", str_trim(sentence))) %>%
    pull(dated_sentence) %>%
    paste(collapse = "\n")
  
  # 3. Call Gemma with the "Top Sentences" Prompt
  prompt <- build_top_sentences_prompt(c_name, top_sentences_text)
  summary_text <- call_ollama_chat(prompt, OLLAMA_MODEL_NAME)
  # --- END OF THE DEFINITIVE FIX ---
  
  # 4. Create and save the result
  result <- tibble(
    person_canonical = c_name,
    mention_count = nrow(person_events),
    gemma_summary = summary_text
  )
  write_csv(result, LIFE_STORIES_FINAL_FILE, append = TRUE)
}

cat("\n--- GEMMA BIOGRAPHICAL SUMMARY COMPLETE. ---\n")


# --- STAGE 5: FINAL REPORT ---
# ... [This stage is unchanged and will now work] ...