
import pandas as pd
import yaml
import os
import logging
from pathlib import Path

# Setup Logging
logging.basicConfig(level=logging.INFO, format='%(asctime)s - %(levelname)s - %(message)s')

def load_config():
    config_path = Path("chronos/config/config.yaml")
    with open(config_path, "r") as f:
        return yaml.safe_load(f)

def run_ingestion():
    config = load_config()
    
    # Paths
    # Look for the source file in the project root relative to this script
    project_root = Path(__file__).parent.parent.parent
    raw_csv = project_root / "thistlewood_diaries_FINAL_ANALYSIS.csv"
    
    if not raw_csv.exists():
         logging.error(f"Source CSV not found at {raw_csv}")
         return
    
    bronze_path = Path("chronos") / config['paths']['bronze']
    silver_path = Path("chronos") / config['paths']['silver']
    gold_path = Path("chronos") / config['paths']['gold']
    
    os.makedirs(bronze_path, exist_ok=True)
    os.makedirs(silver_path, exist_ok=True)
    os.makedirs(gold_path, exist_ok=True)

    logging.info(f"Reading Supersed Data from {raw_csv}...")
    
    try:
        # 1. Load Data (Robust Read)
        # Using low_memory=False to handle mixed types, on_bad_lines to skip widely broken rows if any
        df = pd.read_csv(raw_csv, low_memory=False) 
        logging.info(f"Loaded {len(df)} rows.")

        # --- BRONZE LAYER (Text Repository) ---
        # Goal: Save "entry_id" and "full_entry_text" for EVERYTHING.
        # This allows us to re-run analysis without re-OCR.
        bronze_cols = ['entry_id', 'diary_year.x', 'full_entry_text', 'pdf_source.x']
        # Note: Columns might have .x suffix due to joins in R
        
        # Normalize column names
        df.rename(columns={
            'diary_year.x': 'diary_year', 
            'pdf_source.x': 'pdf_source'
        }, inplace=True)
        
        # Filter for rows that actually have text
        df_bronze = df.dropna(subset=['full_entry_text'])
        bronze_file = bronze_path / "thistlewood_text_corpus.parquet"
        df_bronze[['entry_id', 'diary_year', 'full_entry_text']].to_parquet(bronze_file, index=False)
        logging.info(f"Saved Bronze Corpus: {len(df_bronze)} entries to {bronze_file}")

        # --- SILVER LAYER (Legacy Successful Extractions) ---
        # Rows where "error_message" is NA or empty are "Good" legacy rows
        if 'error_message' in df.columns:
            df_legacy_silver = df[df['error_message'].isna() | (df['error_message'] == "")]
        else:
            df_legacy_silver = df # Assume all good if no error col (unlikely)
            
        silver_file = silver_path / "thistlewood_legacy_silver.parquet"
        df_legacy_silver.to_parquet(silver_file, index=False)
        logging.info(f"Saved Legacy Silver Data: {len(df_legacy_silver)} entries.")

        # --- "TO DO" LIST (Failures) ---
        # These are rows that exist in Bronze but failed in Legacy Analysis
        # We need to re-run them through our new Python Agent
        df_failed = df[~df['entry_id'].isin(df_legacy_silver['entry_id'])]
        todo_file = bronze_path / "entries_to_reprocess.parquet"
        df_failed[['entry_id', 'full_entry_text']].to_parquet(todo_file, index=False)
        logging.info(f"Found {len(df_failed)} failed entries to re-process. Saved to {todo_file}")

    except Exception as e:
        logging.error(f"Ingestion failed: {e}", exc_info=True)

if __name__ == "__main__":
    run_ingestion()
