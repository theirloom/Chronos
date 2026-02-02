
import pandas as pd
import json
from pathlib import Path
import logging

logging.basicConfig(level=logging.INFO, format='%(asctime)s - %(levelname)s - %(message)s')
logger = logging.getLogger(__name__)

def consolidate_data():
    stages_dir = Path("chronos/data/silver/stages")
    master_parquet = Path("chronos/data/bronze/thistlewood_text_corpus.parquet")
    output_parquet = Path("chronos/data/silver/thistlewood_silver_full.parquet")
    output_csv = Path("thistlewood_diaries_COMPREHENSIVE_ANALYSIS.csv")
    
    logger.info(f"Scanning {stages_dir} for results...")
    json_files = list(stages_dir.glob("*.json"))
    logger.info(f"Found {len(json_files)} extracted entries.")
    
    all_data = []
    for f in json_files:
        try:
            with open(f, "r", encoding="utf-8") as jf:
                data = json.load(jf)
                # Data is a list of chunks from ChronosAgent
                if isinstance(data, list):
                    all_data.extend(data)
                else:
                    all_data.append(data)
        except Exception as e:
            logger.error(f"Error reading {f}: {e}")
            
    if not all_data:
        logger.error("No data found to consolidate!")
        return

    df = pd.DataFrame(all_data)
    
    # Flatten list columns to strings for CSV compatibility
    list_cols = ['people', 'geography', 'economy', 'weather', 'punishment', 'slavery', 'sex_and_sexuality', 'family_matters', 'religion']
    for col in list_cols:
        if col in df.columns:
            # Handle list of strings or list of dicts (for people)
            def flatten_val(val):
                if isinstance(val, list):
                    items = []
                    for item in val:
                        if isinstance(item, dict):
                            # For people: "Name (Role)"
                            name = item.get('name', '')
                            role = item.get('role', '')
                            items.append(f"{name} ({role})" if role else name)
                        else:
                            items.append(str(item))
                    return "; ".join(items)
                return val
            df[col] = df[col].apply(flatten_val)

    # Basic data cleaning
    if 'entry_id' in df.columns:
        df = df.sort_values('entry_id')
        
    # Join with master metadata (years, sources)
    if master_parquet.exists():
        logger.info(f"Joining with master metadata from {master_parquet}...")
        master_df = pd.read_parquet(master_parquet)
        if 'full_entry_text' in master_df.columns:
            master_df = master_df.drop(columns=['full_entry_text']) # Avoid duplicate text cols
        
        # Merge on entry_id
        df = df.merge(master_df, on='entry_id', how='left')
        
    logger.info(f"Consolidated into {len(df)} chunks/rows.")
    
    # Save to CSV (External/R)
    df.to_csv(output_csv, index=False)
    logger.info(f"Saved comprehensive CSV to {output_csv}")

if __name__ == "__main__":
    consolidate_data()
