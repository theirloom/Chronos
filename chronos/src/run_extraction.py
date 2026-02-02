
import pandas as pd
import yaml
import time
import logging
from pathlib import Path
from extraction_agent import ChronosAgent

# Setup Logging
logging.basicConfig(level=logging.INFO, format='%(asctime)s - %(levelname)s - %(message)s')
logger = logging.getLogger(__name__)

def load_config():
    config_path = Path("chronos/config/config.yaml")
    with open(config_path, "r") as f:
        return yaml.safe_load(f)

def run_extraction_loop():
    config = load_config()
    bronze_path = Path("chronos") / config['paths']['bronze']
    silver_path = Path("chronos") / config['paths']['silver']
    
    # 1. Load Todo List
    todo_file = bronze_path / "entries_to_reprocess.parquet"
    if not todo_file.exists():
        logger.info("No entries to reprocess found. Exiting.")
        return

    df_todo = pd.read_parquet(todo_file)
    logger.info(f"Loaded {len(df_todo)} entries to process.")
    
    # 2. Initialize Agent
    agent = ChronosAgent()
    
    all_results = []
    
    # 3. Processing Loop
    # Limit to first 5 for test run? Or full run?
    # Let's do all, but with error handling
    for index, row in df_todo.iterrows():
        entry_id = row['entry_id']
        text = row['full_entry_text']
        
        logger.info(f"Processing Entry: {entry_id} ...")
        
        try:
            results = agent.process_text(text)
            for res in results:
                res['entry_id'] = entry_id
                all_results.append(res)
            
            # Intermediate save every 10 entries
            if len(all_results) % 10 == 0:
                 pd.DataFrame(all_results).to_parquet(silver_path / "new_extractions_partial.parquet")
                 
        except Exception as e:
            logger.error(f"Failed to process {entry_id}: {e}")
            
    # 4. Final Save
    if all_results:
        final_df = pd.DataFrame(all_results)
        output_file = silver_path / "thistlewood_repaired_silver.parquet"
        final_df.to_parquet(output_file, index=False)
        logger.info(f"COMPLETED. Saved {len(final_df)} chunks to {output_file}")
    else:
        logger.warning("No results generated.")

if __name__ == "__main__":
    run_extraction_loop()
