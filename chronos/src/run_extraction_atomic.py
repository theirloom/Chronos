
import pandas as pd
import yaml
import time
import logging
import os
import json
from pathlib import Path
from extraction_agent import ChronosAgent
from concurrent.futures import ThreadPoolExecutor, as_completed
import threading

# Setup Logging
logging.basicConfig(level=logging.INFO, format='%(asctime)s - %(levelname)s - %(message)s')
logger = logging.getLogger(__name__)

def load_config():
    config_path = Path("chronos/config/config.yaml")
    with open(config_path, "r") as f:
        return yaml.safe_load(f)

def run_extraction_atomic():
    config = load_config()
    bronze_path = Path("chronos") / config['paths']['bronze']
    silver_path = Path("chronos") / config['paths']['silver']
    stages_dir = silver_path / "stages"
    stages_dir.mkdir(parents=True, exist_ok=True)
    
    # 1. Load Todo
    todo_file = bronze_path / "entries_to_reprocess.parquet"
    if not todo_file.exists():
        logger.error("Todo file missing!")
        return

    df_full_todo = pd.read_parquet(todo_file)
    
    # 2. Filter out already done (via file existence)
    def check_done(eid):
        # Sanitize filename
        safe_eid = eid.replace(".pdf", "").replace("/", "_").replace("\\", "_")
        return (stages_dir / f"{safe_eid}.json").exists()

    df_todo = df_full_todo[~df_full_todo['entry_id'].apply(check_done)]
    logger.info(f"Remaining Todo: {len(df_todo)} entries (out of {len(df_full_todo)}).")
    
    if len(df_todo) == 0:
        logger.info("Everything is already processed!")
        return

    agent = ChronosAgent()
    
    # 3. Process with Atomic Saves
    # Scaling to 6 workers for stable sustained speed
    MAX_WORKERS = 6 
    
    def process_and_save(row):
        entry_id = row['entry_id']
        safe_eid = entry_id.replace(".pdf", "").replace("/", "_").replace("\\", "_")
        target_file = stages_dir / f"{safe_eid}.json"
        
        try:
            results = agent.process_text(row['full_entry_text'])
            # Tag results
            for res in results:
                res['entry_id'] = entry_id
            
            # Atomic Save
            with open(target_file, "w", encoding="utf-8") as f:
                json.dump(results, f, indent=2)
            
            return True
        except Exception as e:
            logger.error(f"FAILED {entry_id}: {e}")
            return False

    with ThreadPoolExecutor(max_workers=MAX_WORKERS) as executor:
        futures = {executor.submit(process_and_save, row): row['entry_id'] for _, row in df_todo.iterrows()}
        
        success_count = 0
        for future in as_completed(futures):
            if future.result():
                success_count += 1
                if success_count % 10 == 0:
                    logger.info(f"Progress: {success_count} entries saved to stages/.")

    logger.info("COMPLETED.")

if __name__ == "__main__":
    run_extraction_atomic()
