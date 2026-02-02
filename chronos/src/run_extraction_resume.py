
import pandas as pd
import yaml
import time
import logging
import os
from pathlib import Path
from extraction_agent import ChronosAgent
from concurrent.futures import ThreadPoolExecutor, as_completed
import threading

# Setup Logging
logging.basicConfig(level=logging.INFO, format='%(asctime)s - %(levelname)s - %(message)s')
logger = logging.getLogger(__name__)

# Lock for file writing
write_lock = threading.Lock()

def load_config():
    config_path = Path("chronos/config/config.yaml")
    with open(config_path, "r") as f:
        return yaml.safe_load(f)

def process_single_entry(agent, row):
    entry_id = row['entry_id']
    text = row['full_entry_text']
    try:
        results = agent.process_text(text)
        for res in results:
            res['entry_id'] = entry_id
        return results
    except Exception as e:
        logger.error(f"Error {entry_id}: {e}")
        return []

def run_extraction_parallel():
    config = load_config()
    bronze_path = Path("chronos") / config['paths']['bronze']
    silver_path = Path("chronos") / config['paths']['silver']
    checkpoint_file = silver_path / "extraction_checkpoints.parquet"
    
    # 1. Load Existing Progress
    existing_ids = set()
    all_results = []
    
    if checkpoint_file.exists():
        try:
            df_existing = pd.read_parquet(checkpoint_file)
            if not df_existing.empty:
                existing_ids = set(df_existing['entry_id'].unique())
                all_results = df_existing.to_dict('records')
                logger.info(f"Resuming: Found {len(existing_ids)} already processed entries.")
        except Exception as e:
            logger.warning(f"Could not load checkpoint: {e}")

    # 2. Load Todo
    todo_file = bronze_path / "entries_to_reprocess.parquet"
    if not todo_file.exists():
        logger.error("Todo file missing!")
        return

    df_full_todo = pd.read_parquet(todo_file)
    df_todo = df_full_todo[~df_full_todo['entry_id'].isin(existing_ids)]
    logger.info(f"Remaining Todo: {len(df_todo)} entries (out of {len(df_full_todo)}).")
    
    if len(df_todo) == 0:
        logger.info("Everything is already processed!")
        return

    # 3. Init Agent
    agent = ChronosAgent()
    
    # 4. Parallel Execution
    MAX_WORKERS = 4 
    last_save_time = time.time()
    
    with ThreadPoolExecutor(max_workers=MAX_WORKERS) as executor:
        futures = {executor.submit(process_single_entry, agent, row): row['entry_id'] for _, row in df_todo.iterrows()}
        
        entries_since_save = 0
        for future in as_completed(futures):
            res = future.result()
            if res:
                with write_lock:
                    all_results.extend(res)
                    entries_since_save += 1
                    
                    # Periodic Save: Every 2 entries to be very safe
                    if entries_since_save >= 2 or (time.time() - last_save_time > 60):
                        logger.info(f"--- CHECKPOINTING: {len(all_results)} total chunks saved to {checkpoint_file.absolute()} ---")
                        try:
                            pd.DataFrame(all_results).to_parquet(checkpoint_file, index=False)
                            entries_since_save = 0
                            last_save_time = time.time()
                        except Exception as save_err:
                            logger.error(f"CRITICAL: FAILED TO SAVE CHECKPOINT: {save_err}")

    # Final Save
    if all_results:
        final_df = pd.DataFrame(all_results)
        final_file = silver_path / "thistlewood_silver_FULL.parquet"
        final_df.to_parquet(final_file, index=False)
        logger.info(f"SUCCESS: Saved {len(final_df)} chunks to {final_file}")

if __name__ == "__main__":
    run_extraction_parallel()
