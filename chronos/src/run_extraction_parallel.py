
import pandas as pd
import yaml
import time
import logging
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
        # Tag results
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
    
    # 1. Load Todo
    todo_file = bronze_path / "entries_to_reprocess.parquet"
    if not todo_file.exists():
        return

    df_todo = pd.read_parquet(todo_file)
    logger.info(f"Loaded {len(df_todo)} entries to process.")
    
    # 2. Init Agent (Thread-safe? Gemini client is usually okay, but let's init inside or share)
    # Better to share one agent if client is thread safe. Google GenAI client is generally safe.
    agent = ChronosAgent()
    
    all_results = []
    
    # 3. Parallel Execution
    # Using 5 workers to be safe with rate limits (60 RPM check?)
    # Flash limit is high (15 RPM free, 1000 RPM paid).
    # If user is free tier, 5 threads * (wait 2s) = 5 req / 2s = 150 RPM -> 429.
    # We should stick to serial if free? But user gave key. likely free tier unless enterprise.
    # Let's try 4 threads.
    MAX_WORKERS = 4 
    
    with ThreadPoolExecutor(max_workers=MAX_WORKERS) as executor:
        futures = {executor.submit(process_single_entry, agent, row): row['entry_id'] for _, row in df_todo.iterrows()}
        
        count = 0
        for future in as_completed(futures):
            res = future.result()
            if res:
                with write_lock:
                    all_results.extend(res)
                    count += 1
                    
                    if len(all_results) % 20 == 0:
                        logger.info(f"Saving Partial... ({len(all_results)} chunks)")
                        pd.DataFrame(all_results).to_parquet(silver_path / "new_extractions_partial.parquet")

    # Final Save
    if all_results:
        final_df = pd.DataFrame(all_results)
        final_df.to_parquet(silver_path / "thistlewood_repaired_silver_FULL.parquet", index=False)
        logger.info("COMPLETED ALL.")

if __name__ == "__main__":
    run_extraction_parallel()
