
import argparse
import logging
import json
import time
import pandas as pd
from pathlib import Path
from concurrent.futures import ThreadPoolExecutor, as_completed
from extraction_agent_v2 import ChronosAgentV2

# Setup Logging
logging.basicConfig(level=logging.INFO, format='%(asctime)s - %(name)s - %(levelname)s - %(message)s')
logger = logging.getLogger("ProcessDiaries")

def setup_paths(base_dir: Path, config: dict):
    """
    Resolve and create necessary directories based on config.
    """
    bronze = base_dir / config['paths']['bronze']
    silver = base_dir / config['paths']['silver']
    stages = silver / "stages"
    stages.mkdir(parents=True, exist_ok=True)
    return bronze, silver, stages

def check_done(entry_id: str, stages_dir: Path) -> bool:
    """
    Check if an entry has already been processed (Atomic check).
    """
    safe_eid = entry_id.replace(".pdf", "").replace("/", "_").replace("\\", "_")
    return (stages_dir / f"{safe_eid}.json").exists()

def process_single_entry(agent: ChronosAgentV2, row: pd.Series, stages_dir: Path) -> bool:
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

def main():
    parser = argparse.ArgumentParser(description="Chronos Diary Extraction Runner")
    parser.add_argument("--workers", type=int, default=6, help="Number of parallel workers")
    parser.add_argument("--limit", type=int, default=None, help="Limit number of entries to process (for testing)")
    parser.add_argument("--config", type=str, default=None, help="Path to config.yaml")
    
    parser.add_argument("--todo-file", type=str, default="entries_to_reprocess.parquet", help="Name of the parquet file in bronze dir")
    
    args = parser.parse_args()
    
    # 1. Initialize Agent & Config
    # We allow V2 agent to resolve default paths if config is None
    config_path = Path(args.config) if args.config else None
    agent = ChronosAgentV2(config_path=config_path)
    
    # Resolve project root relative to this script logic
    # Assumes script is in chronos/src/
    base_dir = Path(__file__).parent.parent
    bronze_dir, silver_dir, stages_dir = setup_paths(base_dir, agent.config)
    
    logger.info(f"Starting extraction with {args.workers} workers.")
    logger.info(f"Data Source: {bronze_dir}")
    logger.info(f"Atomic Stages: {stages_dir}")

    # 2. Load Todo List
    todo_file = bronze_dir / args.todo_file
    if not todo_file.exists():
        logger.error(f"Todo file not found: {todo_file}")
        return

    df_full = pd.read_parquet(todo_file)
    logger.info(f"Total entries in Todo list: {len(df_full)}")

    # 3. Filter Already Processed
    logger.info("Filtering already processed entries...")
    # Vectorized verify is hard with file system, so we apply
    # Optimally, we could listdir once instead of checking existance N times, but this is safe.
    existing_files = set(f.name for f in stages_dir.glob("*.json"))
    
    def is_pending(eid):
        safe_eid = eid.replace(".pdf", "").replace("/", "_").replace("\\", "_")
        return f"{safe_eid}.json" not in existing_files

    df_pending = df_full[df_full['entry_id'].apply(is_pending)]
    
    if args.limit:
        df_pending = df_pending.head(args.limit)
    
    logger.info(f"Pending Processing: {len(df_pending)}")
    
    if len(df_pending) == 0:
        logger.info("All tasks completed.")
        return

    # 4. Execute Parallel Processing
    with ThreadPoolExecutor(max_workers=args.workers) as executor:
        # Submit all tasks
        futures = {
            executor.submit(process_single_entry, agent, row, stages_dir): row['entry_id'] 
            for _, row in df_pending.iterrows()
        }
        
        success = 0
        total = len(futures)
        
        for i, future in enumerate(as_completed(futures)):
            if future.result():
                success += 1
            
            if (i + 1) % 10 == 0:
                logger.info(f"Progress: {i + 1}/{total} | Success: {success}")

    logger.info("Extraction Run Complete.")

if __name__ == "__main__":
    main()
