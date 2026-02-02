
import pandas as pd
from pathlib import Path
import logging

logging.basicConfig(level=logging.INFO)

def optimize():
    # Paths
    project_root = Path(__file__).parent.parent.parent
    themes_csv = project_root / "thistlewood_diaries_with_themes.csv"
    silver_path = Path("chronos/data/silver/thistlewood_legacy_silver.parquet")
    todo_path = Path("chronos/data/bronze/entries_to_reprocess.parquet")
    
    # 1. Load Extra "Good" Data
    df_raw = pd.read_csv(themes_csv)
    # Filter for success (empty error message)
    df_new_silver = df_raw[df_raw['error_message'].isna() | (df_raw['error_message'] == "")]
    logging.info(f"Found {len(df_new_silver)} good entries in CSV.")
    
    # 2. Load Existing Silver
    if silver_path.exists():
        df_silver = pd.read_parquet(silver_path)
    else:
        df_silver = pd.DataFrame()
        
    logging.info(f"Existing Silver: {len(df_silver)}")
    
    # 3. Merge
    # align columns (CSV has more cols, but we want to stick to schema if possible, or just keep all for legacy?)
    # For now, let's keep 'entry_id', 'full_entry_text' and the extracted themes.
    # The config schema columns:
    schema_cols = [
        'people', 'geography', 'economy', 'weather', 'punishment', 'slavery', 
        'sex_and_sexuality', 'family_matters', 'religion'
    ]
    meta_cols = ['entry_id', 'diary_year', 'full_entry_text']
    
    # Map CSV columns if needed (they seem to match based on inspection)
    # CSV has 'diary_year.x' -> need to rename?
    # Inspecting df_raw columns... 'diary_year' or 'diary_year.x'?
    # Checking Step 166 output inspection... 'diary_year.x' was in FINAL, but 'diary_year' in themes?
    # Step 340 showed: 'diary_y...' likely 'diary_year'. 
    
    # Let's normalize
    if 'diary_year.x' in df_new_silver.columns:
        df_new_silver['diary_year'] = df_new_silver['diary_year.x']
        
    # Concat
    df_combined = pd.concat([df_silver, df_new_silver], ignore_index=True)
    # Deduplicate by entry_id, keeping last (or first?)
    # Ideally stick to existing silver if available?
    df_combined = df_combined.drop_duplicates(subset=['entry_id'])
    
    # Save back
    df_combined.to_parquet(silver_path, index=False)
    logging.info(f"New Silver Total: {len(df_combined)}")
    
    # 4. Update Todo
    if todo_path.exists():
        df_todo = pd.read_parquet(todo_path)
        original_todo_count = len(df_todo)
        
        # Filter out IDs that are now in Silver
        df_todo_clean = df_todo[~df_todo['entry_id'].isin(df_combined['entry_id'])]
        
        df_todo_clean.to_parquet(todo_path, index=False)
        logging.info(f"Reduced Todo List from {original_todo_count} to {len(df_todo_clean)}")

if __name__ == "__main__":
    optimize()
