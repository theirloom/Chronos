
import pandas as pd
from pathlib import Path
import os

try:
    stages_dir = Path("chronos/data/silver/stages")
    todo_file = Path("chronos/data/bronze/entries_to_reprocess.parquet")

    if stages_dir.exists():
        count_proc = len([f for f in os.listdir(stages_dir) if f.endswith(".json")])
    else:
        count_proc = 0

    if todo_file.exists():
        df_todo = pd.read_parquet(todo_file)
        count_todo = len(df_todo)
    else:
        count_todo = 0

    print(f"PROCESSED:{count_proc}")
    print(f"TODO:{count_todo}")
    print(f"PERCENT:{ (count_proc / count_todo * 100) if count_todo > 0 else 0:.1f}%")
except Exception as e:
    print(f"ERROR:{e}")
