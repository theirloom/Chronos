
import pandas as pd
from pathlib import Path

def generate_rescue_todo():
    master_path = Path("chronos/data/bronze/thistlewood_text_corpus.parquet")
    stages_path = Path("chronos/data/silver/stages")
    output_path = Path("chronos/data/bronze/RESCUE_TODO.parquet")
    
    if not master_path.exists():
        print("ERROR: Master corpus not found.")
        return

    master = pd.read_parquet(master_path)
    print(f"Master Corpus: {len(master)} entries.")

    def sanitize(eid):
        return eid.replace(".pdf", "").replace("/", "_").replace("\\", "_")

    master['safe_id'] = master['entry_id'].apply(sanitize)
    
    existing_files = set(f.stem for f in stages_path.glob("*.json"))
    print(f"Already processed: {len(existing_files)} files.")

    pending = master[~master['safe_id'].isin(existing_files)]
    pending = pending.drop_duplicates(subset=['entry_id'])
    
    print(f"Real pending entries: {len(pending)}")
    
    if len(pending) > 0:
        pending[['entry_id', 'full_entry_text']].to_parquet(output_path, index=False)
        print(f"Saved {len(pending)} entries to {output_path}")
    else:
        print("Nothing pending!")

if __name__ == "__main__":
    generate_rescue_todo()
