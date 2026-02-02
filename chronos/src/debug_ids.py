
import pandas as pd
from pathlib import Path

def run_diagnostic():
    parquet_path = Path("chronos/data/bronze/entries_to_reprocess.parquet")
    stages_path = Path("chronos/data/silver/stages")
    log_file = Path("diag_report.txt")
    
    output = []
    def log(msg):
        print(msg)
        output.append(msg)

    if not parquet_path.exists():
        log("ERROR: Parquet file not found.")
        return

    df = pd.read_parquet(parquet_path)
    log(f"Total Rows in Parquet: {len(df)}")
    log(f"Unique entry_id in Parquet: {df['entry_id'].nunique()}")

    def sanitize(eid):
        return eid.replace(".pdf", "").replace("/", "_").replace("\\", "_")

    df['safe_id'] = df['entry_id'].apply(sanitize)
    
    unique_ids = df['entry_id'].nunique()
    unique_safe_ids = df['safe_id'].nunique()
    
    log(f"Unique entry_id: {unique_ids}")
    log(f"Unique safe_id: {unique_safe_ids}")

    # Check for collisions
    if unique_ids != unique_safe_ids:
        log("\n!!! COLLISION DETECTED !!!")
        counts = df.groupby('safe_id')['entry_id'].nunique()
        collisions = counts[counts > 1]
        log(f"Found {len(collisions)} filenames that map to multiple entry_ids.")
        
        # Show examples of WHAT is colliding
        for sid in collisions.index[:5]:
            originals = df[df['safe_id'] == sid]['entry_id'].unique()
            log(f"Filename: {sid}.json | Original IDs: {list(originals)}")

    # Compare with disk
    existing_files = set(f.stem for f in stages_path.glob("*.json"))
    log(f"JSON files on disk: {len(existing_files)}")

    pending = df[~df['safe_id'].isin(existing_files)]
    log(f"Pending entries (safe_id not on disk): {len(pending)}")

    with open(log_file, "w", encoding="utf-8") as f:
        f.write("\n".join(output))

def audit_master():
    master_path = Path("chronos/data/bronze/thistlewood_text_corpus.parquet")
    log_file = Path("master_audit.txt")
    
    output = []
    def log(msg):
        print(msg)
        output.append(msg)

    if not master_path.exists():
        log("ERROR: Master corpus not found.")
        return

    df = pd.read_parquet(master_path)
    log(f"Master Corpus Rows: {len(df)}")
    log(f"Unique entry_id: {df['entry_id'].nunique()}")

    def sanitize(eid):
        return eid.replace(".pdf", "").replace("/", "_").replace("\\", "_")

    df['safe_id'] = df['entry_id'].apply(sanitize)
    log(f"Unique safe_id: {df['safe_id'].nunique()}")

    if df['entry_id'].nunique() != df['safe_id'].nunique():
        log("\nCOLLISIONS IN MASTER:")
        counts = df.groupby('safe_id')['entry_id'].nunique()
        collisions = counts[counts > 1]
        log(f"Total Colliding Filenames: {len(collisions)}")
        for sid in collisions.index[:5]:
            log(f"Filename: {sid} | IDs: {list(df[df['safe_id'] == sid]['entry_id'].unique())}")

    with open(log_file, "w", encoding="utf-8") as f:
        f.write("\n".join(output))

if __name__ == "__main__":
    run_diagnostic()
    print("-" * 20)
    audit_master()
