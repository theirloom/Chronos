import zipfile
import os
from pathlib import Path

def create_source_zip(output_filename, source_dir="."):
    """
    Bundles source code files into a ZIP, excluding environment clutter,
    large data sets (PDFs, Parquet), and temporary files.
    """
    # 1. Define what we WANT (Source code and analysis files)
    valid_extensions = {'.py', '.R', '.Rmd', '.bat', '.yaml', '.json', '.txt'}
    
    # 2. Define what we AVOID (Environment and Data folders)
    ignored_dirs = {
        'node_modules', 'venv', '.venv', 'env', '__pycache__', 
        '.git', '.vscode', '.idea', 'dist', 'build', 'transcriptions'
    }

    source_path = Path(source_dir).resolve()
    
    # SECURITY: Prevent path traversal
    # Ensure source_path is within the current working directory or a specific safe root
    cwd = Path.cwd().resolve()
    if not str(source_path).startswith(str(cwd)):
         raise ValueError(f"Security Error: source_dir '{source_dir}' attempts to access path outside current project root '{cwd}'.")
    
    with zipfile.ZipFile(output_filename, 'w', zipfile.ZIP_DEFLATED) as zipf:
        for file in source_path.rglob('*'):
            # Skip directories and files in ignored folders
            if any(part in ignored_dirs for part in file.parts):
                continue
            
            # Skip large PDF data files and parquet extraction data
            if file.suffix.lower() in {'.pdf', '.parquet', '.rds', '.csv'}:
                # Note: We exclude CSV/RDS here as they are derivative/huge data
                continue

            # Only include specific file types and ensure it's a file
            if file.is_file() and file.suffix.lower() in valid_extensions:
                # Calculate the relative path for the ZIP structure
                relative_path = file.relative_to(source_path)
                zipf.write(file, relative_path)
                print(f"Added: {relative_path}")

if __name__ == "__main__":
    create_source_zip("thistlewood_source_v1.zip")
    print("\nExtraction complete! Data and env files were excluded.")
