# Chronos: Thistlewood Diary Extraction Engine

Chronos is the Python-based backend for the **Thistlewood Diaries Project**. It orchestrates the ingestion, processing, and LLM-based extraction of structured data from the raw diary text.

## 🚀 Overview

The Chronos engine uses a multi-stage pipeline to:
1.  **Ingest** raw text from the diaries.
2.  **Process** the text into manageable chunks.
3.  **Extract** structured data (events, entities, themes) using Google's Gemini Pro models.
4.  **Consolidate** results into analytical datasets (Parquet/CSV).

## 🛠️ Setup

### Prerequisites
- Python 3.10+
- A Google Cloud Project with Vertex AI / Gemini API enabled.

### Installation

1.  Navigate to the `chronos` directory:
    ```bash
    cd chronos
    ```

2.  Install dependencies:
    ```bash
    pip install -r requirements.txt
    ```

3.  Configure Environment:
    - Copy `.env.example` to `.env`:
        ```bash
        cp .env.example .env
        ```
    - Edit `.env` and add your API keys:
        ```ini
        GOOGLE_API_KEY=your_api_key_here
        ```

## 🏃 Usage

### 1. Running the Extraction
To start the extraction process, use the parallel execution script. This script handles rate limiting and concurrent processing.

```bash
python src/run_extraction_parallel.py
```

### 2. Resuming Interrupted Jobs
If the extraction process is interrupted, you can resume from the last checkpoint to avoid reprocessing data.

```bash
python src/run_extraction_resume.py
```

### 3. Monitoring
Logs are output to the console. Data is saved incrementally to the `data/silver` directory as `.parquet` files.

## 📂 Project Structure

- `src/`: Core Python source code.
    - `extraction_agent.py`: Main logic for the LLM agent.
    - `run_extraction_*.py`: Entry points for different execution modes.
    - `process_diaries.py`: Data cleaning and preparation.
- `config/`: Configuration files (paths, model settings).
- `data/`: Data storage (gitignored).
    - `bronze/`: Raw inputs.
    - `silver/`: Intermediate extractions.
    - `gold/`: Final analytical datasets.
- `models.txt`: Reference for model versions used.

## 🧪 Testing

To run the test suite (if available):
```bash
pytest
```
