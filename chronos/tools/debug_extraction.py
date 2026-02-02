
import logging
from extraction_agent import ChronosAgent
import pandas as pd
from pathlib import Path
import traceback

# Setup Console Logging
logging.basicConfig(level=logging.DEBUG, format='%(asctime)s - %(levelname)s - %(message)s')

def run_debug():
    print("Initializing Agent...")
    try:
        agent = ChronosAgent()
        print("Agent Initialized.")
    except Exception as e:
        print(f"Agent Init Failed: {e}")
        return

    # Load 1 entry
    todo_file = Path("chronos/data/bronze/entries_to_reprocess.parquet")
    df = pd.read_parquet(todo_file)
    sample = df.iloc[0]
    
    print(f"Testing Entry: {sample['entry_id']}")
    text = sample['full_entry_text']
    
    try:
        chunk = text[:3000]
        print("Sending prompt to Gemini...")
        prompt = agent.build_prompt(chunk)
        
        response = agent.model.generate_content(prompt)
        print(f"Response: {response.text}")
        
    except Exception as e:
        print(f"DEBUG FAILURE: {e}")
        traceback.print_exc()

if __name__ == "__main__":
    run_debug()
