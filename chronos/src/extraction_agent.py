
import os
import yaml
import time
import logging
import google.generativeai as genai
from pathlib import Path
import pandas as pd
from typing import List, Dict, Optional
from dotenv import load_dotenv

# Setup Logging
logging.basicConfig(level=logging.INFO, format='%(asctime)s - %(name)s - %(levelname)s - %(message)s')
logger = logging.getLogger(__name__)

class ChronosAgent:
    def __init__(self, config_path: str = "chronos/config/config.yaml"):
        load_dotenv("chronos/.env")
        self.config = self._load_config(config_path)
        self._setup_gemini()
        
    def _load_config(self, path: str) -> dict:
        with open(path, "r") as f:
            return yaml.safe_load(f)

    def _setup_gemini(self):
        api_key = os.getenv("GEMINI_API_KEY")
        if not api_key:
            raise ValueError("GEMINI_API_KEY not found in environment variables.")
        genai.configure(api_key=api_key)
        self.model = genai.GenerativeModel(self.config['llm']['model'])

    def build_prompt(self, text_chunk: str) -> str:
        schema = self.config['extraction_schema']
        schema_desc = "\n".join([f"- {item['name']}: {item['description']}" for item in schema])
        
        return f"""
        You are an expert 18th-century historian and transcriber. 
        Your task is to analyze the following text snippet from Thomas Thistlewood's diaries.

        CRITICAL INSTRUCTION:
        1. First, transcribe the text VERBATIM into the field `transcription_verbatim`. preserve all odd spellings.
        2. Second, provide a NORMALIZED version in modern English in `transcription_normalized` for NLP indexing.
        3. Then, extract the following entities/themes based on the evidence:
        {schema_desc}

        Return ONLY a valid JSON object. If a field is empty, use null.
        
        --- TEXT TO ANALYZE ---
        {text_chunk}
        """

    def process_text(self, text: str, chunk_size: int = 3000) -> List[Dict]:
        # Simple chunking logic (can be refined)
        chunks = [text[i:i+chunk_size] for i in range(0, len(text), chunk_size)]
        results = []
        
        for i, chunk in enumerate(chunks):
            if len(chunk) < 50: continue # Skip tiny chunks
            
            logger.info(f"Processing chunk {i+1}/{len(chunks)}...")
            prompt = self.build_prompt(chunk)
            
            try:
                # Rate limiting (Cost Optimization)
                time.sleep(2) 
                
                response = self.model.generate_content(
                    prompt,
                    generation_config=genai.types.GenerationConfig(
                        temperature=self.config['llm']['temperature'],
                        response_mime_type="application/json"
                    )
                )
                
                import json
                data = json.loads(response.text)
                data['chunk_id'] = i
                results.append(data)
                
            except Exception as e:
                logger.error(f"Failed to process chunk {i}: {e}")
                # Retry logic could go here
                
        return results

if __name__ == "__main__":
    # Test run
    agent = ChronosAgent()
    print("Agent initialized successfully.")
