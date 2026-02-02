
import os
import yaml
import time
import logging
import google.generativeai as genai
import json
from pathlib import Path
from typing import List, Dict, Optional
from dotenv import load_dotenv
from tenacity import retry, stop_after_attempt, wait_exponential, retry_if_exception_type

# Setup Logging
logger = logging.getLogger("ChronosAgentV2")

class ChronosAgentV2:
    def __init__(self, config_path: Optional[Path] = None, env_path: Optional[Path] = None):
        # Resolve paths relative to this file if not provided
        base_dir = Path(__file__).parent.parent # chronos/
        
        if config_path is None:
            config_path = base_dir / "config/config.yaml"
        
        if env_path is None:
            env_path = base_dir / ".env"

        self.config = self._load_config(config_path)
        self._setup_gemini(env_path)
        
    def _load_config(self, path: Path) -> dict:
        if not path.exists():
            raise FileNotFoundError(f"Config not found at {path}")
        with open(path, "r") as f:
            return yaml.safe_load(f)

    def _setup_gemini(self, env_path: Path):
        load_dotenv(env_path)
        api_key = os.getenv("GEMINI_API_KEY")
        if not api_key:
            raise ValueError("GEMINI_API_KEY not found in environment variables.")
        
        genai.configure(api_key=api_key)
        self.model = genai.GenerativeModel(self.config['llm']['model'])
        
        # Pull retries from config or default to 5
        self.max_retries = self.config.get('llm', {}).get('max_retries', 5)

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

    def _generate_with_retry(self, prompt: str):
        """
        Wrapper to apply tenacity retry logic dynamically based on config.
        """
        # We define the retry decorator dynamically to use self.max_retries if we wanted,
        # but for simplicity, we'll use a standard robust policy here.
        # Retrying on general Exception is broad, but specific API errors are often wrapped.
        
        @retry(
            stop=stop_after_attempt(5),
            wait=wait_exponential(multiplier=1, min=2, max=60),
            retry=retry_if_exception_type(Exception),
            reraise=True
        )
        def _call_api():
            return self.model.generate_content(
                prompt,
                generation_config=genai.types.GenerationConfig(
                    temperature=self.config['llm']['temperature'],
                    response_mime_type="application/json"
                )
            )
        
        return _call_api()

    def process_text(self, text: str, chunk_size: int = 3000) -> List[Dict]:
        chunks = [text[i:i+chunk_size] for i in range(0, len(text), chunk_size)]
        results = []
        
        for i, chunk in enumerate(chunks):
            if len(chunk) < 50: continue 
            
            logger.debug(f"Processing chunk {i+1}/{len(chunks)}...")
            prompt = self.build_prompt(chunk)
            
            try:
                # Use the retry-wrapped internal method
                response = self._generate_with_retry(prompt)
                
                if not response.text:
                    logger.warning(f"Empty response for chunk {i}")
                    continue

                data = json.loads(response.text)
                data['chunk_id'] = i
                results.append(data)
                
            except Exception as e:
                logger.error(f"Failed to process chunk {i} after retries: {e}")
                
        return results
