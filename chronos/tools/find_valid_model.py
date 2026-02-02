
import google.generativeai as genai
import os
from dotenv import load_dotenv

load_dotenv("chronos/.env")
api_key = os.getenv("GEMINI_API_KEY")
genai.configure(api_key=api_key)

found = False
for m in genai.list_models():
    if 'generateContent' in m.supported_generation_methods:
        if 'flash' in m.name.lower():
            print(f"VALID_MODEL:{m.name}")
            found = True
            break
if not found:
    print("NO_FLASH_FOUND")
