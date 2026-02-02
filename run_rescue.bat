@echo off
echo Running Chronos Container...
docker run --rm -it ^
  --env-file chronos/.env ^
  -v "%CD%/chronos/data:/app/data" ^
  -v "%CD%/chronos/config:/app/config" ^
  chronos-extractor python -m src.ingest_rescue
pause
