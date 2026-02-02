@echo off
echo Building Chronos Docker Image...
docker build -t chronos-extractor -f chronos/Dockerfile chronos
echo Build Complete.
pause
