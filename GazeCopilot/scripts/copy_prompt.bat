@echo off
REM Run the Python script
python "C...\GazeCopilot\Scripts\analyze_gaze.py"

REM Check if prompt was generated and copy to clipboard
if exist "...\GazeCopilot\copilot_prompt.txt" (
    type "...\GazeCopilot\copilot_prompt.txt" | clip
    echo Prompt copied to clipboard.
) else (
    echo ERROR: copilot_prompt.txt not found!
)

REM Optional: short silent delay (1 second)
timeout /t 1 /nobreak > nul
