@echo off
REM Start the Smart Expense Tracker web dashboard (no extra packages needed).
cd /d "%~dp0"
echo Starting... then open http://127.0.0.1:8080 in your browser.
runghc -lws2_32 -isrc -iweb web\WebServer.hs
pause
