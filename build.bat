@echo off
REM Build the Smart Expense Tracker and run the test suite.
cd /d "%~dp0"
ghc -Wall -isrc -outputdir build -o expense-tracker.exe src\Main.hs || exit /b 1
runghc -isrc -iweb -itest test\Tests.hs || exit /b 1
echo Build OK. Start the program with: expense-tracker.exe
