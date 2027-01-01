#!/usr/bin/env bash
# Build the Smart Expense Tracker and run the test suite.
set -e
cd "$(dirname "$0")"
ghc -Wall -isrc -outputdir build -o expense-tracker src/Main.hs
runghc -isrc -iweb -itest test/Tests.hs
echo "Build OK. Start the program with: ./expense-tracker"
