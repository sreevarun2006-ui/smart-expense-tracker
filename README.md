# Smart Expense Tracker and Budget Analyzer (Haskell)

A personal finance app written in Haskell, with a command-line interface and a
browser dashboard. It records income and expenses, tracks monthly budgets,
analyses spending and explains unusual patterns using clear rules.

- **163 unit tests**, with no test libraries needed
- **No extra packages**: even the web server uses only what ships with GHC
- **Functional core, imperative shell**: business logic is pure, and `IO` stays in a thin outer layer

![Web dashboard](docs/dashboard.png)

Built as my end-semester project for Principles of Functional Languages.

---

## Features

| Area | What you can do |
|---|---|
| Transactions | Add income and expenses (with validation), view, search, filter, delete |
| Search | By keyword, category, month, type, amount range, or category and month together |
| Budgets | Set, update, remove and copy monthly category budgets; warning at 80%, alert when exceeded |
| Analytics | Totals, balance, savings %, category breakdown with bar chart, highest category, month-by-month table, two-month comparison |
| Insights | Unusual transactions, spending trends against the 3-month average, reduction suggestions, spending patterns, budget recommendations, savings advice |
| Report | Exports a complete monthly report to `reports/report-MM-YYYY.txt` |
| Robustness | Handles missing files, malformed CSV rows (skipped with line-numbered warnings), duplicate IDs and invalid input, with no crashes |

Money is stored as **integer paise**, never as `Double`, so every amount is exact.

---

## Requirements

* **GHC 9.x.** Install it with [GHCup](https://www.haskell.org/ghcup/), which works on Windows, macOS and Linux. The project was built and tested with GHC 9.4.7.
* No extra packages. The project uses only `base`, `containers` and `directory`, which ship with GHC.

Check your installation:

```bash
ghc --version
```

---

## Build and run

Run these commands **from the project folder**. The program reads
`data/` relative to the current folder.

**Build:**

```bash
ghc -Wall -isrc -outputdir build -o expense-tracker src/Main.hs
```

**Run (Linux/macOS):**

```bash
./expense-tracker
```

**Run (Windows, Command Prompt or PowerShell):**

```bash
.\expense-tracker.exe
```

**Run without compiling (slower to start, handy during development):**

```bash
runghc -isrc src/Main.hs
```

**Run the test suite (163 tests):**

```bash
runghc -isrc -iweb -itest test/Tests.hs
```

**Explore functions interactively:**

```bash
ghci -isrc -itest test/SampleData.hs src/Insights.hs
```

Shortcut scripts: `build.sh` (Linux/macOS) and `build.bat` (Windows) build the program and run the tests.

What the flags mean:

* `-Wall` turns on all warnings, including missing pattern-match cases.
* `-isrc` tells GHC to look for modules in `src/`.
* `-outputdir build` keeps `.o` and `.hi` files out of the source folder.
* `-o expense-tracker` sets the name of the program.

---

## Web dashboard (browser version)

The same tracker also runs as a web app in your browser. It has a dashboard with charts, an Add form, searchable transactions, budget meters and insights. It reads and writes the same `data/` files, so the CLI and the web app always agree.

No extra libraries are needed: the server talks to the operating system's own socket functions through Haskell's foreign function interface (`web/Sockets.hs`).

**Start it** from the project folder. On Windows, double-click `start-web.bat`, or run:

```bash
runghc -lws2_32 -isrc -iweb web\WebServer.hs
```

On Linux or macOS:

```bash
runghc -isrc -iweb web/WebServer.hs
```

Then open **http://127.0.0.1:8080** in your browser. To stop it, close the terminal window. To use another port, add it at the end, for example `... WebServer.hs 9000`.

How it is built, functionally:

| Module | Pure? | Role |
|---|---|---|
| `web/Http.hs` | Yes | Parses raw HTTP text into a `Request`; URL and UTF-8 decoding by recursion |
| `web/Html.hs` | Yes | A `newtype Html` Monoid; all data text is escaped, so `<script>` in a description is shown, never run |
| `web/Pages.hs` | Yes | Every page is a function `data -> Html`, using the same Analytics, Budget and Insights functions as the CLI |
| `web/WebApp.hs` | Yes | `handle :: AppState -> Request -> Outcome`: the response, the NEW state, and the files to save (as data) |
| `web/Sockets.hs` | IO | A minimal TCP socket over the system's own socket library (Winsock on Windows), through the FFI |
| `web/WebServer.hs` | IO | Socket loop that carries `AppState` by recursion, like `mainLoop`; saves, then answers |

The server listens on 127.0.0.1 only, so it is reachable from this computer alone, and it rejects form posts coming from other websites.

---

## Project structure

```
smart-expense-tracker/
├── src/                       -- application source
│   ├── Main.hs                -- IO: entry point, menu loop, menu actions
│   ├── UI.hs                  -- IO: prompts that re-ask until input is valid
│   ├── Storage.hs             -- CSV parser/renderer (pure) + file IO
│   ├── Types.hs               -- PURE: all algebraic data types
│   ├── Money.hs               -- PURE: exact currency (integer paise)
│   ├── Validation.hs          -- PURE: text -> Either String value
│   ├── Transactions.hs        -- PURE: add / delete / filter / search / sort
│   ├── Budget.hs              -- PURE: budgets, 80% warnings, alerts
│   ├── Analytics.hs           -- PURE: totals, savings, categories, months
│   ├── Insights.hs            -- PURE: six transparent insight rules
│   ├── Render.hs              -- PURE: tables, bars, word-wrap
│   └── Report.hs              -- PURE: builds the exported report text
├── web/                       -- browser dashboard (see "Web dashboard")
│   ├── Http.hs  Html.hs  Pages.hs  WebApp.hs   -- PURE
│   ├── Sockets.hs             -- IO: tiny socket layer (FFI, no packages)
│   └── WebServer.hs           -- IO: the socket loop
├── test/
│   ├── Tests.hs               -- 163 unit tests, no libraries needed
│   └── SampleData.hs          -- the 4-month dataset used by the tests
├── data/
│   ├── transactions.csv       -- 52 sample transactions, Aug-Nov 2026
│   └── budgets.csv            -- sample budgets for Oct and Nov 2026
├── reports/                   -- exported reports are written here
├── build.sh / build.bat
├── start-web.bat              -- Windows: start the web dashboard
└── README.md
```

---

## Data formats

Both files are plain CSV and can be opened in Excel or any text editor.

**`data/transactions.csv`**

```
id,date,amount,type,category,description
1,01-08-2026,50000.00,Income,Salary,August salary
2,05-08-2026,12000.00,Expense,Rent,August rent
```

* `date`: `DD-MM-YYYY`
* `amount`: positive, at most two decimals
* `type`: `Income` or `Expense`
* `category`: `Salary`, `Freelance`, `Food`, `Transport`, `Rent`, `Utilities`, `Entertainment`, `Shopping`, `Health`, `Education` or `Other`. Income may only use `Salary`, `Freelance` or `Other`.
* Descriptions containing commas or quotes are quoted automatically, following the usual CSV rules.

**`data/budgets.csv`**

```
month,category,limit
11-2026,Food,6000.00
```

* `month`: `MM-YYYY`

If a file is missing, the program starts empty and creates it on the first
save. If a row is invalid, the row is skipped and a warning names the line
number, for example `Line 7 skipped: 31-02-2026 is not a real calendar date`.

---

## Using the program

```
========================================================================
                        SMART EXPENSE TRACKER
========================================================================
   1. Add Transaction                 7. Category-wise Analytics
   2. View Transactions               8. Monthly Spending Comparison
   3. Search Transactions             9. Smart Spending Insights
   4. Delete Transaction             10. Export Financial Report
   5. Manage Monthly Budget          11. Exit
   6. View Financial Dashboard
========================================================================
```

* Every input is validated as you type it. An invalid value shows an error and asks again.
* Where a month is requested, pressing **Enter** uses the latest month in your data.
* When adding a transaction, pressing **Enter** at the first question cancels.
* Every change is saved immediately to `data/`.

"This month" always means **the latest month that has data**, not today's date.
This keeps the sample data meaningful on any day, and it keeps the analysis
functions pure.

---

## How functional programming is used (summary)

| Concept | Main example |
|---|---|
| Pure functions | `Analytics.financialSummary`, `Budget.classifyUsage` |
| Recursion | `Storage.parseCsvLine`, `Analytics.runningBalance`, `Main.mainLoop` |
| Pattern matching | `Budget.describeStatus`, `Transactions.matchesFilter` |
| Higher-order functions | `Analytics.sumBy`, `UI.askValid`, `Main.readOnly` |
| Lambdas | `Validation.parseCategory`, `Transactions.sortByDate` |
| List comprehensions | `Transactions.nextId`, `Budget.budgetReport` |
| Guards | `Budget.classifyUsage`, `Types.isLeapYear` |
| Algebraic data types | `Types.hs` (`Transaction`, `BudgetStatus`, recursive `Filter`, `Insight`) |
| Immutability | `Transactions.deleteTransaction`, `Main.mainLoop` passing state |
| Function composition | `Budget.spentInCategory`, `Analytics.categorySummary` |
| Maybe | `Types.mkDate`, `Analytics.highestSpendingCategory` |
| Either | `Validation.buildTransaction`, `Storage.parseCsvLine` |
| Lazy evaluation | `Transactions.nextId` (`[1 ..]`), `Analytics.lastNMonths` (`iterate`) |
| IO | `Storage.readTextFile`, `UI.prompt`, `Main.main` |
| Monads | `Either` (validation), `Maybe` + `guard` (`Insights.checkUnusual`), `IO` |


---

## Troubleshooting

| Problem | Fix |
|---|---|
| `ghc: command not found` | Install GHC with GHCup, then open a new terminal |
| "No transactions file found" on start-up | Run the program from the project folder, the one that contains `data/` |
| `Could not find module 'Types'` | You forgot `-isrc` |
| A row disappeared after editing the CSV by hand | Read the start-up warning; it names the line and the problem |
| Garbled characters on the Windows console | Run `chcp 65001` first (the program itself only prints ASCII) |
| Windows blocks `expense-tracker.exe` ("Application Control policy") | Run without the .exe: `runghc -isrc src/Main.hs` |
| Web app on Windows: errors mentioning `WSAStartup`, `socket` or `ws2_32` | Start it with `-lws2_32` exactly as shown, or use `start-web.bat` |
| "address already in use" when starting the web app | Another copy is running; close it, or start on another port: `... WebServer.hs 9000` |

## License

Released under the [MIT License](LICENSE).
