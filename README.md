# EQAO dataset: from the files EQAO sends to tidy tables

Two Quarto documents turn the CSV files EQAO releases into a tidy, self-documenting dataset: parquet files, and a DuckDB database of views
over them. Each document explains what it does and ends with a **Verdict** on the health of the run; read the two reports as the audit of the run.
Nothing is changed in the files EQAO sent, and nothing is written when a check fails.

## First run

1. **Install** [R](https://cran.r-project.org) 4.3 or newer and [Quarto](https://quarto.org) 1.4 or newer (tested with R 4.5 and Quarto 1.8). On Windows, tick
   "add to PATH" for Quarto; open a **new** terminal afterwards (PowerShell, or the Terminal tab of RStudio) in this folder.
2. **Copy the EQAO files** into `data_raw/`, as received: CSVs, `.csv.gz`, or ZIPs of them, in any sub-folders (`data_raw/README.md`).
3. **Run everything**: `Rscript 00_run.R`. It installs the R packages that are missing, checks the computer and the file names in `data_raw/` (`tests/testthat/`; a failure says
   what to fix, and a file name that no spec recognises is listed: `spec/README.md` says how to add a rule for it), then builds the public dataset and the restricted one:
   `01_raw.qmd` and `02_tidy.qmd` for each. `Rscript 00_run.R restricted` builds one flow.
   Allow 10 to 20 minutes for both flows on a full set of school years, and keep the computer awake.
   To render one document yourself: `quarto render 02_tidy.qmd -P flow:public`.
4. **Read the Verdict** at the end of each report, in `reports/` (`public_01_raw.html`, `public_02_tidy.html`, `restricted_01_raw.html`, `restricted_02_tidy.html`; the minutes
   and verdicts of the run are in `reports/run_summary.csv`), below. Every line should say `OK`.
5. **Use the data**: `data_clean/restricted/` (and `data_clean/public/`), described under "What you get".

### Reading the Verdict

Each document ends with one line, for example **OK**: 0 error(s), 3 warning(s), 12 table(s) written.

| Verdict | Meaning | What to do |
|---|---|---|
| **OK** | No check found an error. | Read the warnings in the section above the Verdict: each says which file and what to look at. Stage 2 will run. |
| **ERRORS** | A check found something that makes the data untrustworthy. | Stage 2 refuses to start after stage 1 ERRORS, and writes no table after its own ERRORS. Every error is listed in the report with its file and a message: fix the cause (the spec or the file) and render again. |
| the render stops with a message (`NOTHING WAS BUILT ...`) | The document could not start (a missing file, a folder it did not write, stage 1 not run for this flow). | The message says what to do; nothing was written. |

The findings are also stored in `data_clean/<flow>/raw/_findings.parquet` and `data_clean/<flow>/_findings.parquet`.

### If something fails

| You see | Likely cause | Do this |
|---|---|---|
| `quarto: command not found` | Quarto is not on the PATH | Reinstall Quarto with "add to PATH" and open a new terminal; `quarto --version` should print a version. |
| `there is no package called ...` | An R package is missing | `Rscript 00_run.R` installs the missing packages |
| A file is "matched by no file rule" | EQAO named a file in a way the specs do not know | `spec/README.md`: add a file rule, or an ignore rule if the file is not wanted. |
| "no spec for the year in the file name" | A new school year | Copy last year's spec, `spec/README.md`, "Updating for a new school year". |
| `02_tidy.qmd` runs out of memory | Not enough RAM | Close other programs or use a machine with at least 8 GB. DuckDB spills what does not fit to `data_clean/<flow>/_tmp`; keep free disk space. |
| "holds files this document did not write" | Something else is in `data_clean/<flow>/raw/` | Move it away; that folder is rebuilt from scratch every time. |
| Anything else | | Keep the reports (`reports/`) and the terminal output, and send them with `Rscript -e "sessionInfo()"`. Do not send the data. |

## Folder map

```
README.md          this page
00_run.R           the one command: installs the packages, checks the computer and the files, renders the four reports into reports/
01_raw.qmd         stage 1: every CSV as a parquet file of the same cells, and a report of what was found
02_tidy.qmd        stage 2: names and values made readable, the tidy tables, the checks, the database
R/                 the helper functions both documents load: spec.R (spec reader and file-name rules), lint.R (spec linter),
                   files.R (find, classify and read the files), tables.R (table names, keys, descriptions), catalog.R (the database)
spec/              one hand-written YAML per school year, and tidy.yaml with what does not change; spec/README.md says how to update one
docs/              what you do with the dataset: examples.qmd, example_report.qmd, dictionary.qmd
tests/testthat/    the checks 00_run.R makes first: the computer, and the file names in data_raw/
reports/           the four reports of the last run, and run_summary.csv (not tracked by git)
data_raw/          PUT THE EQAO FILES HERE (not tracked by git: student data)
data_clean/        WHAT IS WRITTEN: restricted/ and public/ (not tracked by git)
```

## Two flows

Each is built into its own folder so that the public one can be shared by itself.

| Flow | Reads | Folder |
|---|---|---|
| `restricted` (the default) | the unsuppressed files and the student-level files | `data_clean/restricted/` (holds student data: do not share) |
| `public` | the suppressed files only; an unsuppressed file is never opened | `data_clean/public/` |

Build `public` first when you want both: `02_tidy.qmd` of the restricted flow then shows the finished public dataset beside it
(`public_results`, `public_source_files`, `all_results`). Other folders: `-P csvs:<folder of EQAO files>`, `-P data:<dataset folder>`,
`-P spec:<spec folder>`.

## What you get

```
data_clean/restricted/
  <table>.parquet        the tidy tables: results, students, student_results, student_answers, student_missing, source_files,
                         source_dictionary, label_codes; and dictionary.parquet describing every table, view, column and macro
  <view>.parquet         the convenience views as files (results_current, board_results, numbers, schools, boards, coverage,
                         student_current_results, all_results), so arrow and Power BI need not open eqao.duckdb;
                         stage 2 option `-P view_files:false` leaves them out
  eqao.duckdb            views only: main.<table> over those files, convenience views and macros, raw.<file> over raw/
  raw/<name>.parquet     one parquet file per CSV: the same name, the same cells (all text), the same columns
  raw/_files, _columns, _inventory, _findings   what stage 1 found: files, columns (header as written and what the spec makes of it)
  _findings.parquet      what stage 2 checked
```

One table: read `<table>.parquet` (arrow, pandas, DuckDB). Several, or the raw files too: open `eqao.duckdb` read-only, from the dataset
folder, or run `SET file_search_path = '<the folder>'` first. The database holds no data: delete it and the parquet files are all there is (the macros are the one thing only the database has).
The student tables exist in the restricted flow only. Every table and column is described in `dictionary.parquet` and in the parquet file
metadata, so the data documents itself.

## Use it

Render from `docs/` (each reads `../data_clean/restricted`; `-P dataset:<folder>` points it elsewhere). They need the packages marked
optional by `00_run.R`.

| Document | What it is |
|---|---|
| `docs/examples.qmd` | one worked analysis per common analyst question |
| `docs/example_report.qmd` | a board report (the legacy report, rebuilt on the tidy tables); it needs a board's own Grade 3 to 10 results, so it stops with a message on a dataset without them |
| `docs/dictionary.qmd` | every table, view and macro, with the codes that occur and the changes between years |

## Names that changed in this version

If you have used an earlier build of this dataset: question indicators are now words (`interest_math_favourite`, not `interest_mathfavourite`),
the respondents of a questionnaire theme are `respondents_<theme>`, the OSSLT outcome is `not_yet_successful`, and `org_id` is filled for Grade 10
(a school's school mident, a board's board mident, `0` for the province) instead of `none`. `docs/indicator_names.csv` lists every earlier indicator
name and its new one (`docs/dictionary.qmd` shows the table). Render again: the files in `data_clean/` of an earlier build carry the earlier names.

## Where the logic is

| To change | Look in |
|---|---|
| What counts as a file, an expected file, an ignored file | `01_raw.qmd` section 2 (the rules are the spec's `files` and `ignore`) |
| What is checked about a file's header and cells | `01_raw.qmd` section 3 |
| How a number or a code is read | `02_tidy.qmd` sections 3 and 4 |
| How the numbers of a cell are paired | `02_tidy.qmd` section 4 (`results-pair`) |
| The back-fill of the achievement level | `02_tidy.qmd` section 5 (`backfill`) |
| What is checked about the result | `02_tidy.qmd` section 7 |
| How a school year's files and columns are read | `spec/<school_year>.yaml` (`spec/README.md`); lint an edit with `Rscript spec/lint_spec.R spec/<year>.yaml` |

## Tested with

R 4.5.3, Quarto 1.8.25, and these packages: arrow 23.0.1, DBI 1.3.0, dbplyr 2.5.2, digest 0.6.39, duckdb 1.4.4, jsonlite 2.0.0, knitr 1.51,
rmarkdown 2.30, tidyverse 2.0.0 (dplyr 1.2.0, readr 2.2.0, ...), yaml 2.3.12; optional: gt 1.3.0, ggrepel 0.9.8, scales 1.4.0. Other versions
are not refused. Line endings are LF on every platform (`.gitattributes`), so the files are the same on Windows.
