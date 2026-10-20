#!/usr/bin/env Rscript
# Build the dataset: check the computer and the files, render the four reports, keep them, time them.
#   Rscript 00_run.R                     both flows: public, then restricted
#   Rscript 00_run.R restricted          one flow
#   Rscript 00_run.R public --memory=3GB   a smaller DuckDB memory limit for 02_tidy.qmd (default 6GB)
# Run it from this folder. It installs the R packages that are missing (pak), runs tests/testthat/ (the computer, then the names in data_raw/),
# and renders, per flow, 01_raw.qmd then 02_tidy.qmd. The reports are moved to reports/<flow>_01_raw.html and reports/<flow>_02_tidy.html;
# the verdicts and minutes of the run are in reports/run_summary.csv. Stops at the first failed check or Verdict other than OK.

args <- commandArgs(trailingOnly = TRUE)
memory <- sub("^--memory=", "", grep("^--memory=", args, value = TRUE))
flows <- setdiff(args, grep("^--", args, value = TRUE))
if (!length(flows)) flows <- c("public", "restricted")
stopifnot("flows are 'public' and 'restricted'" = all(flows %in% c("public", "restricted")))
stopifnot("run this from the folder that holds 01_raw.qmd (Rscript 00_run.R)" = file.exists("01_raw.qmd"))

# ---- packages and checks ------------------------------------------------------------------------------------

packages <- c(
  "DBI", "arrow", "dbplyr", "digest", "duckdb", "jsonlite", "knitr", "rmarkdown", "tidyverse", "yaml", "testthat", # the documents and the checks
  "gt", "ggrepel", "rlang", "scales" # docs/ only
)
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak", repos = "https://cloud.r-project.org")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) pak::pak(missing)

testthat::test_dir("tests/testthat", reporter = "summary", stop_on_failure = TRUE)

# ---- the four reports ---------------------------------------------------------------------------------------

quarto <- Sys.which("quarto")
dir.create("reports", showWarnings = FALSE)
first_line <- \(folder) readLines(file.path(folder, "_status.txt"), n = 1)

# Render one document for one flow, move its report to reports/, and return the minutes it took.
render <- function(document, flow, ...) {
  started <- Sys.time()
  status <- system2(quarto, c("render", document, "-P", paste0("flow:", flow), ...))
  minutes <- as.numeric(difftime(Sys.time(), started, units = "mins"))
  report <- sub("\\.qmd$", ".html", document)
  if (file.exists(report)) file.rename(report, file.path("reports", paste0(flow, "_", report)))
  if (status != 0) stop(document, " (", flow, ") stopped: see the messages above", call. = FALSE)
  minutes
}

summary_rows <- list()
for (flow in flows) {
  raw_minutes <- render("01_raw.qmd", flow)
  raw_verdict <- first_line(file.path("data_clean", flow, "raw"))
  summary_rows[[length(summary_rows) + 1]] <- data.frame(flow, document = "01_raw.qmd", verdict = raw_verdict, minutes = round(raw_minutes, 1))
  if (raw_verdict != "OK") break
  tidy_minutes <- render("02_tidy.qmd", flow, if (length(memory)) c("-P", paste0("memory:", memory)))
  tidy_verdict <- first_line(file.path("data_clean", flow))
  summary_rows[[length(summary_rows) + 1]] <- data.frame(flow, document = "02_tidy.qmd", verdict = tidy_verdict, minutes = round(tidy_minutes, 1))
  if (tidy_verdict != "OK") break
}
run_summary <- do.call(rbind, summary_rows)
write.csv(run_summary, file.path("reports", "run_summary.csv"), row.names = FALSE)
print(run_summary, row.names = FALSE)
ok <- nrow(run_summary) == 2 * length(flows) && all(run_summary$verdict == "OK")
cat(if (ok) "\nAll verdicts OK. Reports are in reports/.\n" else "\nNot OK: read the reports in reports/ (the Verdict at the end of each).\n")
quit(status = as.integer(!ok))
