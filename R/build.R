# What the build page and the render scripts need to know about the four build documents. Each document ends by writing a
# `_status.txt` in the folder it built. Line 1 is the verdict (OK or ERRORS). Line 2 is the flow. Line 3 is the minutes it took.
# The four, in the order they are rendered: the public flow first (the restricted tidy document shows it beside its own tables).

build_documents <- function() {
  tibble::tibble(
    flow = c("public", "public", "restricted", "restricted"),
    stage = c("raw", "tidy", "raw", "tidy"),
    document = c(
      "01_raw_public.qmd",
      "02_tidy_public.qmd",
      "01_raw_restricted.qmd",
      "02_tidy_restricted.qmd"
    )
  )
}

# The data folder: the environment variable EQAO_DATA, else data_clean/ beside the documents.
eqao_data <- function() {
  folder <- Sys.getenv("EQAO_DATA")
  if (nzchar(folder)) folder else "data_clean"
}

# The verdict, the minutes, and the errors and warnings of each of the four documents. A document that has not written its
# status file (it was not run, or stopped before its Verdict) has the verdict "NOT RUN".
build_verdicts <- function(root = eqao_data()) {
  documents <- build_documents()
  one <- function(flow, stage) {
    folder <- if (stage == "raw") {
      file.path(root, flow, "raw")
    } else {
      file.path(root, flow)
    }
    status <- file.path(folder, "_status.txt")
    findings <- file.path(folder, "_findings.parquet")
    lines <- if (file.exists(status)) readLines(status) else character()
    severity <- if (file.exists(findings)) {
      arrow::read_parquet(findings, col_select = "severity")$severity
    } else {
      character()
    }
    tibble::tibble(
      verdict = if (length(lines)) lines[1] else "NOT RUN",
      minutes = if (length(lines) >= 3) as.numeric(lines[3]) else NA_real_,
      errors = sum(severity == "error"),
      warnings = sum(severity == "warning")
    )
  }
  dplyr::bind_cols(
    documents,
    purrr::map2(documents$flow, documents$stage, one) |> purrr::list_rbind()
  )
}

# TRUE when all four documents ended OK.
build_ok <- function(verdicts) {
  nrow(verdicts) == 4 && all(verdicts$verdict == "OK")
}
