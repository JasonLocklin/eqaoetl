# Is this computer ready to render the two documents? A failing test stops the run; a warning is something to look at.

test_that("R is recent enough", {
  expect_gte(getRversion(), MIN_R)
})

test_that("Quarto is installed", {
  quarto <- Sys.which("quarto")
  expect_true(
    nzchar(quarto),
    info = "Quarto is not on the PATH: install it from https://quarto.org and open a new terminal"
  )
  version <- trimws(system2(quarto, "--version", stdout = TRUE)[1])
  if (numeric_version(version) < MIN_QUARTO) {
    warning(
      "Quarto ",
      version,
      ": the documents were tested with 1.8; ",
      MIN_QUARTO,
      " or newer is expected"
    )
  }
})

test_that("the packages the two documents need are installed", {
  needed <- c(
    "DBI",
    "arrow",
    "dbplyr",
    "digest",
    "duckdb",
    "jsonlite",
    "knitr",
    "rmarkdown",
    "tidyverse",
    "yaml"
  )
  missing <- not_installed(needed)
  expect_length(missing, 0)
})

test_that("the packages of docs/ are installed (optional)", {
  missing <- not_installed(c("gt", "ggrepel", "rlang", "scales"))
  if (length(missing)) {
    warning("docs/ needs ", paste(missing, collapse = ", "))
  }
  succeed()
})

test_that("there is room and memory", {
  raw_gb <- sum(file.size(raw_files()), na.rm = TRUE) / 1024^3
  space <- free_gb()
  if (is.na(space) || space < max(MIN_FREE_GB, 3 * raw_gb)) {
    warning(sprintf(
      "free disk space is %s GB; keep at least %d GB and 3 times data_raw/ (%.2f GB)",
      format(space),
      MIN_FREE_GB,
      raw_gb
    ))
  }
  memory <- memory_gb()
  if (is.na(memory) || memory < MIN_MEMORY_GB) {
    warning(sprintf(
      "memory is %s GB; keep at least %d GB for the tidy document",
      format(memory),
      MIN_MEMORY_GB
    ))
  }
  succeed()
})

test_that("the dataset folder (EQAO_DATA, else data_clean/) can be written", {
  folder <- Sys.getenv("EQAO_DATA", file.path(root, "data_clean"))
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  probe <- file.path(folder, ".write_test")
  expect_true(file.create(probe))
  file.remove(probe)
})
