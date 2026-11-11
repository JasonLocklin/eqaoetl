# Runs before the site is rendered (_quarto.yml, project: pre-render). It runs for the whole site only, not for one document.
# It installs the R packages that are missing. Then it runs the checks of tests/testthat/ (the computer, then the names in data_raw/).
# A failed check stops the render with a message that says what to fix, before any document starts.

if (nzchar(Sys.getenv("QUARTO_PROJECT_RENDER_ALL"))) {
  packages <- c(
    "DBI",
    "arrow",
    "dbplyr",
    "digest",
    "duckdb",
    "jsonlite",
    "knitr",
    "rmarkdown",
    "tidyverse",
    "yaml",
    "testthat", # the build documents and the checks
    "gt",
    "ggrepel",
    "rlang",
    "scales" # the examples and the example report
  )
  if (!requireNamespace("pak", quietly = TRUE)) {
    install.packages("pak", repos = "https://cloud.r-project.org")
  }
  missing <- packages[
    !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
  ]
  if (length(missing)) {
    pak::pak(missing)
  }
  testthat::test_dir(
    "tests/testthat",
    reporter = "summary",
    stop_on_failure = TRUE
  )
}
