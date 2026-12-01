# Runs before the site is rendered (_quarto.yml, project: pre-render). It runs for the whole site only, not for one document.
# It runs the checks of tests/testthat/ (the computer, the package eqaoetl and the version this project was made with, then the names in data_raw/).
# A failed check stops the render with a message that says what to fix, before any document starts.

if (nzchar(Sys.getenv("QUARTO_PROJECT_RENDER_ALL"))) {
  testthat::test_dir(
    "tests/testthat",
    reporter = testthat::SummaryReporter$new(show_praise = FALSE),
    stop_on_failure = TRUE
  )
}
