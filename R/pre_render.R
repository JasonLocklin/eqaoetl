# Runs before the site is rendered (_quarto.yml, project: pre-render). It runs for the whole site only, not for one document.
# It runs the checks of tests/testthat/ (the computer, the packages DESCRIPTION names, then the names in data_raw/).
# A failed check stops the render with a message that says what to fix, before any document starts.
# Then it builds the dataset: it renders the four build documents of the build profile (_quarto-build.yml), one at a time in its order,
# so the build ends before the pages that read it start. One at a time: Quarto 2 adds a profile's render list to the site's, so a render of
# the whole profile would start every page. Those renders run this script too, as the profile "build", and it does nothing more there.

if (nzchar(Sys.getenv("QUARTO_PROJECT_RENDER_ALL")) && Sys.getenv("QUARTO_PROFILE") != "build") {
  testthat::test_dir(
    "tests/testthat",
    reporter = testthat::SummaryReporter$new(show_praise = FALSE),
    stop_on_failure = TRUE
  )
  # the Quarto that runs this render (Quarto 1 says where it is; otherwise the one on the PATH)
  bin <- Sys.getenv("QUARTO_BIN_PATH")
  quarto <- if (nzchar(bin)) file.path(bin, "quarto") else "quarto"
  for (document in yaml::read_yaml("_quarto-build.yml")$project$render) {
    if (system2(quarto, c("render", document, "--profile", "build")) != 0) {
      stop(document, " did not render: the message above says why.", call. = FALSE)
    }
  }
}
