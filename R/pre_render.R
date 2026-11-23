# Runs before the site is rendered (_quarto.yml, project: pre-render). It runs for the whole site only, not for one document.
# It installs the R packages that are missing. Then it runs the checks of tests/testthat/ (the computer, then the names in data_raw/).
# A failed check stops the render with a message that says what to fix, before any document starts.

if (nzchar(Sys.getenv("QUARTO_PROJECT_RENDER_ALL"))) {
  # The packages are listed in DESCRIPTION (Imports for the documents, Suggests for the checks).
  description <- read.dcf("DESCRIPTION", c("Imports", "Suggests"))
  entries <- trimws(unlist(strsplit(na.omit(c(description)), ",")))
  # an entry is `name` or `name (>= version)`
  parts <- regmatches(
    entries,
    regexec("^([A-Za-z0-9.]+)\\s*(?:\\(>=\\s*([0-9.]+)\\))?$", entries, perl = TRUE)
  )
  package_names <- vapply(parts, `[`, character(1), 2)
  minimums <- vapply(parts, `[`, character(1), 3)
  if (!requireNamespace("pak", quietly = TRUE)) {
    install.packages("pak", repos = "https://cloud.r-project.org")
  }
  # missing, or older than the minimum (a package that is installed but too old is not upgraded by installing what is missing)
  usable <- mapply(
    function(name, minimum) {
      requireNamespace(name, quietly = TRUE) &&
        (!nzchar(minimum) || packageVersion(name) >= minimum)
    },
    package_names,
    minimums
  )
  if (!all(usable)) {
    pak::pak(package_names[!usable])
  }
  testthat::test_dir(
    "tests/testthat",
    reporter = "summary",
    stop_on_failure = TRUE
  )
}
