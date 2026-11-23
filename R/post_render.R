# Runs after the site is rendered (_quarto.yml, project: post-render). It runs for the whole site only.
# A build document that did not end with the verdict OK fails the render, so a script or a scheduled job sees it. The reports are in the site either way.

if (nzchar(Sys.getenv("QUARTO_PROJECT_RENDER_ALL"))) {
  source("R/dictionary.R") # eqao_root(): the data folder
  source("R/build.R")
  verdicts <- build_verdicts()
  if (!build_ok(verdicts)) {
    print(as.data.frame(verdicts), row.names = FALSE)
    stop(
      "A build document did not end with the verdict OK: read its report in the site (the Build page lists them).",
      call. = FALSE
    )
  }
}
