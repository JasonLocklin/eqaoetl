# Runs after the site is rendered (_quarto.yml, project: post-render). It runs for the whole site only.
# A build document that did not end with the verdict OK fails the render, so a script or a scheduled job sees it. The reports are in the
# site either way.

# The build profile (R/pre_render.R) skips it: the verdicts are checked once, after the whole site.
if (nzchar(Sys.getenv("QUARTO_PROJECT_RENDER_ALL")) && Sys.getenv("QUARTO_PROFILE") != "build") {
  source("R/load.R")
  verdicts <- build_verdicts()
  if (!build_ok(verdicts)) {
    print(as.data.frame(verdicts), row.names = FALSE)
    stop(
      "A build document did not end with the verdict OK: read its report in the site (the Build page lists them).",
      call. = FALSE
    )
  }
}
