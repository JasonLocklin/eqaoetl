#!/usr/bin/env Rscript
# Lint one year's spec before running the documents. Usage, from the top folder (the one with _quarto.yml):
#   Rscript spec/lint_spec.R spec/2025-2026.yaml [spec/2024-2025.yaml]
# The second spec is optional: with it, the differences from that (previous) year are printed as notes.
# Exit status 1 if any error is found.
args <- commandArgs(trailingOnly = TRUE)
if (!length(args) %in% 1:2) {
  stop(
    "usage: Rscript spec/lint_spec.R <spec.yaml> [<previous spec.yaml>]",
    call. = FALSE
  )
}
here <- dirname(sub(
  "^--file=",
  "",
  grep("^--file=", commandArgs(), value = TRUE)[1]
))
source(file.path(here, "..", "R", "spec.R"))
source(file.path(here, "..", "R", "lint.R"))

findings <- lint_file(args[1], if (length(args) == 2) args[2])
if (nrow(findings) == 0) {
  cat("spec ok: no findings\n")
} else {
  print_findings(findings, widths = c(5, 14, 28))
}
errors <- sum(findings$severity == "error")
cat(sprintf(
  "%d error(s), %d note(s)\n",
  errors,
  sum(findings$severity == "note")
))
quit(status = as.integer(errors > 0))
