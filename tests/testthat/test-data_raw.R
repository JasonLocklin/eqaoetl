# Does data_raw/ hold EQAO files that the specs recognise? Reads file names only (and the names inside ZIPs).

test_that("data_raw/ holds files", {
  expect_gt(
    length(raw_files()),
    0,
    label = "files in data_raw/ (put the CSVs, gzipped CSVs or ZIPs that EQAO sent there; see data_raw/README.md)"
  )
})

test_that("every file name is recognised by a spec", {
  skip_if(length(raw_files()) == 0, "data_raw/ is empty")
  suppressPackageStartupMessages(library(tidyverse))
  source(file.path(root, "R", "spec.R"))
  source(file.path(root, "R", "files.R"))
  specs <- map(
    list.files(
      file.path(root, "spec"),
      pattern = "^[0-9]{4}-[0-9]{4}\\.yaml$",
      full.names = TRUE
    ),
    read_spec
  )

  names <- raw_names(raw_files())
  expect_gt(
    length(names),
    0,
    label = "CSV, gzipped CSV or ZIP of CSVs among the files of data_raw/"
  )
  classified <- classify_files(names, specs)
  to_read <- filter(classified, action == "load")
  message(sprintf(
    "%d distinct file name(s): %d to read, %d ignored by the specs; %d unsuppressed (restricted flow), %d suppressed (public flow)",
    nrow(classified),
    nrow(to_read),
    sum(classified$action == "ignored"),
    sum(str_sub(to_read$release, -1) == "0"),
    sum(str_sub(to_read$release, -1) == "1")
  ))

  errors <- filter(classified, action == "error")
  listing <- paste(
    utils::capture.output(print(
      as.data.frame(head(select(errors, file_name, problem), 15)),
      row.names = FALSE
    )),
    collapse = "\n"
  )
  expect_equal(
    nrow(errors),
    0,
    info = paste0(
      "files the specs do not recognise (spec/README.md says how to add a rule):\n",
      listing
    )
  )
  expect_length(
    setdiff(unique(classified$file_year), c(NA, map_int(specs, "file_year"))),
    0
  )
})
