# Is this computer ready to render the two documents? A failing test stops the run. A warning is something to look at.

test_that("R is recent enough", {
  expect_gte(getRversion(), MIN_R)
})

test_that("Quarto is installed, and recent enough", {
  quarto <- Sys.which("quarto")
  expect_true(
    nzchar(quarto),
    info = "Quarto is not on the PATH: install it from https://quarto.org and open a new terminal"
  )
  version <- trimws(system2(quarto, "--version", stdout = TRUE)[1])
  expect_true(
    numeric_version(version) >= MIN_QUARTO,
    info = paste0(
      "Quarto ",
      version,
      " is too old: install ",
      MIN_QUARTO,
      " or newer from https://quarto.org"
    )
  )
})

test_that("the package eqaoetl is installed, and this folder holds the files it ships", {
  expect_true(
    requireNamespace("eqaoetl", quietly = TRUE),
    info = "the package eqaoetl is not installed: setup.qmd, step 1, says how"
  )
  expect_true(
    nzchar(eqaoetl::project_version(root)),
    info = "this folder was not made by eqaoetl::eqao_project(): make a new folder with it (setup.qmd, step 1)"
  )
  expect_no_error(eqaoetl::stop_if_stale(root))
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

test_that("the dataset folder (EQAO_DATA, else data/ beside etl/) can be written", {
  folder <- Sys.getenv("EQAO_DATA", file.path(dirname(root), "data"))
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  probe <- file.path(folder, ".write_test")
  expect_true(file.create(probe))
  file.remove(probe)
})
