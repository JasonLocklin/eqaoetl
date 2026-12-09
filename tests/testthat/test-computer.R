# Is this computer ready to render the four build documents? A failing test stops the run. A warning is something to look at.

test_that("R is recent enough", {
  expect_gte(getRversion(), MIN_R)
})

test_that("Quarto is installed, and recent enough", {
  quarto <- Sys.which("quarto")
  if (!nzchar(quarto)) {
    fail("Quarto is not on the PATH: install it from https://quarto.org and open a new terminal")
    return()
  }
  version <- trimws(system2(quarto, "--version", stdout = TRUE)[1])
  # Quarto 2 prints words before the number ("q2 (quarto 2) 2.0.52-nightly")
  number <- regmatches(version, regexpr("[0-9]+(\\.[0-9]+)+", version))
  expect_true(
    numeric_version(number) >= MIN_QUARTO,
    info = paste0(
      "Quarto ",
      version,
      " is too old: install ",
      MIN_QUARTO,
      " or newer from https://quarto.org"
    )
  )
})

test_that("the packages DESCRIPTION names are installed, and recent enough", {
  needed <- read.dcf(file.path(root, "DESCRIPTION"), "Imports")[[1]]
  entries <- trimws(strsplit(needed, ",")[[1]])
  # an entry is `name` or `name (>= version)`
  names <- sub("\\s*\\(.*", "", entries)
  minimums <- ifelse(grepl("\\(", entries), sub(".*>=\\s*([0-9.]+).*", "\\1", entries), "0")
  usable <- mapply(
    function(name, minimum) {
      requireNamespace(name, quietly = TRUE) && packageVersion(name) >= minimum
    },
    names,
    minimums
  )
  expect_true(
    all(usable),
    info = paste0(
      "missing or too old: ",
      paste(names[!usable], collapse = ", "),
      ". Install them in R with pak::local_install_deps(\".\")"
    )
  )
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

test_that("the dataset folder (EQAO_DATA, else data/) can be written", {
  # as the build reads it: a relative path is relative to the project folder
  folder <- Sys.getenv("EQAO_DATA")
  if (!nzchar(folder)) {
    folder <- "data"
  }
  if (!grepl("^(/|~|[A-Za-z]:|\\\\)", folder)) {
    folder <- file.path(root, folder)
  }
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  probe <- file.path(folder, ".write_test")
  expect_true(file.create(probe))
  file.remove(probe)
})
