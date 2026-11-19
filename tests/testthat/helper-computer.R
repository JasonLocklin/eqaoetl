# Helpers of the setup tests. `root` is the folder that holds _quarto.yml (testthat runs in tests/testthat/).
root <- normalizePath(file.path("..", ".."), winslash = "/")

MIN_R <- "4.3.0"
MIN_QUARTO <- "1.4"
MIN_FREE_GB <- 5
MIN_MEMORY_GB <- 8

# Free disk space of the drive the folder is on, in GB. NA when it cannot be read.
free_gb <- function() {
  tryCatch(
    if (.Platform$OS.type == "windows") {
      drive <- substr(root, 1, 1)
      out <- system2(
        "powershell",
        c("-NoProfile", "-Command", sprintf("(Get-PSDrive %s).Free", drive)),
        stdout = TRUE
      )
      as.numeric(out[1]) / 1024^3
    } else {
      as.numeric(strsplit(
        system2("df", c("-Pk", shQuote(root)), stdout = TRUE)[2],
        " +"
      )[[1]][4]) /
        1024^2
    },
    error = \(e) NA_real_,
    warning = \(w) NA_real_
  )
}

# Installed memory in GB. NA when it cannot be read.
memory_gb <- function() {
  tryCatch(
    if (.Platform$OS.type == "windows") {
      out <- system2(
        "powershell",
        c(
          "-NoProfile",
          "-Command",
          "(Get-CimInstance Win32_ComputerSystem).TotalPhysicalMemory"
        ),
        stdout = TRUE
      )
      as.numeric(out[1]) / 1024^3
    } else if (file.exists("/proc/meminfo")) {
      as.numeric(sub(
        "[^0-9]*([0-9]+).*",
        "\\1",
        grep("^MemTotal", readLines("/proc/meminfo"), value = TRUE)
      )) /
        1024^2
    } else {
      as.numeric(system2("sysctl", c("-n", "hw.memsize"), stdout = TRUE)) /
        1024^3
    },
    error = \(e) NA_real_,
    warning = \(w) NA_real_
  )
}

# The files in data_raw/ (the README and .gitkeep are not data).
raw_files <- function() {
  paths <- list.files(
    file.path(root, "data_raw"),
    recursive = TRUE,
    full.names = TRUE
  )
  paths[!basename(paths) %in% c("README.md", ".gitkeep")]
}

# The names of the EQAO files in data_raw/: loose CSVs and gzipped CSVs, and the members of ZIPs.
# This looks one level into a ZIP. The raw build document also opens a ZIP inside a ZIP.
raw_names <- function(paths) {
  loose <- paths[grepl("\\.csv(\\.gz)?$", paths, ignore.case = TRUE)]
  zips <- paths[grepl("\\.zip$", paths, ignore.case = TRUE)]
  members <- unlist(lapply(zips, \(z) {
    tryCatch(utils::unzip(z, list = TRUE)$Name, error = \(e) character())
  }))
  names <- basename(c(loose, members))
  sub(
    "\\.gz$",
    "",
    names[grepl("\\.csv(\\.gz)?$", names, ignore.case = TRUE)],
    ignore.case = TRUE
  )
}

# The packages of `packages` that are not installed.
not_installed <- function(packages) {
  packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
}
