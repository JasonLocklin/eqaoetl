# Where the dataset is, and what is in it. The documents load this file through R/load.R.
#
# The dataset folder of a flow is <EQAO_DATA>/<flow>, where EQAO_DATA is an environment variable (set it once, in ~/.Renviron:
# EQAO_DATA=/path/to/the/folder/that/holds/restricted/and/public). Without it, `root` falls back to data/ in the project folder, the
# folder the build documents write when they too are run without EQAO_DATA.

# The project folder: the nearest folder, from the working folder up, that holds _quarto.yml (the documents of dictionary/ and docs/ run one
# level below it).
project_dir <- function() {
  tryCatch(
    rprojroot::find_root(rprojroot::has_file("_quarto.yml")),
    error = \(e) normalizePath(getwd(), winslash = "/")
  )
}

# The version of this project: DESCRIPTION's.
eqaoetl_version <- function() {
  read.dcf(file.path(project_dir(), "DESCRIPTION"), "Version")[[1]]
}

# The folder that holds the datasets of the flows: EQAO_DATA, else data/ in the project folder. A relative path is relative to the
# project folder, which is where the build documents run, whatever folder the document that asks runs in.
eqao_root <- function() {
  folder <- Sys.getenv("EQAO_DATA")
  if (!nzchar(folder)) {
    return(file.path(project_dir(), "data"))
  }
  if (grepl("^(/|~|[A-Za-z]:|\\\\)", folder)) {
    folder
  } else {
    file.path(project_dir(), folder)
  }
}

# The folder of one flow's dataset ("restricted" or "public").
eqao_dir <- function(flow = "restricted", root = eqao_root()) {
  folder <- file.path(root, flow)
  if (!file.exists(file.path(folder, "_status.txt"))) {
    stop(
      "There is no ",
      flow,
      " dataset in ",
      normalizePath(folder, mustWork = FALSE, winslash = "/"),
      ". Is EQAO_DATA set (Sys.getenv(\"EQAO_DATA\"))? ",
      "Has the site been built (the Build page)?",
      call. = FALSE
    )
  }
  folder
}

# A read-only DuckDB connection to the dataset of one flow, with the tables pointed at their parquet files.
eqao_connect <- function(flow = "restricted", root = eqao_root()) {
  folder <- normalizePath(eqao_dir(flow, root), winslash = "/")
  con <- DBI::dbConnect(
    duckdb::duckdb(),
    file.path(folder, "eqao.duckdb"),
    read_only = TRUE
  )
  DBI::dbExecute(
    con,
    paste0("SET file_search_path = ", DBI::dbQuoteString(con, folder))
  )
  con
}

# DuckDB's name of a column type as the one letter that readr and vroom use in `col_types`.
# The letters are c character, i integer, d double, l logical, D date, t time, T date-time. A type with no such letter (a list, a decimal
# with a scale) keeps its DuckDB name.
type_letter <- function(type) {
  letters <- c(
    VARCHAR = "c",
    TINYINT = "i",
    SMALLINT = "i",
    INTEGER = "i",
    BIGINT = "i",
    UTINYINT = "i",
    USMALLINT = "i",
    UINTEGER = "i",
    UBIGINT = "i",
    FLOAT = "d",
    DOUBLE = "d",
    BOOLEAN = "l",
    DATE = "D",
    TIME = "t",
    TIMESTAMP = "T"
  )
  found <- unname(letters[toupper(type)])
  ifelse(is.na(found), type, found)
}
