# ---- the checks of the build: one row each -----------------------------------------------------------------------------------------------
# What each check tests, in the words the build pages show. `check` is the name a finding carries, and `flows` says where it can run (the
# student-level files exist in the restricted flow only). A check that finds nothing leaves no finding, so this list is how a page names it.
# Every finding of the documents is made by OnSchools's `flag()`. check_table() shows a finding whose check is not here as a row of its own.
# nolint start: commas_linter, line_length_linter. The columns stay aligned to read as a table.
BUILD_CHECKS <- tibble::tribble(
  ~stage , ~check                   , ~flows       , ~what                                                                                                         ,
  "raw"  , "no_files"               , "both"       , "the folder holds at least one EQAO file"                                                                     ,
  "raw"  , "file_unreadable"        , "both"       , "every file can be read to the end (not truncated, not larger than R can hold)"                               ,
  "raw"  , "zip_unreadable"         , "both"       , "every ZIP can be listed and opened"                                                                          ,
  "raw"  , "name_clash"             , "both"       , "a name found more than once holds the same bytes every time"                                                 ,
  "raw"  , "not_csv"                , "both"       , "every file in the folder is a CSV file"                                                                      ,
  "raw"  , "unexpected_file"        , "both"       , "every file name is explained by a rule of the spec"                                                          ,
  "raw"  , "files_found"            , "both"       , "every kind of file read in one year is read in the other years (by rule, organisation level and language)"   ,
  "raw"  , "convert_failed"         , "both"       , "every file decodes and parses as a CSV"                                                                      ,
  "raw"  , "empty_file"             , "both"       , "no file is empty"                                                                                            ,
  "raw"  , "line_count"             , "both"       , "the lines of a file are its rows (no quote swallowed lines)"                                                 ,
  "raw"  , "rows_fit_header"        , "both"       , "every row has as many cells as the header"                                                                   ,
  "raw"  , "duplicate_columns"      , "both"       , "a column name repeated in a header repeats the same values"                                                  ,
  "raw"  , "columns_known"          , "both"       , "every column of a header is explained by one family of the spec, and every column the spec expects is there" ,
  "raw"  , "release_marker"         , "both"       , "the ApplySuppression column agrees with the release digit of the name"                                       ,
  "raw"  , "suppression_token"      , "both"       , "an unsuppressed file holds no suppression token"                                                             ,
  "tidy" , "file_unmapped"          , "both"       , "every file has at least one column the spec maps"                                                            ,
  "tidy" , "column_unmapped"        , "both"       , "every column of every file is mapped by the spec"                                                            ,
  "tidy" , "stat_missing"           , "both"       , "every results column has a statistic (count, percent, ...)"                                                  ,
  "tidy" , "cells_complete"         , "both"       , "every cell of every file was unpivoted (rows times mapped columns)"                                          ,
  "tidy" , "unknown_code"           , "both"       , "every coded value has a label in its label set"                                                              ,
  "tidy" , "id_conflict"            , "both"       , "two columns that become one id column hold the same value"                                                   ,
  "tidy" , "numbers"                , "both"       , "every number is a number, a suppression token or empty"                                                      ,
  "tidy" , "repeated_rows"          , "both"       , "no row appears twice in a file"                                                                              ,
  "tidy" , "reconcile"              , "both"       , "numbers read = numbers kept + copies collapsed"                                                              ,
  "tidy" , "reconcile_wide"         , "both"       , "cells and values read = rows and values of published_cells"                                                  ,
  "tidy" , "numbers_agree"          , "both"       , "the same number published in two files has the same value"                                                   ,
  "tidy" , "attributes_agree"       , "both"       , "the same number is described alike in two files"                                                             ,
  "tidy" , "org_id"                 , "both"       , "every row has an org_id, and a school has one"                                                               ,
  "tidy" , "flow"                   , "both"       , "no suppressed value in the restricted flow, no student rows in the public flow"                              ,
  "tidy" , "values"                 , "both"       , "a value is empty exactly where its reason says so; a file is not mostly empty"                               ,
  "tidy" , "key"                    , "both"       , "the key of every table is never empty and unique"                                                            ,
  "tidy" , "school_board"           , "both"       , "a school number belongs to one board in each school year, in every table"                                    ,
  "tidy" , "lossless"               , "both"       , "every published number is in an analysis table or on a named exclusion"                                      ,
  "tidy" , "derived"                , "both"       , "the tables made from published_cells account for its rows and numbers"                                       ,
  "tidy" , "sum_participation"      , "both"       , "participation statuses add up to the registered count"                                                       ,
  "tidy" , "sum_levels"             , "both"       , "the outcomes add up to the fully participating count"                                                        ,
  "tidy" , "sum_met_standard"       , "both"       , "met standard is level 3 plus level 4"                                                                        ,
  "tidy" , "sum_board_schools"      , "both"       , "a board's count is the sum of its schools'"                                                                  ,
  "tidy" , "sum_windows"            , "both"       , "a last-year count equals the earlier year's current count"                                                   ,
  "tidy" , "sum_cohort_levels"      , "both"       , "a cohort file's levels equal the levels table"                                                               ,
  "tidy" , "sum_transitions"        , "both"       , "the transitions add up to the matched count"                                                                 ,
  "tidy" , "empty_table"            , "both"       , "every table has rows"                                                                                        ,
  "tidy" , "file_reaches_output"    , "both"       , "every file that has rows reaches the output"                                                                 ,
  "tidy" , "eqao_yearly_student_id" , "restricted" , "every student record has a student id"                                                                       ,
  "tidy" , "student_rows"           , "restricted" , "the student rows kept are the rows read"                                                                     ,
  "tidy" , "field_conflict"         , "restricted" , "a student field has one value per record"                                                                    ,
  "tidy" , "student_results"        , "restricted" , "the result rows of the student tables add up"                                                                ,
  "tidy" , "backfill"               , "restricted" , "a back-filled result has a level"                                                                            ,
  "tidy" , "backfill_replaced"      , "restricted" , "a level that another file replaces is counted (a note), and the file's own stays in level_in_file"           ,
  "tidy" , "org_flags"              , "restricted" , "the organisation flags of a record agree"                                                                    ,
  "tidy" , "active_record"          , "restricted" , "a Grade 10 student has one counted attempt"                                                                  ,
  "tidy" , "counted_attempt"        , "restricted" , "a student with two included records (reported)"                                                              ,
  "tidy" , "iprc_folded"            , "restricted" , "the 2021-2022 IPRC columns fold into one"                                                                    ,
  "tidy" , "missing_reasons"        , "restricted" , "no reason beside a value"                                                                                    ,
  "tidy" , "count_model"            , "restricted" , "the counting columns against the counts EQAO publishes"
)
# nolint end

# What the build page and the render scripts need to know about the four build documents. Each document ends by writing a
# `_status.txt` in the folder it built. Line 1 is the verdict (OK or ERRORS). Line 2 is the flow. Line 3 is the minutes it took.
# The four, in the order they are rendered: the public flow first (the restricted tidy document shows it beside its own tables).

build_documents <- function() {
  tibble::tibble(
    flow = c("public", "public", "restricted", "restricted"),
    stage = c("raw", "tidy", "raw", "tidy"),
    document = c(
      "01_raw_public.qmd",
      "02_tidy_public.qmd",
      "01_raw_restricted.qmd",
      "02_tidy_restricted.qmd"
    )
  )
}

# Ends a build document: its findings, then its `_status.txt` (written last, so a status that says OK has its findings beside it).
# Returns the verdict.
write_status <- function(findings, folder, flow, started) {
  verdict <- if (any(findings$severity == "error")) "ERRORS" else "OK"
  arrow::write_parquet(findings, file.path(folder, "_findings.parquet"))
  minutes <- round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1)
  writeLines(c(verdict, flow, minutes), file.path(folder, "_status.txt"))
  verdict
}

# The folder a build document writes its status and findings into.
document_folder <- function(root, flow, stage) {
  if (stage == "raw") file.path(root, flow, "raw") else file.path(root, flow)
}

# The verdict, the minutes, and the errors and warnings of each of the four documents. A document that has not written its
# status file (it was not run, or stopped before its Verdict) has the verdict "NOT RUN".
build_verdicts <- function(root = eqao_root()) {
  documents <- build_documents()
  one <- function(flow, stage) {
    folder <- document_folder(root, flow, stage)
    status <- file.path(folder, "_status.txt")
    findings <- file.path(folder, "_findings.parquet")
    lines <- if (file.exists(status)) readLines(status) else character()
    severity <- if (file.exists(findings)) {
      arrow::read_parquet(findings, col_select = "severity")$severity
    } else {
      character()
    }
    tibble::tibble(
      verdict = if (length(lines)) lines[1] else "NOT RUN",
      minutes = if (length(lines) >= 3) as.numeric(lines[3]) else NA_real_,
      errors = sum(severity == "error"),
      warnings = sum(severity == "warning")
    )
  }
  dplyr::bind_cols(
    documents,
    purrr::map2(documents$flow, documents$stage, one) |> purrr::list_rbind()
  )
}

# TRUE when all four documents ended OK.
build_ok <- function(verdicts) {
  nrow(verdicts) == 4 && all(verdicts$verdict == "OK")
}

# One row per check of the stage ("raw" or "tidy") in this flow, with what it tested and its result: passed, or how many errors, warnings
# and notes it found. A check of the other flow is "not applicable". A finding whose check is not listed is a row too, so no finding is
# hidden.
check_table <- function(findings, stage, flow) {
  listed <- BUILD_CHECKS[BUILD_CHECKS$stage == stage, ]
  extra <- setdiff(findings$check, BUILD_CHECKS$check)
  listed <- dplyr::bind_rows(
    listed,
    tibble::tibble(
      stage = stage,
      check = extra,
      flows = "both",
      what = "(not named in R/build.R)"
    )
  )
  result <- function(check, flows) {
    f <- findings[findings$check == check, ]
    counts <- table(factor(f$severity, c("error", "warning", "note")))
    found <- paste(counts[counts > 0], names(counts)[counts > 0])
    if (length(found)) {
      paste(found, collapse = ", ")
    } else if (flows != "both" && flows != flow) {
      paste("not applicable: the", flows, "flow only")
    } else {
      "passed"
    }
  }
  tibble::tibble(
    check = listed$check,
    tested = listed$what,
    result = purrr::map2_chr(listed$check, listed$flows, result)
  )
}

# ---- coverage: rows by table, organisation level and school year -------------------------------------------------------------------------
# `tables`: a named list of lazy (or local) tables. Returns one row per table and organisation level, one column per school year with the
# rows of that year (a year with no rows is "-"). A table with no org_level column has the level "(none)". A table with no school_year
# column is left out. A school year with no rows in a table that has rows in other years is the hole this grid shows.
coverage_grid <- function(tables) {
  counted <- purrr::imap(tables, function(x, name) {
    cols <- colnames(x)
    if (!"school_year" %in% cols) {
      return(NULL)
    }
    x <- if ("org_level" %in% cols) {
      x
    } else {
      dplyr::mutate(x, org_level = "(none)")
    }
    x |>
      dplyr::count(school_year, org_level) |>
      dplyr::collect() |>
      dplyr::mutate(table = name, n = as.numeric(n))
  }) |>
    purrr::list_rbind()
  if (nrow(counted) == 0) {
    return(tibble::tibble(table = character(), org_level = character()))
  }
  grid <- counted |>
    dplyr::arrange(school_year) |>
    tidyr::pivot_wider(names_from = school_year, values_from = n) |>
    dplyr::arrange(table, org_level) |>
    dplyr::relocate(table, org_level)
  grid |>
    dplyr::mutate(dplyr::across(-c(table, org_level), \(n) {
      dplyr::if_else(is.na(n), "-", prettyNum(n, big.mark = ","))
    }))
}

# ---- suppression: the share of published numbers EQAO withheld ---------------------------------------------------------------------------
# `cells`: the lazy published_cells. A number is a value column (`NUMBER_VALUES`, R/tables.R) of a row the source has a column for (its
# reason is not `not_in_source`). Returns one row per school year and organisation level with `numbers`, `withheld` (reason `not_reported`:
# EQAO's N/R) and `share`.
suppression_share <- function(cells, values = NUMBER_VALUES) {
  purrr::map(values, function(v) {
    reason <- rlang::sym(paste0(v, "_na_reason"))
    cells |>
      dplyr::filter(!!reason != "not_in_source") |>
      dplyr::summarise(
        numbers = dplyr::n(),
        withheld = sum(
          dplyr::if_else(!!reason == "not_reported", 1L, 0L),
          na.rm = TRUE
        ),
        .by = c(school_year, org_level)
      ) |>
      dplyr::collect()
  }) |>
    purrr::list_rbind() |>
    dplyr::summarise(
      numbers = sum(numbers),
      withheld = sum(withheld),
      .by = c(school_year, org_level)
    ) |>
    dplyr::mutate(share = withheld / numbers) |>
    dplyr::arrange(school_year, org_level)
}

# The checks of the four documents on one table, for the Build page: one row per check and document, from the findings each document stored.
# A document that has not run (no findings file) is "not run".
build_check_table <- function(root = eqao_root()) {
  documents <- build_documents()
  purrr::pmap(documents, function(flow, stage, document) {
    folder <- document_folder(root, flow, stage)
    path <- file.path(folder, "_findings.parquet")
    status <- file.path(folder, "_status.txt")
    if (!file.exists(path) || !file.exists(status)) {
      return(NULL)
    }
    check_table(arrow::read_parquet(path), stage, flow) |>
      dplyr::mutate(document = document, .before = 1)
  }) |>
    purrr::list_rbind()
}
