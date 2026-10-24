# Tables: what the tidy tables are called and how they are keyed, the tables that describe the spec itself
# (`source_dictionary`, `label_codes`), and the dictionary of every column that is written into each parquet file.
# _02_tidy.qmd builds the data tables in DuckDB with dbplyr; the names, keys, column order and descriptions come from here,
# so that the document and the dictionary cannot disagree.
# Needs expand_columns(), file_id_columns(), output_name() and def_field() from spec.R, student_required() from
# lint.R, and the tidyverse.

# ---- names, keys and column order ----------------------------------------------------------------

# What a key column holds where it does not apply to the row. Key columns are never NA, so that joins on them
# behave the same in R, Arrow and DuckDB.
NONE <- "none"

# The value columns of `results`, named as in the spec's `stats`. Each has a `<name>_na_reason` column, and
# exactly one of the two is NA on every row.
NUMBER_VALUES <- c(
  "count",
  "percent",
  "avg_pct_correct",
  "median_pct_correct",
  "min_pct_correct",
  "max_pct_correct"
)
# EQAO writes the middle 50% as a range, not a number, so it is kept as text.
TEXT_VALUES <- "middle50_pct_correct"
VALUE_COLUMNS <- c(NUMBER_VALUES, TEXT_VALUES)

# The release digit of a file name -> the readable release.
RELEASE_LABELS <- c("0" = "unsuppressed", "1" = "suppressed")

RESULTS_KEY <- c(
  "school_year",
  "release",
  "assessment",
  "product",
  "org_level",
  "org_id",
  "board_mident",
  "school_mident",
  "school_level",
  "language",
  "grade",
  "eligibility",
  "administration",
  "subject",
  "reporting_window",
  "indicator",
  "subgroup",
  "from_category",
  "category"
)
RESULTS_COLUMNS <- c(
  "school_year",
  "data_year",
  "assessment",
  "product",
  "release",
  "org_level",
  "org_id",
  "board_mident",
  "board_name",
  "school_mident",
  "school_name",
  "funding_type",
  "language",
  "record_status",
  "school_level",
  "grade",
  "eligibility",
  "administration",
  "subject",
  "reporting_window",
  "indicator",
  "subgroup",
  "from_category",
  "from_category_code",
  "from_category_order",
  "category",
  "category_code",
  "category_order",
  "is_rollup",
  # each value column followed by its reason: count, count_na_reason, percent, percent_na_reason, ...
  as.vector(rbind(VALUE_COLUMNS, str_c(VALUE_COLUMNS, "_na_reason"))),
  "is_provisional",
  "source_file",
  "also_in",
  "source_columns"
)
# What `published_cells` has and `results` does not: the rows of the two earlier years, so the columns that say which year a row is
# (data_year, reporting_window; `results` holds only the year's own rows) and where it was read from.
RESULTS_EXTRA_COLUMNS <- c(
  "data_year",
  "reporting_window",
  "source_file",
  "also_in",
  "source_columns"
)
# The student tables, and the key of each (rows are unique on it within a school year).
STUDENT_TABLE_KEYS <- list(
  student_attempts = c("school_year", "attempt_id"),
  student_cohort_records = c("school_year", "attempt_id"),
  student_results = c("school_year", "attempt_id", "subject", "result_grade"),
  student_prior_grade_results = c(
    "school_year",
    "attempt_id",
    "subject",
    "result_grade"
  ),
  student_cohort_results = c(
    "school_year",
    "attempt_id",
    "subject",
    "result_grade",
    "is_prior_grade"
  ),
  student_answers = c("school_year", "attempt_id", "question"),
  student_missing_reasons = c("school_year", "attempt_id", "column_name")
)

# The analysis tables: `<level>_<family>`, one per organisation level of each family. They are made from published_cells
# (DERIVED_TABLES in catalog.R). A table has the organisation columns of its level only: a school's board and school, a board's board,
# nothing for the province; a column that would be `none` on every row is not there.
ANALYSIS_ORG_COLUMNS <- list(
  school = c("board_mident", "school_mident"),
  board = "board_mident",
  province = character()
)
ANALYSIS_FAMILY_KEYS <- list(
  achievement = c("subject", "outcome"),
  achievement_by_group = c("subject", "subgroup", "outcome"),
  met_standard = "subject",
  met_standard_by_group = c("subject", "subgroup")
)
# The key of an analysis table: school year, release, assessment, eligibility and language, the organisation, then the family's own.
analysis_key <- function(level, family) {
  c(
    "school_year",
    "release",
    "assessment",
    "eligibility",
    "language",
    ANALYSIS_ORG_COLUMNS[[level]],
    ANALYSIS_FAMILY_KEYS[[family]]
  )
}
analysis_name <- \(level, family) str_c(level, "_", family)
ANALYSIS_TABLE_KEYS <- ANALYSIS_LEVELS |>
  map(\(level) {
    set_names(
      map(names(ANALYSIS_FAMILY_KEYS), \(family) analysis_key(level, family)),
      analysis_name(level, names(ANALYSIS_FAMILY_KEYS))
    )
  }) |>
  list_flatten()

SCHEMA_VERSION <- "1"
# The key of each table: its rows are unique on it and written sorted by it, so a re-run gives the same bytes.
TABLE_KEYS <- c(
  list(
    source_files = c("school_year", "file_name"),
    source_dictionary = c("school_year", "file_id", "source_column"),
    label_codes = c("school_year", "label_set", "code"),
    results = setdiff(RESULTS_KEY, "reporting_window"),
    published_cells = RESULTS_KEY,
    published_numbers = c(RESULTS_KEY, "stat"),
    schools = c("school_year", "board_mident", "school_mident"),
    boards = c("school_year", "board_mident"),
    coverage = c("school_year", "assessment", "product", "release")
  ),
  ANALYSIS_TABLE_KEYS,
  STUDENT_TABLE_KEYS
)
# Column types go by column name: whole numbers, numbers, and text for everything else.
# No logical, date or dictionary types, so every engine reads the same values.
INT_COLUMNS <- "^(is_.*|.*_order|count|row_count|column_count|instances)$"
DOUBLE_COLUMNS <- c(
  "percent",
  "avg_pct_correct",
  "median_pct_correct",
  "min_pct_correct",
  "max_pct_correct"
)


# ---- the spec as tables ------------------------------------------------------------------------

# The position of each token on the scale the spec lists for label set `set` under `label_order`.
# NA for a token that has no position, and for a label set that is NA or has no scale.
label_order <- function(spec, set, tokens) {
  order <- if (is.na(set)) NULL else unlist(spec$label_order[[set]])
  if (is.null(order)) {
    return(rep(NA_integer_, length(tokens)))
  }
  unname(as.integer(order[tokens]))
}

# The readable label of each category token (NA where there is no token). `sets`: the label set of each token.
# A token its label set does not list, or a token with no label set, stops the run.
category_labels <- function(spec, sets, tokens, where) {
  labels <- map2_chr(sets, tokens, \(set, token) {
    if (is.na(token)) {
      return(NA_character_)
    }
    if (is.na(set)) {
      return("")
    }
    known <- unlist(spec$label_sets[[set]])
    if (token %in% names(known)) known[[token]] else ""
  })
  bad <- which(!is.na(tokens) & labels %in% "")
  if (length(bad)) {
    stop(
      where,
      ": category token(s) with no label: ",
      str_c(head(unique(tokens[bad]), 5), collapse = ", "),
      call. = FALSE
    )
  }
  labels
}

# The readable value of each source token under the spec's map (`map`: token -> value). No token (NA) gets `default`; a token the
# map does not list stops the run, so a typo in a spec cannot turn into "current" or "all".
map_token <- function(tokens, map, default, what, where) {
  mapped <- unname(unlist(map)[tokens])
  unknown <- !is.na(tokens) & is.na(mapped)
  if (any(unknown)) {
    stop(
      where,
      ": the spec does not define ",
      what,
      " token(s) ",
      str_c(head(unique(tokens[unknown]), 5), collapse = ", "),
      call. = FALSE
    )
  }
  coalesce(mapped, default)
}

# The output dimensions of expanded `results` columns: source tokens become the readable subject, subgroup and
# reporting window, and each category token moves to *_code while the category columns hold its label and order.
# `where` names the file rule in the error of a token with no label. Used for the data (results_columns) and for the
# `source_dictionary` table, so both say the same.
output_coordinates <- function(cols, spec, where) {
  cols |>
    mutate(
      reporting_window = map_token(
        window,
        spec$windows,
        "current",
        "reporting window",
        where
      ),
      subgroup = map_token(subgroup, spec$subgroups, "all", "subgroup", where),
      subject = map_token(
        subject,
        spec$subjects,
        NA_character_,
        "subject",
        where
      ),
      category_order = map2_int(labels, category, \(set, token) {
        label_order(spec, set, token)
      }),
      from_category_order = map2_int(labels, from_category, \(set, token) {
        label_order(spec, set, token)
      }),
      is_rollup = category %in%
        spec$rollup_categories |
        from_category %in% spec$rollup_categories,
      # the source tokens move to *_code; the category columns then hold the readable labels
      category_code = category,
      from_category_code = from_category,
      category = category_labels(spec, labels, category_code, where),
      from_category = category_labels(spec, labels, from_category_code, where)
    )
}

# The columns of one file rule that the spec maps, as `source_dictionary` rows: the id columns (role id, or dropped
# for a column the spec deliberately does not keep), then every column the families and student fields produce.
# `results` columns carry the same dimensions as the data (output_coordinates()); the student tables carry what they have.
rule_source_dictionary <- function(spec, rule) {
  id <- rule$id
  if (!id %in% names(spec$columns)) {
    return(tibble())
  }
  ids <- file_id_columns(spec, id)
  expanded <- expand_columns(spec, id)
  id_rows <- tibble(
    source_column = names(ids),
    role = if_else(map_lgl(ids, is.null), "dropped", "id"),
    # the id columns of a student-level file go to `students`, those of every other file to `results`
    tidy_table = if ("results" %in% expanded$table) "results" else "students",
    indicator = unname(map_chr(ids, \(def) output_name(def) %||% NONE)),
    label_set = unname(map_chr(ids, def_field, field = "labels"))
  )
  in_results <- expanded |>
    filter(table == "results") |>
    mutate(stat = unname(unlist(spec$stats)[stat])) |>
    output_coordinates(spec, str_c("file rule ", id))
  elsewhere <- expanded |>
    filter(table != "results") |>
    mutate(
      subject = coalesce(
        map_chr(attributes, \(a) a$subject %||% NA_character_),
        unname(unlist(spec$subjects)[subject])
      ),
      subgroup = NA_character_,
      reporting_window = NA_character_,
      stat = NA_character_,
      category = NA_character_,
      from_category = NA_character_
    )
  value_rows <- bind_rows(in_results, elsewhere) |>
    transmute(
      source_column = column,
      role = if_else(table == "students", "student", "value"),
      tidy_table = table,
      indicator,
      label_set = labels,
      subject,
      subgroup,
      category,
      from_category,
      reporting_window,
      stat
    )
  bind_rows(id_rows, value_rows) |>
    mutate(
      school_year = spec$school_year,
      file_id = id,
      assessment = rule$assessment,
      product = rule$product,
      eligibility = rule$eligibility %||% NONE,
      eqao_text = map_chr(source_column, \(column) {
        spec$source_text[[id]][[column]] %||% NA_character_
      })
    )
}

# The `source_dictionary` table of one spec: one row per school year, file rule and source column the spec maps, with
# what the column becomes in the tidy tables and EQAO's own wording of it (the spec's `source_text`; NA where EQAO
# gives none). A coordinate that does not apply is `none`.
source_dictionary_table <- function(spec) {
  map(spec$files, \(rule) rule_source_dictionary(spec, rule)) |>
    list_rbind() |>
    mutate(across(
      c(
        subject,
        subgroup,
        category,
        from_category,
        reporting_window,
        stat,
        label_set
      ),
      \(x) coalesce(x, NONE)
    )) |>
    mutate(across(where(is.character), unname)) |>
    select(
      school_year,
      file_id,
      source_column,
      assessment,
      product,
      eligibility,
      role,
      tidy_table,
      indicator,
      label_set,
      subject,
      subgroup,
      category,
      from_category,
      reporting_window,
      stat,
      eqao_text
    )
}

# The `label_codes` table of one spec: every code of every label set and the label it becomes.
label_codes_table <- function(spec) {
  imap(spec$label_sets, \(set, name) {
    tibble(
      school_year = spec$school_year,
      label_set = name,
      code = names(set),
      label = as.character(unlist(set))
    )
  }) |>
    list_rbind()
}

# ---- the descriptions of the columns -----------------------------------------------------------

# The columns of a student table: the same in every school year, so that the years can be appended. They are
# every column any spec can produce (student_required() in lint.R), in the order of the oldest spec first.
canonical_columns <- function(specs, table) {
  specs <- specs[order(map_chr(specs, "school_year"))]
  specs |>
    map(\(spec) {
      if (table %in% names(spec$dictionary)) student_required(spec, table)
    }) |>
    unlist() |>
    unique()
}

# One row per table and column with its description and the table's (NA when no spec describes it).
# `columns`: named list, table -> column names.
dictionary_for <- function(specs, columns) {
  specs <- specs[order(map_chr(specs, "school_year"))]
  # one entry per spec and table, oldest spec first
  entries <- specs |>
    map(\(spec) {
      imap(spec$dictionary, \(entry, table) {
        list(
          table = table,
          description = entry$description,
          columns = entry$columns
        )
      })
    }) |>
    list_flatten()
  imap(columns, \(cols, table) {
    of_table <- keep(entries, \(entry) entry$table == table)
    table_description <- of_table |> map("description") |> compact() |> last()
    # a later spec's description of a column replaces an earlier one
    described <- of_table |>
      map("columns") |>
      reduce(
        \(older, newer) c(older[setdiff(names(older), names(newer))], newer),
        .init = list()
      )
    tibble(
      table = table,
      table_description = table_description %||% NA_character_,
      column = cols,
      description = map_chr(cols, \(column) {
        described[[column]] %||% NA_character_
      })
    )
  }) |>
    list_rbind()
}

# The tables whose column wording is another table's before any other: the student records are described once, as `students`.
WORDING_FROM <- list(student_attempts = "students", student_cohort_records = "students")

# The tables made from other tables (DERIVED_TABLES) name the columns they add in the spec; the columns they take from another table
# have no entry of their own and get the wording of the tables they read (`needs`), then of published_cells, results, students (the columns of the student_attempts and
# student_cohort_records) and student_results, then of the others in alphabetical order.
inherit_descriptions <- function(dict, derived) {
  main <- c(
    "published_cells",
    "results",
    "students",
    "student_results"
  )
  wording <- \(table) {
    first <- unique(c(DERIVED_TABLES[[table]]$needs, WORDING_FROM[[table]], main))
    dict |>
      filter(!table %in% derived, !is.na(description)) |>
      arrange(match(table, first, nomatch = length(first) + 1L), table) |>
      distinct(column, .keep_all = TRUE) |>
      select(column, description) |>
      deframe()
  }
  words <- map(set_names(derived), wording)
  dict |>
    mutate(
      description = if_else(
        table %in% derived & is.na(description),
        map2_chr(table, column, \(t, c) {
          unname(words[[t]][c]) %||% NA_character_
        }),
        description
      )
    )
}

# Stops when a column has no description: every column of every table must be described (the data documents
# itself). `dict`: from dictionary_for().
assert_documented <- function(dict) {
  missing <- dict |> filter(is.na(description))
  if (nrow(missing)) {
    stop(
      "column(s) with no description in any spec: ",
      str_c(str_c(missing$table, ".", missing$column), collapse = ", "),
      call. = FALSE
    )
  }
  invisible(missing)
}

# The metadata written into each parquet file of one table: what it is, its key, and its dictionary as JSON
# (column -> description).
metadata_for <- function(table, flow, dict, specs) {
  d <- filter(dict, table == !!table)
  descriptions <- set_names(as.list(coalesce(d$description, "")), d$column)
  list(
    eqao_schema_version = SCHEMA_VERSION,
    eqao_table = table,
    eqao_flow = flow,
    eqao_description = d$table_description[1],
    eqao_key = str_c(TABLE_KEYS[[table]], collapse = ","),
    eqao_spec_years = str_c(
      sort(map_chr(specs, "school_year")),
      collapse = ","
    ),
    eqao_dictionary = jsonlite::toJSON(descriptions, auto_unbox = TRUE)
  )
}
