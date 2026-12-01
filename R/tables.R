# Tables. This file holds what the tidy tables are called and how they are keyed.
# It also holds the tables that describe the spec itself (`source_dictionary`, `label_codes`),
# and the dictionary of every column that the build writes into each parquet file.
# _02_tidy.qmd builds the data tables in DuckDB with dbplyr. The names, keys, column order and descriptions come from here,
# so the document and the dictionary cannot disagree.
# Needs expand_columns(), file_id_columns(), output_name() and def_field() from spec.R, student_required() from
# lint.R (which also holds the column lists of source_dictionary, label_codes and source_files), and the tidyverse.

# ---- names, keys and column order ----------------------------------------------------------------

# What a key column holds where it does not apply to the row. Key columns are never NA, so that joins on them
# behave the same in R, Arrow and DuckDB.
NONE <- "none"

# The value columns of `published_cells`, named as in the spec's `stats`. Each has a `<name>_na_reason` column, and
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
# What `published_cells` has and `results` does not: the rows of the two earlier years.
# So it has the columns that say which year a row is (data_year, reporting_window, since `results` holds only the year's own rows).
# It also has the columns that say where the build read the row from.
RESULTS_EXTRA_COLUMNS <- c(
  "data_year",
  "reporting_window",
  "source_file",
  "also_in",
  "source_columns"
)
# The student tables, and the key of each (rows are unique on it within a school year).
STUDENT_TABLE_KEYS <- list(
  students = c("school_year", "attempt_id"),
  student_other_attempts = c(
    "school_year",
    "attempt_id",
    "subject",
    "result_grade"
  ),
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

# The analysis tables (R/analysis.R): one query over published_cells each. A row is an organisation (any level: org_level is
# a column), year, assessment, eligibility, administration and language, then the table's own columns.
ANALYSIS_ORG_KEY <- c(
  "school_year",
  "release",
  "assessment",
  "eligibility",
  "administration",
  "language",
  "org_level",
  "board_mident",
  "school_mident"
)
ANALYSIS_TABLE_KEYS <- list(
  results = c(ANALYSIS_ORG_KEY, "subject"),
  results_by_group = c(ANALYSIS_ORG_KEY, "subject", "subgroup"),
  levels = c(ANALYSIS_ORG_KEY, "subject", "outcome"),
  levels_by_group = c(ANALYSIS_ORG_KEY, "subject", "subgroup", "outcome"),
  participation = c(ANALYSIS_ORG_KEY, "subject", "status"),
  assessments = ANALYSIS_ORG_KEY,
  profile = c(ANALYSIS_ORG_KEY, "subject", "characteristic", "value"),
  questionnaire = c(
    ANALYSIS_ORG_KEY,
    "respondent",
    "subject",
    "grade_taught",
    "school_level",
    "question",
    "response"
  ),
  questionnaire_by_group = c(
    ANALYSIS_ORG_KEY,
    "respondent",
    "subject",
    "grade_taught",
    "school_level",
    "question",
    "subgroup",
    "response"
  ),
  strands = c(ANALYSIS_ORG_KEY, "subject", "strand"),
  strands_by_group = c(
    ANALYSIS_ORG_KEY,
    "subject",
    "strand",
    "group_type",
    "subgroup"
  ),
  cohorts = c(ANALYSIS_ORG_KEY, "cohort", "subject"),
  cohort_results = c(ANALYSIS_ORG_KEY, "cohort", "subject", "prior_standard"),
  cohort_transitions = c(
    ANALYSIS_ORG_KEY,
    "cohort",
    "subject",
    "from_outcome",
    "to_outcome"
  )
)

SCHEMA_VERSION <- "1"
# The key of each table: its rows are unique on it and written sorted by it, so a re-run gives the same bytes.
TABLE_KEYS <- c(
  list(
    source_files = c("school_year", "file_name"),
    source_dictionary = c("school_year", "file_id", "source_column"),
    label_codes = c("school_year", "label_set", "code"),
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

# The readable value of each source token under the spec's map (`map`: token -> value). No token (NA) gets `default`. A token the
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

# The output dimensions of expanded `published_cells` columns. Source tokens become the readable subject, subgroup and
# reporting window. Each category token moves to *_code, and the category columns hold its label and order.
# `where` names the file rule in the error for a token with no label. The data (results_columns) and the
# `source_dictionary` table both use this function, so both say the same.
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
      # the source tokens move to *_code. The category columns then hold the readable labels
      category_code = category,
      from_category_code = from_category,
      category = category_labels(spec, labels, category_code, where),
      from_category = category_labels(spec, labels, from_category_code, where)
    )
}

# The columns of one file rule that the spec maps, as `source_dictionary` rows. First come the id columns (role id, or dropped
# for a column the spec deliberately does not keep). Then come the columns the families and student fields produce.
# `published_cells` columns carry the same dimensions as the data (output_coordinates()). The student tables carry what they have.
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
    # the id columns of a student-level file go to `students`, those of every other file to `published_cells`
    tidy_table = if ("published_cells" %in% expanded$table) {
      "published_cells"
    } else {
      "students"
    },
    indicator = unname(map_chr(ids, \(def) output_name(def) %||% NONE)),
    label_set = unname(map_chr(ids, def_field, field = "labels"))
  )
  in_results <- expanded |>
    filter(table == "published_cells") |>
    mutate(stat = unname(unlist(spec$stats)[stat])) |>
    output_coordinates(spec, str_c("file rule ", id))
  elsewhere <- expanded |>
    filter(table != "published_cells") |>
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

# The `source_dictionary` table of one spec. It has one row per school year, file rule and source column the spec maps.
# Each row says what the column becomes in the tidy tables, and gives EQAO's own wording of it (the spec's `source_text`, NA where EQAO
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
    select(all_of(SOURCE_DICTIONARY_COLUMNS))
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
    list_rbind() |>
    select(all_of(LABEL_CODES_COLUMNS))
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
WORDING_FROM <- list(
  student_results = "students",
  student_other_attempts = c("students", "student_results"),
  student_cohort_records = "students"
)

# The tables made from other tables (DERIVED_TABLES) name the columns they add in the spec. The columns they take from another table
# have no entry of their own. They get the wording of the tables they read (`needs`).
# If that gives none, they get the wording of published_cells, results, students (the columns of the students and student_cohort_records) and student_results, in that order.
# After those, they get the wording of the other tables in alphabetical order.
inherit_descriptions <- function(dict, derived) {
  main <- c(
    "published_cells",
    "students",
    "student_results"
  )
  wording <- \(table) {
    first <- unique(c(
      DERIVED_TABLES[[table]]$needs,
      WORDING_FROM[[table]],
      main
    ))
    dict |>
      filter(
        !table %in%
          c(names(ANALYSIS_TABLE_KEYS), setdiff(derived, names(WORDING_FROM))),
        !is.na(description)
      ) |>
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
    ) |>
    mutate(description = generated_wording(column, description), .by = table)
}

# The columns every analysis table has in the same pattern are worded from the column they copy or explain: `<x>_na_reason` says why <x> is empty.
# `board_<x>`, `province_<x>` and `all_students_<x>` are the figure <x> of the organisation above the row or of everyone.
NA_REASONS_TEXT <- str_c(
  "not_reported (EQAO withheld it, N/R), no_data (N/D), below_one_percent (<1%), not_applicable (the measure does not apply to this row) or not_in_source ",
  "(EQAO publishes no such number for this row); none when the value is present. Never empty."
)
COMPARED_WITH <- c(
  board = "the board the school belongs to",
  province = "the province",
  all_students = "all students of the same organisation (the row of the plain table this group row is a part of)"
)
generated_wording <- function(column, description) {
  known <- set_names(description, column)
  from_pattern <- \(col) {
    reason <- str_detect(col, "_na_reason$")
    base <- str_remove(col, "_na_reason$")
    prefix <- str_extract(base, "^(board|province|all_students)_")
    value <- str_remove(base, "^(board|province|all_students)_")
    case_when(
      reason & !is.na(prefix) ~ str_c(
        "Why ",
        base,
        " is empty. Beside a comparison, not_applicable means the comparison does not apply to the level of the row (a board has no board above it), not_in_source that ",
        "no row matches this one at that level, otherwise the matched row's own reason: ",
        NA_REASONS_TEXT
      ),
      reason ~ str_c("Why ", base, " is empty: ", NA_REASONS_TEXT),
      !is.na(prefix) & !is.na(known[value]) ~ str_c(
        "The same figure as ",
        value,
        " for ",
        unname(COMPARED_WITH[str_remove(prefix, "_$")]),
        ", matched on school year, release, assessment, eligibility, administration, language, ",
        "subject and the key columns of the table (and the same student group). Percents and averages only, so that a repeated figure cannot be added up by mistake. ",
        "Empty where its reason column says why. ",
        known[value]
      ),
      .default = NA_character_
    )
  }
  if_else(is.na(description), from_pattern(column), description)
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
