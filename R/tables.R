# EQAO writes the middle 50% as a range, not a number, so it is kept as text.
TEXT_VALUES <- "middle50_pct_correct"
VALUE_COLUMNS <- c(NUMBER_VALUES, TEXT_VALUES)

# The release digit of a file name -> the readable release.
RELEASE_LABELS <- c("0" = "unsuppressed", "1" = "suppressed")
RESULTS_COLUMNS <- c(
  "school_year",
  "data_year",
  "assessment",
  "product",
  "release",
  "org_level",
  "org_id",
  "board_number",
  "board_name",
  "school_number",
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

SCHEMA_VERSION <- "1"
# Column types go by column name: whole numbers, numbers, and text for everything else.
# No logical, date or dictionary types, so every engine reads the same values.
INT_COLUMNS <- "^(is_.*|counts_(in|as)_[a-z_]*(participating|registered|subject)|.*_order|count|row_count|column_count|instances)$"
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
# `where` names the file rule in the error for a token with no label. The data (`results`) and the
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
# every column any spec can produce (student_required() below), in the order of the oldest spec first.
canonical_columns <- function(specs, table) {
  specs <- specs[order(map_chr(specs, "school_year"))]
  specs |>
    map(\(spec) {
      if (table %in% names(spec$dictionary)) student_required(spec, table)
    }) |>
    unlist() |>
    unique()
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

# The metadata written into each parquet file of one table: what it is, its key, and each column's description under `column.<name>`
# (the keys of OnSchools's release, so that onschools_connect(dir = ) opens a board's folder).
metadata_for <- function(table, flow, dict, specs) {
  d <- filter(dict, table == !!table)
  descriptions <- set_names(as.list(coalesce(d$description, "")), d$column)
  list(
    eqao_schema_version = SCHEMA_VERSION,
    eqao_table = table,
    eqao_flow = flow,
    eqao_spec_years = str_c(
      sort(map_chr(specs, "school_year")),
      collapse = ","
    ),
    description = d$table_description[1],
    key = str_c(TABLE_KEYS[[table]], collapse = ", ")
  ) |>
    c(set_names(descriptions, str_c("column.", names(descriptions))))
}

# A school number belongs to one board in each school year, in every table. One row per school and year that names two boards or
# more (`boards`: how many, `tables`: where), over every table with school_year, board_number and school_number (`tables`: a named list of
# lazy tables on one connection, or data frames). A school's rows are those whose school_number is not `none`.
school_board_conflicts <- function(tables) {
  key <- c("school_year", "board_number", "school_number")
  named <- keep(tables, \(x) all(key %in% colnames(x)))
  pairs <- imap(named, \(x, name) {
    x |>
      filter(school_number != "none") |>
      distinct(across(all_of(key))) |>
      mutate(table = name)
  })
  if (!length(pairs)) {
    return(tibble(school_year = character(), school_number = character(), boards = integer(), tables = character()))
  }
  rows <- reduce(pairs, union_all)
  conflicts <- rows |>
    summarise(
      boards = n_distinct(board_number),
      .by = c(school_year, school_number)
    ) |>
    filter(boards > 1L)
  # a table is named once, however many of the boards it holds
  rows |>
    semi_join(conflicts, by = c("school_year", "school_number")) |>
    collect() |>
    summarise(
      boards = n_distinct(board_number),
      tables = str_flatten(unique(table), ", "),
      .by = c(school_year, school_number)
    ) |>
    mutate(boards = as.integer(boards)) |>
    arrange(school_year, school_number)
}

# ---- the column lists of the audit tables and the student tables ------------------------------

# The columns of the `source_files` table (built in _02_tidy.qmd).
SOURCE_FILES_COLUMNS <- c(
  "school_year",
  "assessment",
  "product",
  "release",
  "file_name",
  "is_provisional",
  "row_count",
  "column_count",
  "instances",
  "sha256",
  "encoding"
)
# The columns of the `source_dictionary` and `label_codes` tables (source_dictionary_table() and label_codes_table()).
SOURCE_DICTIONARY_COLUMNS <- c(
  "school_year",
  "file_id",
  "source_column",
  "assessment",
  "product",
  "eligibility",
  "role",
  "tidy_table",
  "indicator",
  "label_set",
  "subject",
  "subgroup",
  "category",
  "from_category",
  "reporting_window",
  "stat",
  "eqao_text"
)
LABEL_CODES_COLUMNS <- c("school_year", "label_set", "code", "label")
# The record key of the student tables (the `students` section of _02_tidy.qmd) and the id built from it.
STUDENT_KEY_COLUMNS <- c(
  "school_year",
  "assessment",
  "product",
  "release",
  "eqao_yearly_student_id",
  "administration",
  "grade",
  "attempt_id"
)

# The output columns of one student-level table, as this spec produces them: the record
# key, then the table's own columns. The dictionary must describe each, and _02_tidy.qmd orders the tables
# by this list (through canonical_columns()).
student_required <- function(spec, table) {
  if (table == "student_missing_reasons") {
    return(c("school_year", "attempt_id", "column_name", "reason"))
  }
  blocks <- keep(names(spec$columns), \(id) {
    table %in% expand_columns(spec, id)$table
  })
  fields <- map(blocks, \(id) expand_columns(spec, id)) |>
    list_rbind() |>
    filter(table == !!table)
  id_names <- unlist(map(blocks, \(id) {
    map_chr(compact(file_id_columns(spec, id)), output_name)
  }))
  # student_results: each indicator, then its position on a scale and its "no value" reason where its label set
  # has them (as _02_tidy.qmd builds them)
  with_extras <- \(indicator, labels) {
    c(
      indicator,
      if (!is.na(labels) && !is.null(spec$label_order[[labels]])) {
        str_c(indicator, "_order")
      },
      if (length(no_value_tokens(spec, labels))) str_c(indicator, "_na_reason")
    )
  }
  own <- list(
    students = c("is_provisional", "source_file", id_names, fields$indicator),
    student_results = c(
      "subject",
      "result_grade",
      "is_prior_grade",
      unlist(map2(fields$indicator, fields$labels, with_extras)),
      # the back-fill's own columns (_02_tidy.qmd)
      "level_source",
      "level_in_file",
      "level_in_file_na_reason"
    ),
    student_answers = c(
      "question",
      "response",
      "response_code",
      "response_order",
      "response_na_reason"
    )
  )
  unique(c(STUDENT_KEY_COLUMNS, own[[table]]))
}
