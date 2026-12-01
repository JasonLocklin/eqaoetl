# Spec linter: checks that a year's spec is complete and consistent before any data is read. Every check
# returns its findings as a tibble (severity, check, where, message). spec/lint_spec.R prints them.
#   severity "error"  the spec cannot be trusted (the script exits with status 1)
#   severity "note"   information for the analyst (differences from the previous year)
# Needs REQUIRED_KEYS, file_regex(), expand_columns(), file_id_columns(), no_value_tokens(), output_name() and
# def_field() from spec.R, and nothing else, so a spec can be linted without the rest of the pipeline.

SNAKE_CASE <- "^[a-z][a-z0-9]*(_[a-z0-9]+)*$"
# The columns of `published_cells` that the dictionary must describe whatever the spec maps: those the
# pipeline derives, and the key columns it adds when a file lacks them. The id columns the spec maps are
# required too (check_dictionary).
RESULTS_DERIVED <- c(
  "school_year",
  "data_year",
  "assessment",
  "product",
  "indicator",
  "subgroup",
  "category",
  "category_code",
  "category_order",
  "from_category",
  "from_category_code",
  "from_category_order",
  "reporting_window",
  "is_rollup",
  "count",
  "percent",
  "avg_pct_correct",
  "median_pct_correct",
  "min_pct_correct",
  "max_pct_correct",
  "middle50_pct_correct",
  "count_na_reason",
  "percent_na_reason",
  "avg_pct_correct_na_reason",
  "median_pct_correct_na_reason",
  "min_pct_correct_na_reason",
  "max_pct_correct_na_reason",
  "middle50_pct_correct_na_reason",
  "is_provisional",
  "source_file",
  "release",
  "also_in",
  "source_columns",
  "grade",
  "eligibility",
  "administration",
  "school_level",
  "subject",
  "org_id",
  "board_mident",
  "school_mident",
  "record_status"
)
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
# The columns of the `source_dictionary` and `label_codes` tables (source_dictionary_table() and label_codes_table() in tables.R).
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

# Findings: one row per `where` (the arguments are recycled).
finding <- function(severity, check, where, message) {
  tibble(severity = severity, check = check, where = where, message = message)
}
no_findings <- function() {
  finding(character(), character(), character(), character())
}

# Print findings, one per line. `widths`: the widths of the severity, check and where columns.
print_findings <- function(findings, widths = c(7, 11, 30)) {
  format <- sprintf(
    "%%-%ds %%-%ds %%-%ds %%s\n",
    widths[1],
    widths[2],
    widths[3]
  )
  where <- str_trunc(findings$where, widths[3])
  cat(
    sprintf(format, findings$severity, findings$check, where, findings$message),
    sep = ""
  )
}

# Run `code`. An error becomes a finding instead of stopping the linter.
guard <- function(check, where, code) {
  tryCatch(code, error = \(e) {
    finding("error", check, where, conditionMessage(e))
  })
}

# Lint the spec file at `path` (read together with tidy.yaml, as the documents read it), with `previous_path`, also note the
# differences from that year's spec. A YAML error, or a key given both in the year's spec and in tidy.yaml, is a
# finding, not a crash.
lint_file <- function(path, previous_path = NULL) {
  spec <- tryCatch(read_spec(path), error = \(e) e)
  if (inherits(spec, "error")) {
    return(finding("error", "yaml", path, conditionMessage(spec)))
  }
  previous <- if (!is.null(previous_path)) {
    tryCatch(read_spec(previous_path), error = \(e) e)
  }
  if (inherits(previous, "error")) {
    return(finding("error", "yaml", previous_path, conditionMessage(previous)))
  }
  lint_spec(spec, previous)
}

# All findings of one loaded spec. A spec that lacks a top-level key gets that one finding only.
lint_spec <- function(spec, previous = NULL) {
  missing <- setdiff(REQUIRED_KEYS, names(spec))
  if (length(missing)) {
    return(finding(
      "error",
      "required keys",
      "spec",
      str_c("missing: ", str_c(missing, collapse = ", "))
    ))
  }
  bind_rows(
    guard("year", "school_year/file_year", check_year(spec)),
    guard("keys", "spec", check_top_level_keys(spec)),
    guard("regexes", "spec", check_regexes(spec)),
    guard("file rules", "spec", check_file_rules(spec)),
    guard("ignore", "spec", check_ignore_reasons(spec)),
    guard("column blocks", "spec", check_column_blocks(spec)),
    guard("label sets", "spec", check_label_sets(spec)),
    guard("dictionary", "spec", check_dictionary(spec)),
    if (!is.null(previous)) guard("notes", "spec", diff_notes(spec, previous))
  )
}

# A top-level key that is neither required, nor from tidy.yaml, nor one of the optional ones is most likely a misspelling.
check_top_level_keys <- function(spec) {
  stray <- setdiff(names(spec), c(REQUIRED_KEYS, TIDY_KEYS, OPTIONAL_KEYS))
  finding(
    rep("error", length(stray)),
    rep("keys", length(stray)),
    stray,
    "not a key of a year's spec"
  )
}

# school_year is two consecutive years, and file_year is the second (the spring year).
check_year <- function(spec) {
  years <- as.integer(str_extract_all(spec$school_year, "\\d{4}")[[1]])
  if (
    length(years) == 2 && years[2] == years[1] + 1 && years[2] == spec$file_year
  ) {
    return(no_findings())
  }
  finding(
    "error",
    "year",
    "school_year/file_year",
    str_c(
      "school_year ",
      spec$school_year,
      " and file_year ",
      spec$file_year,
      " disagree (file_year is the spring year)"
    )
  )
}

# TRUE when `pattern` is a valid regex.
compiles <- function(pattern) {
  tryCatch(
    {
      str_detect("", pattern)
      TRUE
    },
    error = \(e) FALSE
  )
}

# Every fragment, file rule and ignore rule is a valid regex.
check_regexes <- function(spec) {
  # A rule with no `pattern` is left out here: check_file_rules() reports a file rule, and this check an ignore rule.
  has_pattern <- \(rule) !is.null(rule$pattern)
  file_rules <- keep(spec$files, has_pattern)
  ignore_rules <- spec$ignore %||% list()
  with_pattern <- map_lgl(ignore_rules, has_pattern)
  patterns <- c(
    set_names(
      unlist(spec$fragments),
      str_c("fragment ", names(spec$fragments))
    ),
    set_names(
      map_chr(file_rules, \(rule) file_regex(rule, spec)),
      map_chr(file_rules, \(rule) str_c("file rule ", rule$id))
    ),
    set_names(
      map_chr(ignore_rules[with_pattern], \(rule) file_regex(rule, spec)),
      str_c("ignore rule ", which(with_pattern))
    )
  )
  bad <- patterns[!map_lgl(patterns, compiles)]
  bind_rows(
    if (any(!with_pattern)) {
      finding(
        "error",
        "regex",
        str_c("ignore rule ", which(!with_pattern)),
        "an ignore rule needs a pattern"
      )
    },
    if (length(bad)) {
      finding("error", "regex", names(bad), str_c("does not compile: ", bad))
    },
    no_findings()
  )
}

# Every file rule is complete, ids are unique, and file rules and column blocks pair up one to one.
check_file_rules <- function(spec) {
  ids <- map_chr(spec$files, \(rule) rule$id %||% NA_character_)
  is_incomplete <- \(rule) {
    is.null(rule$id) ||
      is.null(rule$assessment) ||
      is.null(rule$product) ||
      is.null(rule$pattern)
  }
  parts <- unlist(map(spec$files, "part_of"))
  no_whole <- setdiff(parts, ids)
  no_block <- setdiff(ids, names(spec$columns))
  no_rule <- setdiff(names(spec$columns), ids)
  bind_rows(
    if (any(map_lgl(spec$files, is_incomplete))) {
      finding(
        "error",
        "file rules",
        "files",
        "a rule lacks id, pattern, assessment or product"
      )
    },
    if (anyDuplicated(ids)) {
      finding(
        "error",
        "file rules",
        unique(ids[duplicated(ids)]),
        "file rule id used twice"
      )
    },
    if (length(no_whole)) {
      finding(
        "error",
        "file rules",
        no_whole,
        "part_of names no file rule of this spec"
      )
    },
    if (length(no_block)) {
      finding("error", "file rules", no_block, "file rule has no columns block")
    },
    if (length(no_rule)) {
      finding(
        "error",
        "file rules",
        no_rule,
        "columns block belongs to no file rule"
      )
    }
  )
}

# Every ignore rule says why the file is not loaded: ignoring a file is a loss of data that must be documented.
check_ignore_reasons <- function(spec) {
  no_reason <- which(map_lgl(spec$ignore %||% list(), \(rule) {
    is.null(rule$reason) || !nzchar(rule$reason)
  }))
  if (!length(no_reason)) {
    return(no_findings())
  }
  finding(
    "error",
    "ignore rules",
    str_c("ignore rule ", no_reason),
    "an ignore rule needs a reason: ignoring a file loses its data"
  )
}

# The findings of one column block: no two source columns land on one output key, every output name is
# snake_case, and no source column is listed twice.
column_block_findings <- function(spec, id) {
  cols <- expand_columns(spec, id)
  as_text <- \(a) str_c(names(a), unlist(a), sep = "=", collapse = ";")
  dup_keys <- cols |>
    mutate(attr_key = map_chr(attributes, as_text)) |>
    count(
      table,
      indicator,
      from_category,
      category,
      subject,
      subgroup,
      window,
      stat,
      attr_key
    ) |>
    filter(n > 1)
  names_out <- c(
    cols$indicator,
    unlist(map(file_id_columns(spec, id), output_name))
  )
  bad_names <- unique(names_out[
    !is.na(names_out) & !str_detect(names_out, SNAKE_CASE)
  ])
  bind_rows(
    if (nrow(dup_keys)) {
      example <- str_c(
        dup_keys$indicator[1],
        "/",
        coalesce(dup_keys$category[1], "-"),
        "/",
        dup_keys$stat[1]
      )
      finding(
        "error",
        "output key",
        id,
        str_c(
          nrow(dup_keys),
          " output keys are produced by several source columns, e.g. ",
          example
        )
      )
    },
    if (length(bad_names)) {
      finding(
        "error",
        "snake_case",
        id,
        str_c("not snake_case: ", str_c(head(bad_names, 5), collapse = ", "))
      )
    },
    if (anyDuplicated(cols$column)) {
      finding(
        "error",
        "source column",
        id,
        str_c(
          "source column listed twice: ",
          cols$column[duplicated(cols$column)][1]
        )
      )
    }
  )
}

# The findings of every column block. A block that cannot be expanded at all is one finding with the error.
check_column_blocks <- function(spec) {
  names(spec$columns) |>
    map(\(id) guard("column block", id, column_block_findings(spec, id))) |>
    list_rbind()
}

# The id columns of every file: the spec's shared ones and those the column blocks add.
all_id_columns <- function(spec) {
  c(spec$id_columns, unlist(map(spec$columns, "id_columns"), recursive = FALSE))
}

# Every label set that a family, an id column or a student field uses exists, and every category token a
# family uses has a label in its set.
check_label_sets <- function(spec) {
  used <- spec$columns |>
    map(\(block) {
      map(block$families, \(family) {
        tibble(
          labels = family$labels %||% NA_character_,
          category = c(family$category, family$from_category) %||% NA_character_
        )
      })
    }) |>
    list_flatten() |>
    list_rbind() |>
    distinct() |>
    filter(!is.na(labels))
  id_sets <- map_chr(all_id_columns(spec), def_field, field = "labels")
  student_sets <- map_chr(
    spec$student_fields %||% list(),
    def_field,
    field = "labels"
  )
  unknown <- setdiff(
    na.omit(c(used$labels, id_sets, student_sets)),
    names(spec$label_sets)
  )
  unlabelled <- used |>
    filter(labels %in% names(spec$label_sets), !is.na(category)) |>
    filter(
      !map2_lgl(labels, category, \(set, token) {
        token %in% names(spec$label_sets[[set]])
      })
    )
  bind_rows(
    if (length(unknown)) {
      finding(
        "error",
        "label sets",
        unknown,
        "label set is used but not defined"
      )
    },
    if (nrow(unlabelled)) {
      finding(
        "error",
        "labels",
        unique(str_c(unlabelled$labels, ":", unlabelled$category)),
        "category token has no label in its label set"
      )
    }
  )
}

# The output columns of one student-level table, as this spec produces them: the record
# key, then the table's own columns. The dictionary must describe each, and _02_tidy.qmd orders the tables
# by this list (through canonical_columns() in tables.R).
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
      "level_source" # the back-fill's own column (_02_tidy.qmd)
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

# The tables this spec's files produce: `published_cells` always, plus those its families and `students` lists name.
tables_produced <- function(spec) {
  from_blocks <- spec$columns |>
    map(\(block) {
      c(
        map_chr(block$families %||% list(), \(family) {
          family$table %||% "published_cells"
        }),
        if (!is.null(block$students)) "students"
      )
    }) |>
    unlist()
  tables <- unique(c("published_cells", from_blocks))
  if ("students" %in% tables) c(tables, "student_missing_reasons") else tables
}

# The tables written for the student-level files (_02_tidy.qmd splits `students` and `student_results` by product): each has a dictionary
# entry with a description. Their columns are described by the `students` and `student_results` entries (see WORDING_FROM in tables.R).
WRITTEN_STUDENT_TABLES <- c(
  "students",
  "student_other_attempts",
  "student_cohort_records",
  "student_results",
  "student_prior_grade_results",
  "student_cohort_results"
)

# Dictionary: every table produced has an entry with a description, and every column a reader will see in
# `published_cells`, `source_files` and the student tables is described.
check_dictionary <- function(spec) {
  d <- spec$dictionary
  is_blank <- \(x) !is.character(x) || !nzchar(str_trim(x))
  tables_used <- tables_produced(spec)
  written <- if ("students" %in% tables_used) WRITTEN_STUDENT_TABLES
  no_entry <- setdiff(c(tables_used, written), names(d))
  no_description <- names(d)[map_lgl(d, \(entry) is_blank(entry$description))]

  id_names <- map_chr(all_id_columns(spec), \(def) {
    output_name(def) %||% NA_character_
  })
  results_gaps <- setdiff(
    unique(c(RESULTS_DERIVED, na.omit(id_names))),
    names(d$published_cells$columns)
  )
  results_blank <- names(keep(d$published_cells$columns, is_blank))
  files_gaps <- setdiff(SOURCE_FILES_COLUMNS, names(d$source_files$columns))
  spec_gaps <- list(
    source_dictionary = SOURCE_DICTIONARY_COLUMNS,
    label_codes = LABEL_CODES_COLUMNS
  ) |>
    imap(\(columns, table) setdiff(columns, names(d[[table]]$columns))) |>
    keep(\(columns) length(columns) > 0)
  student_tables <- setdiff(intersect(names(d), tables_used), "published_cells")
  student_gaps <- set_names(student_tables) |>
    map(\(table) {
      setdiff(student_required(spec, table), names(d[[table]]$columns))
    }) |>
    keep(\(columns) length(columns) > 0)
  not_described <- \(columns) {
    str_c("column(s) not described: ", str_c(columns, collapse = ", "))
  }

  bind_rows(
    if (length(no_entry)) {
      finding(
        "error",
        "dictionary",
        no_entry,
        "table is produced but has no dictionary entry"
      )
    },
    if (length(no_description)) {
      finding("error", "dictionary", no_description, "table has no description")
    },
    if (!is.character(d$source_files$description)) {
      finding("error", "dictionary", "source_files", "table has no description")
    },
    if (length(files_gaps)) {
      finding("error", "dictionary", "source_files", not_described(files_gaps))
    },
    imap(spec_gaps, \(columns, table) {
      finding("error", "dictionary", table, not_described(columns))
    }) |>
      list_rbind(),
    set_names(c("source_dictionary", "label_codes")) |>
      discard(\(table) is.character(d[[table]]$description)) |>
      map(\(table) {
        finding("error", "dictionary", table, "table has no description")
      }) |>
      list_rbind(),
    imap(student_gaps, \(columns, table) {
      finding("error", "dictionary", table, not_described(columns))
    }) |>
      list_rbind(),
    if (length(results_gaps)) {
      finding(
        "error",
        "dictionary",
        results_gaps,
        "published_cells column is not described"
      )
    },
    if (length(results_blank)) {
      finding("error", "dictionary", results_blank, "description is empty")
    }
  )
}

# Differences from the previous year's spec, for the analyst to read: file rules added or removed, and the
# number of source columns a rule gained or lost.
diff_notes <- function(spec, previous) {
  now <- map_chr(spec$files, "id")
  before <- map_chr(previous$files, "id")
  added <- setdiff(now, before)
  removed <- setdiff(before, now)
  changed <- intersect(now, before) |>
    map(\(id) {
      old <- expand_columns(previous, id)$column
      new <- expand_columns(spec, id)$column
      if (setequal(old, new)) {
        return(NULL)
      }
      tibble(
        id = id,
        added = length(setdiff(new, old)),
        removed = length(setdiff(old, new))
      )
    }) |>
    list_rbind()
  bind_rows(
    if (length(added)) {
      finding(
        "note",
        "previous year",
        str_c("+", length(added), " file rules"),
        str_c(added, collapse = ", ")
      )
    },
    if (length(removed)) {
      finding(
        "note",
        "previous year",
        str_c("-", length(removed), " file rules"),
        str_c(removed, collapse = ", ")
      )
    },
    if (nrow(changed)) {
      finding(
        "note",
        "previous year",
        changed$id,
        str_c("columns +", changed$added, " -", changed$removed)
      )
    }
  )
}
