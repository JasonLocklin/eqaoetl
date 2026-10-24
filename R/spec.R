# Spec loader and matcher: reads spec/<school_year>.yaml, classifies file names, and expands column families
# into the source columns they stand for. Apart from read_spec() nothing here reads a file, so tests and the
# pipeline call exactly the same code. This file needs no other file of the pipeline.
library(dplyr)
library(purrr)
library(stringr)
library(tibble)
library(tidyr)
library(yaml)

# The top-level keys every spec has once read: the year's own, then the tidy definitions that tidy.yaml supplies.
REQUIRED_KEYS <- c(
  "school_year",
  "file_year",
  "fragments",
  "files",
  "id_columns",
  "columns",
  "label_sets",
  "stats",
  "default_stats",
  "subgroups",
  "rollup_categories",
  "no_value_labels",
  "dictionary"
)

# The keys of tidy.yaml: definitions of the tidy dataset that do not change from one school year to the next.
# A year's spec does not repeat them.
TIDY_KEYS <- c(
  "stats",
  "default_stats",
  "subgroups",
  "rollup_categories",
  "no_value_labels",
  "dictionary",
  "analysis_families"
)

# The organisation levels of the analysis tables: one table of each family per level.
ANALYSIS_LEVELS <- c("school", "board", "province")

# The dictionary entries of the analysis tables, `<level>_<family>`: tidy.yaml describes each family once, with `{level}` standing for the
# organisation level (school, board, province).
analysis_dictionary <- function(families) {
  fill <- \(text, level) str_replace_all(text, fixed("{level}"), level)
  expand <- \(level) {
    imap(families, \(family, name) {
      list(
        description = fill(family$description, level),
        columns = map(family$columns %||% list(), \(text) fill(text, level))
      )
    }) |>
      set_names(\(name) str_c(level, "_", name))
  }
  map(ANALYSIS_LEVELS, expand) |> list_flatten()
}

# Path of one spec file -> the spec as a nested list: the year's own keys plus those of tidy.yaml, which sits in the same
# folder (`tidy`: another path). Stops when a key is absent, and when a year's spec repeats a
# key of tidy.yaml (one fact, one home). Without a tidy.yaml the spec must carry all keys itself.
read_spec <- function(path, tidy = file.path(dirname(path), "tidy.yaml")) {
  spec <- read_yaml(path)
  if (file.exists(tidy)) {
    shared <- read_yaml(tidy)
    repeated <- intersect(names(spec), names(shared))
    if (length(repeated)) {
      stop(
        "spec ",
        path,
        " repeats keys of tidy.yaml: ",
        str_c(repeated, collapse = ", "),
        call. = FALSE
      )
    }
    stray <- setdiff(names(shared), TIDY_KEYS)
    if (length(stray)) {
      stop(
        "tidy.yaml has keys that are not tidy definitions: ",
        str_c(stray, collapse = ", "),
        call. = FALSE
      )
    }
    spec <- c(spec, shared)
    spec$dictionary <- c(
      spec$dictionary,
      analysis_dictionary(shared$analysis_families)
    )
  }
  missing <- setdiff(REQUIRED_KEYS, names(spec))
  if (length(missing)) {
    stop(
      "spec ",
      path,
      " lacks required keys: ",
      str_c(missing, collapse = ", "),
      call. = FALSE
    )
  }
  spec
}

# ---- small readers of spec entries -------------------------------------------------------------

# An id column or a student field is written in the spec as an output name, or as {name, labels, ...}.
# The output name of such an entry.
output_name <- function(def) if (is.list(def)) def$name else def

# EQAO's CamelCase stem of a question or measure as a snake_case indicator name: a word starts at each capital that follows a lower-case letter
# or digit, and after an acronym; underscores stay; the questionnaire's `SQRespondents_<theme>` becomes `respondents_<theme>`.
# ("Interest_MathFavourite" -> "interest_math_favourite", "SQRespondents_ConfidenceMath" -> "respondents_confidence_math").
indicator_name <- function(stem) {
  stem |>
    str_replace_all("([a-z0-9])([A-Z])", "\\1_\\2") |>
    str_replace_all("([A-Z]+)([A-Z][a-z])", "\\1_\\2") |>
    str_to_lower() |>
    str_replace("^sq_respondents", "respondents")
}

# One named part of such an entry (its `labels`, say), NA when the entry is a bare name or lacks the part.
def_field <- function(def, field) {
  if (is.list(def)) def[[field]] %||% NA_character_ else NA_character_
}

# The file rule with this id (its pattern, assessment and product); NULL when the spec has none.
file_rule <- function(spec, file_id) {
  spec$files |>
    keep(\(rule) rule$id == file_id) |>
    pluck(1)
}

# Replace every `{name}` in `text` with `value`.
fill_field <- function(text, name, value) {
  str_replace_all(text, fixed(str_c("{", name, "}")), as.character(value))
}

# ---- files -------------------------------------------------------------------------------------

# The regex of one file rule (or ignore rule): its pattern with {file_year} and each {fragment} filled in.
# File names are matched without regard to case.
file_regex <- function(rule, spec) {
  filled <- reduce2(
    c("file_year", names(spec$fragments)),
    c(spec$file_year, unlist(spec$fragments)),
    fill_field,
    .init = rule$pattern
  )
  str_c("(?i)", filled)
}

# What each capture group of `pattern` matched in one file name, named by group name (NA for an unnamed group).
# stringr returns groups by position only, so the names are read off the pattern.
named_groups <- function(file_name, pattern) {
  group_names <- str_match_all(pattern, "(?<!\\\\)\\((?:\\?<(\\w+)>|(?!\\?))")[[
    1
  ]][, 2]
  matched <- str_match(file_name, pattern)[1, -1]
  set_names(matched, group_names)
}

# The release tag of a file name: organisation letter and suppression digit ("B0", "P1").
# NA when the pattern has no `org` and `suppression` groups.
release_of <- function(file_name, pattern) {
  groups <- named_groups(file_name, pattern)
  if (!all(c("org", "suppression") %in% names(groups))) {
    return(NA_character_)
  }
  str_c(groups[["org"]], groups[["suppression"]])
}

# TRUE when the file name carries the embargo tag (the pattern's `embargo` group matched).
embargoed_of <- function(file_name, pattern) {
  groups <- named_groups(file_name, pattern)
  "embargo" %in% names(groups) && !is.na(groups[["embargo"]])
}

# One row per (file name, file rule) match. A file with no row is unmatched; a file with two rows is ambiguous.
match_files <- function(file_names, spec) {
  crossing(file_name = unname(file_names), rule = spec$files) |>
    mutate(
      id = map_chr(rule, "id"),
      pattern = map_chr(rule, file_regex, spec = spec)
    ) |>
    filter(str_detect(file_name, pattern)) |>
    mutate(
      assessment = map_chr(rule, "assessment"),
      product = map_chr(rule, "product"),
      release = unname(map2_chr(file_name, pattern, release_of)),
      embargoed = map2_lgl(file_name, pattern, embargoed_of)
    ) |>
    select(file_name, id, assessment, product, release, embargoed)
}

# The file names the spec says are deliberately not loaded (its `ignore:` rules, each with a reason).
ignored_files <- function(file_names, spec) {
  patterns <- map_chr(spec$ignore, \(rule) file_regex(rule, spec))
  file_names[map_lgl(file_names, \(name) any(str_detect(name, patterns)))]
}

# The file names that no file rule and no ignore rule matches.
unmatched_files <- function(file_names, spec) {
  explained <- c(
    match_files(file_names, spec)$file_name,
    ignored_files(file_names, spec)
  )
  setdiff(file_names, explained)
}

# The file names two rules match, and those a rule matches and an ignore rule also names.
ambiguous_files <- function(file_names, spec) {
  matched <- match_files(file_names, spec)$file_name
  c(
    unique(matched[duplicated(matched)]),
    intersect(matched, ignored_files(file_names, spec))
  )
}

# ---- columns -----------------------------------------------------------------------------------

# One column name per row of `grid`, from a template such as `{stat}{variable}[_{subgroup}]`: each {field} is
# replaced by that row's value. A [ ] part is optional: it is left out in the rows where a field inside it is NA.
fill_template_rows <- function(template, grid) {
  optional <- str_match_all(template, "\\[([^\\]]*)\\]")[[1]] # column 1: with brackets; column 2: the inside
  with_optional <- reduce(
    seq_len(nrow(optional)),
    .init = rep(template, nrow(grid)),
    \(text, i) {
      fields <- str_match_all(optional[i, 2], "\\{(\\w+)\\}")[[1]][, 2]
      drop <- reduce(map(fields, \(field) is.na(grid[[field]])), `|`)
      str_replace(
        text,
        fixed(optional[i, 1]),
        if_else(drop, "", optional[i, 2])
      )
    }
  )
  reduce(names(grid), .init = with_optional, \(text, field) {
    fill_field(text, field, coalesce(as.character(grid[[field]]), ""))
  })
}

# Every source column one family can produce: one row per column with its output indicator, from_category,
# category, subject, subgroup, window and statistic. `template`: the file block's, used unless the family has its own.
expand_family <- function(family, template, spec) {
  template <- family$template %||% template
  # `variable` is a list of source names (the indicator is indicator_name() of each), or a map from source name to indicator, or a list
  # that mixes the two: a bare name, or an item {name: indicator} where EQAO's spelling must not decide the indicator. In a map the
  # indicator may be {name, subject} when the subject belongs to the variable (OverallM: {name: overall_achievement, subject: Math}).
  variables <- family$variable
  items <- if (!is.null(names(variables))) {
    imap(variables, \(def, stem) list(stem = stem, def = def))
  } else {
    map(variables, \(item) {
      if (is.list(item)) {
        list(stem = names(item), def = item[[1]])
      } else {
        list(stem = item, def = NULL)
      }
    })
  }
  variable <- unname(map_chr(items, "stem"))
  indicator <- unname(map_chr(items, \(item) {
    if (is.null(item$def)) indicator_name(item$stem) else output_name(item$def)
  }))
  variable_subject <- unname(map_chr(items, \(item) {
    def_field(item$def, "subject")
  }))
  # `stat: none` marks student-level columns, which carry no statistic.
  stat <- if (identical(family$stat, "none")) {
    NA_character_
  } else {
    family$stat %||% spec$default_stats %||% names(spec$stats)
  }
  grid <- expand_grid(
    stat = stat,
    tibble(variable, indicator, variable_subject),
    from_category = family$from_category %||% NA_character_,
    category = family$category %||% NA_character_,
    subject = family$subject %||% NA_character_,
    subgroup = family$subgroup %||% NA_character_,
    window = family$window %||% NA_character_
  )
  grid |>
    mutate(
      column = fill_template_rows(template, grid),
      subject = coalesce(subject, variable_subject),
      labels = family$labels %||% NA_character_,
      table = family$table %||% "results",
      # fixed output columns of this family, e.g. subject: mathematics
      attributes = list(family$attributes %||% list())
    ) |>
    select(-variable_subject)
}

# The `students` columns of a student-level file block `d`: one row per source column the block lists under
# `students`. Each is described once in `student_fields`; the block's own entry wins over the spec's shared one.
expand_students <- function(spec, d) {
  shared <- spec$student_fields[setdiff(
    names(spec$student_fields),
    names(d$student_fields)
  )]
  fields <- c(d$student_fields, shared)
  unknown <- setdiff(d$students, names(fields))
  if (length(unknown)) {
    stop(
      "students lists columns missing from student_fields: ",
      str_c(unknown, collapse = ", "),
      call. = FALSE
    )
  }
  listed <- fields[d$students]
  tibble(
    column = d$students,
    indicator = map_chr(listed, output_name),
    labels = map_chr(listed, def_field, field = "labels"),
    # `na`: the tokens that mean "no value" in a column with no label set. `[[`, not `$`, which would partially
    # match `name`.
    na = map(listed, \(def) {
      if (is.list(def)) as.character(unlist(def[["na"]])) else character()
    }),
    table = "students",
    family = 0L
  )
}

# Every source column of one file block, one row each, with its output dimensions, table and family number.
# The result is cached: it is asked for many times per file and is most of the run time otherwise. The cache key
# is the content the expansion is built from, so an edited spec is expanded again.
.expanded <- new.env()
expand_columns <- function(spec, file_id) {
  d <- spec$columns[[file_id]]
  if (is.null(d)) {
    stop("spec has no columns for file id '", file_id, "'", call. = FALSE)
  }
  key <- digest::digest(list(
    d,
    spec$stats,
    spec$default_stats,
    spec$student_fields
  ))
  if (is.null(.expanded[[key]])) {
    families <- d$families |>
      imap(\(family, i) {
        mutate(expand_family(family, d$template, spec), family = i)
      }) |>
      list_rbind()
    .expanded[[key]] <- if (is.null(d$students)) {
      families
    } else {
      bind_rows(expand_students(spec, d), families)
    }
  }
  .expanded[[key]]
}

# The codes of label set `set` that mean "no value" in the student tables: the cell becomes NA and the code's label
# is kept as the reason. They are the codes whose label is listed in the spec's `no_value_labels` (it means "no
# value" in every set) plus the codes listed for this set in `no_value_tokens` (the non-level codes of a level).
no_value_tokens <- function(spec, set) {
  if (is.na(set)) {
    return(character())
  }
  labels <- unlist(spec$label_sets[[set]])
  by_label <- names(labels)[labels %in% unlist(spec$no_value_labels)]
  unique(c(by_label, as.character(unlist(spec$no_value_tokens[[set]]))))
}

# The id columns of one file (source name -> output name or {name, labels}): the spec's shared ones plus those
# the file's own block adds (Grade in the G3/G6 files); the block's entry wins. `absent_id_columns` of the
# block lists the shared ones this file does not have.
file_id_columns <- function(spec, file_id) {
  d <- spec$columns[[file_id]]
  shared <- spec$id_columns[setdiff(
    names(spec$id_columns),
    names(d$id_columns)
  )]
  ids <- c(shared, d$id_columns)
  ids[setdiff(names(ids), d$absent_id_columns)]
}

# One row per header column with its `status`: "id", "matched" (exactly one family produces it), "duplicate"
# (several do) or "unmatched" (the spec does not explain it).
match_columns <- function(header, spec, file_id) {
  produced <- expand_columns(spec, file_id) |>
    filter(column %in% header) |>
    count(column, name = "n_families")
  tibble(column = header) |>
    left_join(produced, by = "column") |>
    mutate(
      status = case_when(
        column %in% names(file_id_columns(spec, file_id)) ~ "id",
        is.na(n_families) ~ "unmatched",
        n_families > 1 ~ "duplicate",
        .default = "matched"
      )
    )
}

# The columns the spec expects in a file but the header lacks.
absent_columns <- function(header, spec, file_id) {
  expected <- c(
    names(file_id_columns(spec, file_id)),
    expand_columns(spec, file_id)$column
  )
  setdiff(expected, header)
}

# ---- duplicate columns in one header -----------------------------------------------------------

# Some files repeat a column. A file block declares each repeat as
# `duplicate_columns: {<extra header name>: <keeper header name>}`; where the two names are equal the
# extra is the second occurrence. Returns one row per extra with its position in the header and its keeper's.
# Stops on a repeated name (compared without regard to case) that the block does not declare, and on a
# declaration the header does not show.
duplicate_plan <- function(header, spec, file_id) {
  declared <- spec$columns[[file_id]]$duplicate_columns %||% list()
  position <- \(name, nth) which(header == name)[nth]
  plan <- tibble(
    extra = names(declared) %||% character(),
    keeper = as.character(unlist(declared))
  ) |>
    mutate(
      extra_position = map2_int(extra, keeper, \(e, k) {
        position(e, if (e == k) 2L else 1L)
      }),
      keeper_position = map_int(keeper, position, nth = 1L)
    )
  absent <- plan |> filter(is.na(extra_position) | is.na(keeper_position))
  if (nrow(absent)) {
    stop(
      "file ",
      file_id,
      " declares duplicate columns the header does not show: ",
      str_c(absent$extra, collapse = ", "),
      call. = FALSE
    )
  }
  lower <- str_to_lower(header)
  undeclared <- setdiff(
    unique(lower[duplicated(lower)]),
    str_to_lower(plan$extra)
  )
  if (length(undeclared)) {
    stop(
      "file ",
      file_id,
      " repeats header names the spec does not declare under duplicate_columns: ",
      str_c(undeclared, collapse = ", "),
      call. = FALSE
    )
  }
  plan
}

# `columns`: the file's cells as a list of character vectors in header order, named by the header; `plan`: from
# duplicate_plan(). Returns the list without the extras whose contents equal their keeper's. An extra that
# differs is kept under the name `<name>_dup`, with a warning, so both can be compared; the spec does not map
# that name, so the unmatched-column check then stops the document until the analyst decides what it is.
resolve_duplicate_columns <- function(columns, plan) {
  same <- map2_lgl(plan$extra_position, plan$keeper_position, \(e, k) {
    identical(columns[[e]], columns[[k]])
  })
  if (any(!same)) {
    warning(
      "duplicate columns hold different values, kept as <name>_dup: ",
      str_c(plan$extra[!same], collapse = ", "),
      call. = FALSE
    )
  }
  names(columns)[plan$extra_position[!same]] <- str_c(plan$extra[!same], "_dup")
  columns[setdiff(seq_along(columns), plan$extra_position[same])]
}
