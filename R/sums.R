# The sums the published figures must obey. Each check adds up rows of one analysis table and compares the total with the figure it should equal.
# A group is checked only where none of its numbers is withheld (NA), so the suppressed release is checked where it shows everything.
# Every check here held on the real data of 2021-22 to 2025-26 (the first real run, 2026-11-11), and a group that does not add up is an error: the build stops
# (the user's decision, 2026-11-15). So a failure means a file was read wrong, or EQAO published figures that disagree with each other; either way an analyst must look.
# These are small functions on lazy (dbplyr) tables. _02_tidy.qmd calls `sum_checks(tables)`. They need dplyr, stringr and tibble, `flag()` (R/build.R)
# and ANALYSIS_ORG_KEY (R/tables.R).

# Grade 10 leaves the exempt students out of its registered count; Grades 3, 6 and 9 count them in (observed on the real data, 2026-10-26: the gap equals the exempt
# count in 328 of 330 Grade 10 groups).
REGISTERED_WITHOUT_EXEMPT <- "G10"
# A province row may be this many students off in participation: two province rows of 2023-2024 were one student off (observed, 2026-11-11; EQAO's rounding of
# the province total is the likely cause, not confirmed). School and board rows must be exact.
PARTICIPATION_PROVINCE_TOLERANCE <- 1L
# The outcomes that meet the provincial standard (Grade 10: successful).
MET_STANDARD_OUTCOMES <- c("level_3", "level_4", "successful")
# The level distributions a cohort file repeats: the levels of its own assessment (matched on assessment, as the real-data probe P9 did).
COHORT_LEVEL_INDICATORS <- c("g6_achievement", "g9_achievement")
COHORT_LEVEL_OUTCOMES <- c(
  "below_level_1",
  "level_1",
  "level_2",
  "level_3",
  "level_4"
)

# One error naming the check, the table, how many groups do not add up and the first few of them. `off`: a lazy table of the groups that fail.
sum_finding <- function(off, check, table, what, describe) {
  n <- off |> count() |> pull(n)
  if (n == 0L) {
    return(no_findings())
  }
  first <- off |>
    arrange(school_year, assessment, org_level, board_mident, school_mident) |>
    head(3L) |>
    collect()
  flag(
    check,
    tibble(n, first = str_c(describe(first), collapse = "; ")),
    table,
    str_c("{n} group(s) where ", what, ". First: {first}")
  )
}

# "G3 2023-2024 school 12345 reading": the organisation a failing row is of (a key column holds `none` where it does not apply)
org_label <- function(x) {
  str_c(
    x$assessment,
    " ",
    x$school_year,
    " ",
    x$org_level,
    if_else(
      x$org_level == "province",
      "",
      str_c(
        " ",
        if_else(x$school_mident != "none", x$school_mident, x$board_mident)
      )
    )
  )
}
group_label <- function(x) str_c(org_label(x), " ", x$subject)

# P1: the participation statuses add up to the registered students (Grade 10: without the exempt).
# `tolerant_levels`: the organisation levels that may be PARTICIPATION_PROVINCE_TOLERANCE students off (the open-data build passes all three).
sum_participation <- function(participation, tolerant_levels = "province") {
  off <- participation |>
    summarise(
      total = sum(count, na.rm = TRUE),
      exempt = sum(if_else(status == "exempt", count, 0L), na.rm = TRUE),
      withheld = sum(if_else(is.na(count), 1L, 0L), na.rm = TRUE),
      registered = max(registered_count, na.rm = TRUE),
      .by = all_of(c(ANALYSIS_ORG_KEY, "subject"))
    ) |>
    filter(withheld == 0L, !is.na(registered)) |>
    mutate(
      expected = if_else(
        assessment %in% !!REGISTERED_WITHOUT_EXEMPT,
        total - exempt,
        total
      ),
      tolerance = if_else(
        org_level %in% !!tolerant_levels,
        !!PARTICIPATION_PROVINCE_TOLERANCE,
        0L
      )
    ) |>
    filter(abs(expected - registered) > tolerance)
  sum_finding(
    off,
    "sum_participation",
    "participation",
    "the statuses do not add up to registered_count (Grade 10: without the exempt)",
    \(x) {
      str_c(group_label(x), ": ", x$expected, " against ", x$registered)
    }
  )
}

# P2: the outcomes add up to the fully participating students (levels, levels_by_group).
sum_levels <- function(levels, table) {
  off <- levels |>
    summarise(
      shown = sum(count, na.rm = TRUE),
      withheld = sum(if_else(is.na(count), 1L, 0L), na.rm = TRUE),
      base = max(fully_participating_count, na.rm = TRUE),
      .by = all_of(setdiff(TABLE_KEYS[[table]], "outcome"))
    ) |>
    filter(withheld == 0L, !is.na(base), shown != base)
  sum_finding(
    off,
    "sum_levels",
    table,
    "the outcomes do not add up to fully_participating_count",
    \(x) {
      str_c(group_label(x), ": ", x$shown, " against ", x$base)
    }
  )
}

# P3: met_standard_count is level 3 plus level 4 (Grade 10: successful).
sum_met_standard <- function(results, levels) {
  key <- c(ANALYSIS_ORG_KEY, "subject")
  met <- levels |>
    summarise(
      met = sum(
        if_else(outcome %in% !!MET_STANDARD_OUTCOMES, count, 0L),
        na.rm = TRUE
      ),
      withheld = sum(if_else(is.na(count), 1L, 0L), na.rm = TRUE),
      .by = all_of(key)
    ) |>
    filter(withheld == 0L)
  off <- results |>
    filter(!is.na(met_standard_count)) |>
    inner_join(met, by = key) |>
    filter(met != met_standard_count)
  sum_finding(
    off,
    "sum_met_standard",
    "results",
    "met_standard_count is not level 3 plus level 4 (Grade 10: successful) of levels",
    \(x) {
      str_c(group_label(x), ": ", x$met_standard_count, " against ", x$met)
    }
  )
}

# P5: a board's fully participating students are the sum of its schools', where every school's figure is shown.
sum_board_schools <- function(results) {
  key <- c(
    "school_year",
    "release",
    "assessment",
    "eligibility",
    "administration",
    "language",
    "board_mident",
    "subject"
  )
  schools <- results |>
    filter(org_level == "school") |>
    summarise(
      schools = sum(fully_participating_count, na.rm = TRUE),
      withheld = sum(
        if_else(is.na(fully_participating_count), 1L, 0L),
        na.rm = TRUE
      ),
      .by = all_of(key)
    ) |>
    filter(withheld == 0L)
  off <- results |>
    filter(org_level == "board", !is.na(fully_participating_count)) |>
    inner_join(schools, by = key) |>
    filter(schools != fully_participating_count)
  sum_finding(
    off,
    "sum_board_schools",
    "results",
    "a board's fully_participating_count is not the sum of its schools'",
    \(x) {
      str_c(
        group_label(x),
        ": ",
        x$fully_participating_count,
        " against ",
        x$schools
      )
    }
  )
}

# P6: a last_year cell repeats the earlier year's current cell. Two years back (two_years_ago) is not checked: the real data has not shown it holds.
sum_windows <- function(published_cells) {
  key <- setdiff(RESULTS_KEY, c("school_year", "reporting_window"))
  earlier <- published_cells |>
    filter(reporting_window == "current", !is.na(count)) |>
    select(all_of(key), data_year = school_year, current = count)
  off <- published_cells |>
    filter(reporting_window == "last_year", !is.na(count)) |>
    inner_join(earlier, by = c(key, "data_year")) |>
    filter(count != current)
  sum_finding(
    off,
    "sum_windows",
    "published_cells",
    "a last_year count differs from the earlier year's current count",
    \(x) {
      str_c(
        org_label(x),
        " ",
        x$indicator,
        " ",
        x$category,
        ": ",
        x$count,
        " against ",
        x$current
      )
    }
  )
}

# P9: the level distribution a cohort file repeats (Grade 6 and Grade 9 achievement) equals levels of the same organisation, year and subject.
sum_cohort_levels <- function(published_cells, levels) {
  cohort <- published_cells |>
    filter(
      product == "cohort",
      reporting_window == "current",
      indicator %in% !!COHORT_LEVEL_INDICATORS,
      category %in% !!COHORT_LEVEL_OUTCOMES,
      !is.na(count)
    ) |>
    select(
      org_level,
      board_mident,
      school_mident,
      school_year,
      release,
      assessment,
      language,
      subject,
      outcome = category,
      cohort_count = count
    )
  off <- cohort |>
    inner_join(
      levels |>
        filter(eligibility == "none", !is.na(count)) |>
        select(
          org_level,
          board_mident,
          school_mident,
          school_year,
          release,
          assessment,
          language,
          subject,
          outcome,
          count
        ),
      by = c(
        "org_level",
        "board_mident",
        "school_mident",
        "school_year",
        "release",
        "assessment",
        "language",
        "subject",
        "outcome"
      )
    ) |>
    filter(count != cohort_count)
  sum_finding(
    off,
    "sum_cohort_levels",
    "levels",
    "a cohort file's level count differs from levels",
    \(x) {
      str_c(
        group_label(x),
        " ",
        x$outcome,
        ": ",
        x$cohort_count,
        " against ",
        x$count
      )
    }
  )
}

# P10: the transitions of a cohort add up to its matched students.
sum_transitions <- function(cohorts, cohort_transitions) {
  key <- c(ANALYSIS_ORG_KEY, "cohort", "subject")
  totals <- cohort_transitions |>
    summarise(
      total = sum(count, na.rm = TRUE),
      withheld = sum(if_else(is.na(count), 1L, 0L), na.rm = TRUE),
      .by = all_of(key)
    ) |>
    filter(withheld == 0L)
  off <- cohorts |>
    filter(!is.na(cohort_matched_count)) |>
    inner_join(totals, by = key) |>
    filter(total != cohort_matched_count)
  sum_finding(
    off,
    "sum_transitions",
    "cohort_transitions",
    "the transitions do not add up to cohort_matched_count",
    \(x) {
      str_c(
        group_label(x),
        " ",
        x$cohort,
        ": ",
        x$total,
        " against ",
        x$cohort_matched_count
      )
    }
  )
}

# Every sum whose tables were built. `tables`: the named list of lazy tables of _02_tidy.qmd.
sum_checks <- function(tables, tolerant_levels = "province") {
  has <- \(...) all(c(...) %in% names(tables))
  bind_rows(
    if (has("participation")) {
      sum_participation(tables$participation, tolerant_levels)
    },
    if (has("levels")) sum_levels(tables$levels, "levels"),
    if (has("levels_by_group")) {
      sum_levels(tables$levels_by_group, "levels_by_group")
    },
    if (has("results", "levels")) {
      sum_met_standard(tables$results, tables$levels)
    },
    if (has("results")) sum_board_schools(tables$results),
    if (has("published_cells")) sum_windows(tables$published_cells),
    if (has("published_cells", "levels")) {
      sum_cohort_levels(tables$published_cells, tables$levels)
    },
    if (has("cohorts", "cohort_transitions")) {
      sum_transitions(tables$cohorts, tables$cohort_transitions)
    }
  )
}
