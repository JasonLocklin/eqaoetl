# The check of the counting columns against EQAO's published counts. It works school by school, in the release that is not suppressed, where
# EQAO publishes a number. It compares the students the build counts (the columns of `student_results` and `student_other_attempts` that
# start with `counts_in_`) with the school-level `fully_participating_count` and `registered_count` of `results`. The build stops in two
# cases. In the first, the share of schools that agree exactly falls below COUNT_CHECK_MIN_SHARE for an enforced figure in an assessment and
# school year (fully participating and registered, where the columns can count them). In the second, an enforced published figure has no
# rebuilt row at all. The check lists every figure it does not compare, with its cause (skipped_counts()). These are small functions on lazy
# (dbplyr) or ordinary tables. _02_tidy.qmd calls `count_check()` where the student tables exist (the public flow has none and skips it).
# They need dplyr, tidyr, stringr and tibble, and `flag()` (R/build.R).

# The share of schools that must agree exactly (an enforced figure below it is an error). Safer than "any difference"
# for a board whose files have not been seen. A board whose students EQAO counts the same way gets 100%.
COUNT_CHECK_MIN_SHARE <- 0.95

# What a school-subject is told apart by, in the published and the rebuilt counts. The Grade 3 and 6 files are one assessment (G36) in the
# student tables.
COUNT_KEYS <- c(
  "school_year",
  "assessment",
  "eligibility",
  "administration",
  "school_number",
  "subject"
)

# From this school year the Grade 10 fall and spring counts are enforced. The 2021-2022 file holds about one record per student, so the fall
# count cannot be rebuilt.
ENFORCED_ADMINISTRATION_FROM <- "2022-2023"

# ---- the published counts ------------------------------------------------------------------------------

# One row per school, subject (and, in Grade 10, eligibility and administration) and figure, where EQAO publishes a number.
published_counts <- function(results, boards) {
  # only the boards whose students are in the student tables: a figure of another board cannot be rebuilt from them
  school_rows <- results |>
    filter(
      org_level == "school",
      release == "unsuppressed",
      subject != "overall",
      board_number %in% boards
    )
  union_all(
    school_rows |>
      mutate(
        figure = "fully_participating",
        published = fully_participating_count
      ),
    school_rows |> mutate(figure = "registered", published = registered_count)
  ) |>
    filter(!is.na(published)) |>
    summarise(
      published = sum(published, na.rm = TRUE),
      .by = all_of(c(COUNT_KEYS, "figure"))
    ) |>
    collect()
}

# ---- the rebuilt counts --------------------------------------------------------------------------------

# The student tables' keys in the published tables' words: Grades 3 and 6 are told apart by `grade`. Only Grade 10 has an eligibility.
as_published_keys <- function(x) {
  x |>
    mutate(
      assessment = if_else(assessment == "G36", paste0("G", grade), assessment),
      eligibility = coalesce(eligibility_status, "none")
    )
}

# The counts of one scope. `rows`: the result rows, `scope`: "overall" (the overall columns) or "administration" (the columns of the row's
# own administration). `known` is FALSE where a registered column is NA because the year's files cannot give it (file_cannot_tell, no_rule):
# the group is not compared. A record NA for want of an organisation flag (no_organisation_flag) counts as not registered, so it shows as a
# difference rather than hiding its school.
rebuild_counts <- function(rows, scope) {
  fp <- str_c("counts_in_", scope, "_fully_participating")
  reg <- str_c("counts_in_", scope, "_registered")
  reg_reason <- str_c(reg, "_na_reason")
  rows <- rows |>
    filter(subject != "overall") |>
    as_published_keys()
  if (scope == "overall") {
    rows <- rows |>
      mutate(administration = if_else(assessment == "G10", "overall", "none"))
  }
  rows |>
    summarise(
      fully_participating = sum(if_else(.data[[fp]], 1L, 0L), na.rm = TRUE),
      registered = sum(if_else(.data[[reg]], 1L, 0L), na.rm = TRUE),
      registered_known = sum(
        if_else(
          is.na(.data[[reg]]) &
            coalesce(.data[[reg_reason]], "") != "no_organisation_flag",
          1L,
          0L
        ),
        na.rm = TRUE
      ) ==
        0L,
      .by = all_of(COUNT_KEYS)
    ) |>
    mutate(scope = scope)
}

# The overall figures of every assessment, and the figures of each Grade 10 administration from both result tables.
# Every included sitting of the administration counts, the marked one in student_results and the other in student_other_attempts.
rebuilt_counts <- function(student_results, student_other_attempts) {
  administration_columns <- c(
    "assessment",
    "grade",
    "school_year",
    "school_number",
    "subject",
    "eligibility_status",
    "administration",
    "counts_in_administration_fully_participating",
    "counts_in_administration_registered",
    "counts_in_administration_registered_na_reason"
  )
  both_tables <- union_all(
    student_results |> select(all_of(administration_columns)),
    student_other_attempts |> select(all_of(administration_columns))
  )
  bind_rows(
    rebuild_counts(student_results, "overall") |> collect(),
    rebuild_counts(
      both_tables |> filter(assessment == "G10"),
      "administration"
    ) |>
      collect()
  ) |>
    pivot_longer(
      c(fully_participating, registered),
      names_to = "figure",
      values_to = "rebuilt"
    ) |>
    mutate(known = if_else(figure == "registered", registered_known, TRUE)) |>
    select(-registered_known)
}

# The scope of a published row: the Grade 10 fall and spring figures are of their administration, every other is overall.
add_scope <- function(x) {
  x |>
    mutate(
      scope = if_else(
        assessment == "G10" & administration %in% c("fall", "spring"),
        "administration",
        "overall"
      )
    )
}

# Whether the build stops on the figure: a Grade 10 administration only from ENFORCED_ADMINISTRATION_FROM.
is_enforced <- function(administration, school_year) {
  !administration %in% c("fall", "spring") |
    school_year >= ENFORCED_ADMINISTRATION_FROM
}

# ---- the comparison ------------------------------------------------------------------------------------

# Every published school figure beside the rebuilt one (0 where the school has no counted student). A registered group the columns cannot
# count (their reason says why) is left out, and so is a whole assessment and year where none can be counted.
compare_counts <- function(published, rebuilt) {
  published |>
    add_scope() |>
    left_join(rebuilt, by = c(COUNT_KEYS, "figure", "scope")) |>
    mutate(
      rebuilt_in_source = !is.na(rebuilt),
      rebuilt = coalesce(rebuilt, 0L),
      known = coalesce(known, TRUE)
    ) |>
    filter(
      any(known & rebuilt_in_source),
      .by = c(assessment, school_year, figure, scope)
    ) |>
    filter(known) |>
    mutate(difference = rebuilt - published, exact = difference == 0L) |>
    select(-known, -rebuilt_in_source)
}

# Every assessment, school year, figure and scope that the comparison leaves out, with the cause.
#   `no_published_row`: the student tables have it, but EQAO publishes no school number.
#   `no_rebuilt_row`: EQAO publishes a number, but the student tables have no row for it.
#   `na_with_reason`: the columns are NA with a reason (file_cannot_tell or no_rule). This is the registered figure of 2021-2022 and
#     2022-2023, and of Grade 9 2023-2024.
# `enforced` is TRUE for a `no_rebuilt_row` figure that is_enforced(): the build stops on it, as skipped_findings() says. Every other row is
# a note.
skipped_counts <- function(published, rebuilt) {
  scoped <- published |>
    add_scope()
  group_keys <- c("assessment", "school_year", "figure", "scope")
  published_groups <- scoped |>
    summarise(administration = first(administration), .by = all_of(group_keys))
  rebuilt_groups <- rebuilt |>
    summarise(has_known = any(known), .by = all_of(group_keys))
  from_published <- published_groups |>
    left_join(rebuilt_groups, by = group_keys) |>
    mutate(
      cause = case_when(
        is.na(has_known) ~ "no_rebuilt_row",
        !has_known ~ "na_with_reason",
        .default = NA_character_
      )
    ) |>
    filter(!is.na(cause)) |>
    select(all_of(group_keys), administration, cause)
  from_rebuilt <- rebuilt_groups |>
    anti_join(published_groups, by = group_keys) |>
    transmute(
      across(all_of(group_keys)),
      administration = if_else(
        scope == "administration",
        "fall_or_spring",
        "none"
      ),
      cause = "no_published_row"
    )
  bind_rows(from_published, from_rebuilt) |>
    mutate(
      enforced = cause == "no_rebuilt_row" &
        is_enforced(administration, school_year)
    ) |>
    select(-administration) |>
    arrange(assessment, school_year, figure, scope)
}

# The findings of the skipped figures: an error for an enforced published figure that the student tables cannot rebuild at all, a note for
# each other.
skipped_findings <- function(skipped) {
  what <- str_c(
    skipped$school_year,
    " ",
    str_replace_all(skipped$figure, "_", " "),
    " (",
    skipped$assessment,
    if_else(skipped$scope == "administration", ", fall and spring", ""),
    ")"
  )
  figures <- tibble(what, cause = skipped$cause, enforced = skipped$enforced)
  bind_rows(
    flag(
      "count_model",
      filter(figures, enforced),
      "{what}",
      str_c(
        "EQAO publishes this figure and the student tables have no row for it ({cause}): the counting columns cannot be checked, so the ",
        "build stops"
      )
    ),
    flag(
      "count_model",
      filter(figures, !enforced),
      "{what}",
      "not compared ({cause})",
      "note"
    )
  )
}

# The share of schools that agree exactly, by assessment, eligibility, administration, school year and figure. `enforced` says whether the
# build stops below the cut-off.
summarise_counts <- function(compared, min_share = COUNT_CHECK_MIN_SHARE) {
  compared |>
    summarise(
      school_subjects = n(),
      share_exact = mean(exact),
      within_1 = mean(abs(difference) <= 1L),
      .by = c(assessment, eligibility, administration, school_year, figure)
    ) |>
    mutate(
      # registered figures are enforced too: a year the columns cannot count never reaches this table
      enforced = is_enforced(administration, school_year),
      below_cutoff = share_exact < min_share
    ) |>
    arrange(assessment, eligibility, administration, figure, school_year)
}

# What the figure is called in a message.
figure_label <- function(assessment, eligibility, administration, figure) {
  population <- if_else(
    eligibility == "none",
    "",
    str_c(", ", str_replace_all(eligibility, "_", " "))
  )
  window <- if_else(
    administration %in% c("fall", "spring"),
    str_c(", ", administration, " administration"),
    ""
  )
  str_c(
    str_replace_all(figure, "_", " "),
    " (",
    assessment,
    population,
    window,
    ")"
  )
}

# The findings: an error for an enforced figure below the cut-off. A note for a reported figure that is not exact everywhere.
count_check_findings <- function(summary, min_share = COUNT_CHECK_MIN_SHARE) {
  text <- summary |>
    mutate(
      what = str_c(
        school_year,
        " ",
        figure_label(assessment, eligibility, administration, figure)
      ),
      how = str_c(
        "the student tables give EQAO's published count at ",
        sprintf("%.1f%%", 100 * share_exact),
        " of ",
        school_subjects,
        " school-subjects (",
        sprintf("%.1f%%", 100 * within_1),
        " within 1)"
      )
    )
  stops <- text |> filter(enforced, below_cutoff)
  reports <- text |> filter(!enforced, share_exact < 1)
  bind_rows(
    flag(
      "count_model",
      stops,
      "{what}",
      str_c(
        "{how}, below the ",
        sprintf("%.0f%%", 100 * min_share),
        " that must agree exactly: the counting columns do not rebuild this published figure for this board"
      )
    ),
    flag(
      "count_model",
      reports,
      "{what}",
      "{how}; reported, not enforced",
      "note"
    )
  )
}

# The check on the tables of a build. Without student tables (the public flow) it does nothing. Returns the findings, the summary, the
# skipped figures and every differing school.
count_check <- function(tables, min_share = COUNT_CHECK_MIN_SHARE) {
  needed <- c("results", "student_results", "student_other_attempts")
  if (!all(needed %in% names(tables))) {
    return(list(
      findings = no_findings(),
      summary = NULL,
      skipped = NULL,
      differences = NULL
    ))
  }
  boards <- tables$student_results |>
    distinct(board_number) |>
    pull(board_number)
  published <- published_counts(tables$results, boards)
  rebuilt <- rebuilt_counts(
    tables$student_results,
    tables$student_other_attempts
  )
  compared <- compare_counts(published, rebuilt)
  skipped <- skipped_counts(published, rebuilt)
  summary <- summarise_counts(compared, min_share)
  list(
    findings = bind_rows(
      count_check_findings(summary, min_share),
      skipped_findings(skipped)
    ),
    summary = summary,
    skipped = skipped,
    differences = compared |>
      filter(!exact) |>
      arrange(
        assessment,
        eligibility,
        administration,
        school_year,
        figure,
        school_number,
        subject
      )
  )
}
