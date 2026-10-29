# The check of the counting columns against EQAO's published counts: school by school, the students the build counts (the columns of
# `student_results` and `student_other_attempts` that start with `counts_in_`) against the school-level `fully_participating_count` and
# `registered_count` of `results`, in the release that is not suppressed, where EQAO publishes a number. The build stops when the share of
# schools that agree exactly falls below COUNT_CHECK_MIN_SHARE for an enforced figure in an assessment and school year. Small functions on lazy
# (dbplyr) or ordinary tables; _02_tidy.qmd calls `count_check()` where the student tables exist (the public flow has none and skips it).
# They need dplyr, tidyr, stringr and tibble, and `finding()` (R/lint.R).

# The share of schools that must agree exactly (an enforced figure below it is an error). The user's choice, 2026-10-27: safer than "any difference", for a
# board whose files have not been seen; a board whose students EQAO counts the same way gets 100%.
COUNT_CHECK_MIN_SHARE <- 0.95

# What a school-subject is told apart by, in the published and the rebuilt counts. The Grade 3 and 6 files are one assessment (G36) in the student tables.
COUNT_KEYS <- c("school_year", "assessment", "eligibility", "administration", "school_mident", "subject")

# From this school year the Grade 10 fall and spring counts are enforced: the 2021-2022 file holds about one record per student, so the fall count cannot be rebuilt.
ENFORCED_ADMINISTRATION_FROM <- "2022-2023"

# ---- the published counts ------------------------------------------------------------------------------

# One row per school, subject (and, in Grade 10, eligibility and administration) and figure, where EQAO publishes a number.
published_counts <- function(results, boards) {
  # only the boards whose students are in the student tables: a figure of another board cannot be rebuilt from them
  school_rows <- results |>
    filter(org_level == "school", release == "unsuppressed", subject != "overall", board_mident %in% boards)
  union_all(
    school_rows |> mutate(figure = "fully_participating", published = fully_participating_count),
    school_rows |> mutate(figure = "registered", published = registered_count)
  ) |>
    filter(!is.na(published)) |>
    group_by(across(all_of(c(COUNT_KEYS, "figure")))) |>
    summarise(published = sum(published, na.rm = TRUE)) |>
    ungroup() |>
    collect()
}

# ---- the rebuilt counts --------------------------------------------------------------------------------

# The student tables' keys in the published tables' words: Grades 3 and 6 are told apart by `grade`; only Grade 10 has an eligibility.
as_published_keys <- function(x) {
  x |>
    mutate(
      assessment = if_else(assessment == "G36", paste0("G", grade), assessment),
      eligibility = coalesce(eligibility_status, "none")
    )
}

# The counts of one scope. `rows`: the result rows, `scope`: "overall" (the overall columns) or "administration" (the columns of the row's own administration).
# `known` is FALSE where a registered column is NA (its reason says why): the group is not compared.
rebuild_counts <- function(rows, scope) {
  fp <- str_c("counts_in_", scope, "_fully_participating")
  reg <- str_c("counts_in_", scope, "_registered")
  rows <- rows |>
    filter(subject != "overall") |>
    as_published_keys()
  if (scope == "overall") {
    rows <- rows |> mutate(administration = if_else(assessment == "G10", "overall", "none"))
  }
  rows |>
    group_by(across(all_of(COUNT_KEYS))) |>
    summarise(
      fully_participating = sum(if_else(.data[[fp]], 1L, 0L), na.rm = TRUE),
      registered = sum(if_else(.data[[reg]], 1L, 0L), na.rm = TRUE),
      registered_known = sum(if_else(is.na(.data[[reg]]), 1L, 0L), na.rm = TRUE) == 0L
    ) |>
    ungroup() |>
    mutate(scope = scope)
}

# The overall figures of every assessment, and the figures of each Grade 10 administration from both result tables (every included sitting of the
# administration counts, the marked one in student_results and the other in student_other_attempts).
rebuilt_counts <- function(student_results, student_other_attempts) {
  administration_columns <- c("assessment", "grade", "school_year", "school_mident", "subject", "eligibility_status", "administration", "counts_in_administration_fully_participating", "counts_in_administration_registered")
  both_tables <- union_all(
    student_results |> select(all_of(administration_columns)),
    student_other_attempts |> select(all_of(administration_columns))
  )
  bind_rows(
    rebuild_counts(student_results, "overall") |> collect(),
    rebuild_counts(both_tables |> filter(assessment == "G10"), "administration") |> collect()
  ) |>
    pivot_longer(
      c(fully_participating, registered),
      names_to = "figure",
      values_to = "rebuilt"
    ) |>
    mutate(known = if_else(figure == "registered", registered_known, TRUE)) |>
    select(-registered_known)
}

# ---- the comparison ------------------------------------------------------------------------------------

# Every published school figure beside the rebuilt one (0 where the school has no counted student). A registered group the columns cannot count
# (their reason says why) is left out, and so is a whole assessment and year where none can be counted.
compare_counts <- function(published, rebuilt) {
  published |>
    mutate(scope = if_else(assessment == "G10" & administration %in% c("fall", "spring"), "administration", "overall")) |>
    left_join(rebuilt, by = c(COUNT_KEYS, "figure", "scope")) |>
    mutate(
      rebuilt_in_source = !is.na(rebuilt),
      rebuilt = coalesce(rebuilt, 0L),
      known = coalesce(known, TRUE)
    ) |>
    group_by(assessment, school_year, figure, scope) |>
    filter(any(known & rebuilt_in_source)) |>
    ungroup() |>
    filter(known) |>
    mutate(difference = rebuilt - published, exact = difference == 0L) |>
    select(-known, -rebuilt_in_source)
}

# The share of schools that agree exactly, by assessment, eligibility, administration, school year and figure; `enforced` says whether the build stops below the cut-off.
summarise_counts <- function(compared, min_share = COUNT_CHECK_MIN_SHARE) {
  compared |>
    summarise(
      school_subjects = n(),
      share_exact = mean(exact),
      within_1 = mean(abs(difference) <= 1L),
      .by = c(assessment, eligibility, administration, school_year, figure)
    ) |>
    mutate(
      enforced = figure == "fully_participating" & (!administration %in% c("fall", "spring") | school_year >= ENFORCED_ADMINISTRATION_FROM),
      below_cutoff = share_exact < min_share
    ) |>
    arrange(assessment, eligibility, administration, figure, school_year)
}

# What the figure is called in a message.
figure_label <- function(assessment, eligibility, administration, figure) {
  population <- if_else(eligibility == "none", "", str_c(", ", str_replace_all(eligibility, "_", " ")))
  window <- if_else(administration %in% c("fall", "spring"), str_c(", ", administration, " administration"), "")
  str_c(str_replace_all(figure, "_", " "), " (", assessment, population, window, ")")
}

# The findings: an error for an enforced figure below the cut-off; a note for a reported figure that is not exact everywhere.
count_check_findings <- function(summary, min_share = COUNT_CHECK_MIN_SHARE) {
  text <- summary |>
    mutate(
      what = str_c(school_year, " ", figure_label(assessment, eligibility, administration, figure)),
      how = str_c(
        "the student tables give EQAO's published count at ", sprintf("%.1f%%", 100 * share_exact), " of ", school_subjects,
        " school-subjects (" , sprintf("%.1f%%", 100 * within_1), " within 1)"
      )
    )
  stops <- text |> filter(enforced, below_cutoff)
  reports <- text |> filter(!enforced, share_exact < 1)
  bind_rows(
    finding(
      rep("error", nrow(stops)),
      rep("count_model", nrow(stops)),
      stops$what,
      str_c(stops$how, ", below the ", sprintf("%.0f%%", 100 * min_share), " that must agree exactly: the counting columns do not rebuild this published figure for this board")
    ),
    finding(
      rep("note", nrow(reports)),
      rep("count_model", nrow(reports)),
      reports$what,
      str_c(reports$how, "; reported, not enforced")
    )
  )
}

# The check on the tables of a build. Without student tables (the public flow) it does nothing. Returns the findings, the summary and every differing school.
count_check <- function(tables, min_share = COUNT_CHECK_MIN_SHARE) {
  needed <- c("results", "student_results", "student_other_attempts")
  if (!all(needed %in% names(tables))) {
    return(list(findings = no_findings(), summary = NULL, differences = NULL))
  }
  boards <- tables$student_results |> distinct(board_mident) |> pull(board_mident)
  compared <- compare_counts(
    published_counts(tables$results, boards),
    rebuilt_counts(tables$student_results, tables$student_other_attempts)
  )
  summary <- summarise_counts(compared, min_share)
  list(
    findings = count_check_findings(summary, min_share),
    summary = summary,
    differences = compared |> filter(!exact) |> arrange(assessment, eligibility, administration, school_year, figure, school_mident, subject)
  )
}
