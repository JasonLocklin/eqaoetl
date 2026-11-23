# What the student tables say about counting students. The functions here cover these things:
#   the organisation flags on every row,
#   the columns that tell whether a row is in a published figure,
#   the best of a student's two sittings and the order of sittings in a year,
#   the IPRC columns in one coding,
#   the reasons for an empty value (never beside a value),
#   the questionnaire answers that are missing.
# They are small functions on lazy (dbplyr) tables. _02_tidy.qmd calls them. They need dplyr, dbplyr, rlang, stringr and tibble.
# They read the column names of the student tables (spec/tidy.yaml describes them).

# The organisation flags (per student): in the school's, board's and province's reports, and in the questionnaire reporting.
ORG_FLAGS <- c(
  "include_school",
  "include_board",
  "include_provincial",
  "include_sq"
)

# The labels of an include flag (the spec gives them): every label that starts with `included` counts in the figure.
INCLUDED <- "included%"
NOT_FULLY_PARTICIPATING <- "excluded_not_fully_participating"

# The assessments whose records hold a subject flag: Grades 3 and 6 (the flag is per subject, the organisation flags are on the `overall` row).
SUBJECT_FLAG_ASSESSMENTS <- c("G3", "G6", "G36")

# ---- the flags on every row ----------------------------------------------------------------------------

# Grades 3 and 6 hold the organisation flags on the student's `overall` row only. Copy them to the student's other rows (the overall row keeps
# its own). A row whose attempt has no overall row keeps NA. Grades 9 and 10 hold them on their one row. `results`: rows of one product with
# attempt_id, subject and the flag columns.
with_org_flags <- function(results) {
  flags <- intersect(ORG_FLAGS, colnames(results))
  results |>
    mutate(
      across(
        all_of(flags),
        \(x) {
          coalesce(
            x,
            max(if_else(subject == "overall", x, NA_character_), na.rm = TRUE)
          )
        }
      ),
      .by = attempt_id
    )
}

# The student's own flags, one row per attempt (for `students`): the one value the attempt's rows hold.
attempt_org_flags <- function(results) {
  results |>
    summarise(
      across(
        all_of(intersect(
          c("include_school", "include_board", "include_provincial"),
          colnames(results)
        )),
        \(x) max(x, na.rm = TRUE)
      ),
      .by = attempt_id
    )
}

# ---- the counting columns ------------------------------------------------------------------------------

# The rules by school year and assessment (NA = every assessment): why no registered count can be had (the reason column).
registered_rules <- function(
  files_without_registered = character(),
  no_rule = tibble(school_year = character(), assessment = character())
) {
  bind_rows(
    tibble(
      school_year = files_without_registered,
      assessment = NA_character_,
      reason = "file_cannot_tell"
    ),
    mutate(no_rule, reason = "no_rule")
  )
}

# The rules of every school year, read from the specs. A spec's `registered_count_rule` names, by assessment (`all` for every assessment), why the student files
# cannot give the registered count in its year. `file_cannot_tell` means the flags have only the codes 0 and 1. `no_rule` means the flags follow no single rule.
registered_rules_from_specs <- function(specs) {
  specs |>
    keep(\(spec) length(spec$registered_count_rule) > 0) |>
    map(\(spec) {
      tibble(
        school_year = spec$school_year,
        assessment = if_else(
          names(spec$registered_count_rule) == "all",
          NA_character_,
          names(spec$registered_count_rule)
        ),
        reason = unlist(spec$registered_count_rule, use.names = FALSE)
      )
    }) |>
    list_rbind() |>
    bind_rows(tibble(
      school_year = character(),
      assessment = character(),
      reason = character()
    ))
}

# Whether each student file rule of every school year has an Administration column (`in_file`), and whether any year's file of its assessment and product has
# one (`in_assessment`). The function reads this from the specs (`spec_columns` has one row per source column of every rule and year). It never reads the files a run loads.
# So an empty administration is NA (`not_in_source`) or `none` (a single administration) the same way, whichever years a board loads.
administration_in_specs <- function(specs, spec_columns) {
  rules <- specs |>
    map(\(spec) {
      map(spec$files, \(rule) {
        tibble(
          school_year = spec$school_year,
          file_id = rule$id,
          assessment = rule$assessment %||% NA_character_,
          product = rule$product %||% NA_character_
        )
      })
    }) |>
    list_flatten() |>
    list_rbind()
  student <- spec_columns |> filter(tidy_table == "students")
  rules |>
    semi_join(student, by = c("school_year", "file_id")) |>
    mutate(
      in_file = as.integer(
        paste(school_year, file_id) %in%
          with(
            filter(student, output_name == "administration"),
            paste(school_year, file_id)
          )
      )
    ) |>
    mutate(in_assessment = max(in_file), .by = c(assessment, product))
}

# case_when() formulas of the reason for a school year and assessment (`none` when the registered rule holds).
rule_reason_formulas <- function(rules) {
  pmap(rules, \(school_year, assessment, reason) {
    test <- if (is.na(assessment)) {
      rlang::expr(school_year == !!school_year)
    } else {
      rlang::expr(school_year == !!school_year & assessment == !!assessment)
    }
    rlang::expr(!!test ~ !!reason)
  })
}

# Whether each result row is in a published figure of its own administration (Grade 10 fall or spring, and for Grades 3, 6 and 9 the one figure).
# Fully participating means the organisation flag is included, in Grades 3 and 6 the subject flag is included too, and the row has a level or an OSSLT outcome.
# Registered means the organisation flag is included or not fully participating. It leaves out the subject the student is not required to write
# (`level_na_reason` not_required) and the Grade 10 exempt outcome. The `overall` row of Grades 3 and 6 is no subject's figure (FALSE). A no-data case (flags 2 to 4) is registered and not
# fully participating. NA where the organisation flag is missing. The registered column is NA with a reason where the year has no rule. `rules` is
# registered_rules(). `results` has the columns of student_results (with_org_flags() applied first).
# `level` and `level_na_reason` name the columns that hold the level the FILE states, before the back-fill from other files.
# A donor level would turn an included no-data record into a fully participating one, and its reason would replace `not_required`.
count_flags <- function(
  results,
  rules = registered_rules(),
  level = "level",
  level_na_reason = "level_na_reason"
) {
  reasons <- rule_reason_formulas(rules)
  reason_expr <- if (length(reasons)) {
    rlang::expr(case_when(!!!reasons, .default = "none"))
  } else {
    "none"
  }
  results |>
    mutate(
      in_org = include_school %like% INCLUDED,
      registered_org = in_org | include_school == NOT_FULLY_PARTICIPATING,
      in_subject = if_else(
        assessment %in% SUBJECT_FLAG_ASSESSMENTS,
        coalesce(include_subject %like% INCLUDED, FALSE),
        TRUE
      ),
      has_outcome = !is.na(.data[[level]]) | !is.na(osslt_outcome),
      required = coalesce(.data[[level_na_reason]] != "not_required", TRUE) &
        coalesce(osslt_outcome != "exempted", TRUE),
      rule_reason = !!reason_expr
    ) |>
    mutate(
      counts_in_administration_fully_participating = case_when(
        subject == "overall" ~ FALSE,
        is.na(include_school) ~ NA,
        .default = in_org & in_subject & has_outcome
      ),
      counts_in_administration_registered = case_when(
        rule_reason != "none" ~ NA,
        subject == "overall" ~ FALSE,
        is.na(include_school) ~ NA,
        .default = registered_org & required
      ),
      counts_in_administration_registered_na_reason = case_when(
        rule_reason != "none" ~ rule_reason,
        subject != "overall" & is.na(include_school) ~ "no_organisation_flag",
        .default = "none"
      )
    ) |>
    select(
      -in_org,
      -registered_org,
      -in_subject,
      -has_outcome,
      -required,
      -rule_reason
    )
}

# The columns of the figure over the whole school year (the Grade 10 fall and spring sittings together). For the rows of
# student_results they are the same as the administration's. student_other_attempts has the administration columns only.
# So bind_rows() of the two tables cannot count a repeat sitting in the overall figure.
with_overall_counts <- function(results) {
  results |>
    mutate(
      counts_in_overall_fully_participating = counts_in_administration_fully_participating,
      counts_in_overall_registered = counts_in_administration_registered,
      counts_in_overall_registered_na_reason = counts_in_administration_registered_na_reason
    )
}

# ---- the student-level counting columns ------------------------------------------------------------------

# One row per attempt: fully participating in at least one subject (the published `fully_participating_any_subject_count`) and registered (the
# organisation flag included or not fully participating. NA with its reason where the registered rule has none). `results`: rows with the administration columns.
student_counts <- function(results) {
  results |>
    summarise(
      counts_as_fully_participating_any_subject = any(
        counts_in_administration_fully_participating,
        na.rm = TRUE
      ),
      counts_as_registered_any_subject = any(
        counts_in_administration_registered,
        na.rm = TRUE
      ),
      reason = min(
        if_else(
          counts_in_administration_registered_na_reason != "none",
          counts_in_administration_registered_na_reason,
          NA_character_
        ),
        na.rm = TRUE
      ),
      .by = attempt_id
    ) |>
    mutate(
      counts_as_registered_any_subject_na_reason = if_else(
        is.na(counts_as_registered_any_subject),
        coalesce(reason, "no_organisation_flag"),
        "none"
      )
    ) |>
    select(-reason)
}

# ---- the best sitting ------------------------------------------------------------------------------------

# The order of a student's sittings in one school year: the later one is the greater (winter before spring, fall before spring).
SITTING_ORDER <- c(fall = 1L, winter = 2L, spring = 3L)

# SQL of the position of a record's sitting in the year (0 for a record that names none), for the places that order in SQL.
sitting_rank_sql <- function(order = SITTING_ORDER, column = "administration") {
  str_c(
    "case ",
    str_c(
      "when ",
      column,
      " = '",
      names(order),
      "' then ",
      order,
      collapse = " "
    ),
    " else 0 end"
  )
}

# One row per attempt with `best_sitting`. It is TRUE for one record of a student, school year and assessment.
# That record is chosen in this order:
#   the higher level (a record without a level comes after every record with one, and the OSSLT outcome ranks successful over not yet successful),
#   then the higher dot score (a range counts by its lower end, missing last),
#   then the later sitting.
# Every record without an OEN is its own student (TRUE). `students`: attempt_id, school_year, assessment, student_oen, administration.
# `results`: attempt_id, level_order, osslt_outcome, dot_score. The dot score and the rule are inferred (EQAO gives no rule, and Grade 10's ActiveRecord takes the better outcome).
best_sitting <- function(students, results) {
  rank <- results |>
    summarise(
      outcome_rank = max(
        coalesce(
          level_order,
          case_when(
            osslt_outcome == "successful" ~ 2L,
            osslt_outcome == "not_yet_successful" ~ 1L
          )
        ),
        na.rm = TRUE
      ),
      dot_rank = max(
        sql(
          "try_cast(regexp_extract(dot_score, '^[0-9]+([.][0-9]+)?') as double)"
        ),
        na.rm = TRUE
      ),
      .by = attempt_id
    )
  students |>
    select(attempt_id, school_year, assessment, student_oen, administration) |>
    left_join(rank, by = "attempt_id") |>
    mutate(
      sitting = case_when(
        !!!imap(SITTING_ORDER, \(n, label) {
          rlang::expr(administration == !!label ~ !!n)
        }),
        .default = 0L
      ),
      outcome_rank = coalesce(outcome_rank, -1L),
      dot_rank = coalesce(dot_rank, -1)
    ) |>
    group_by(school_year, assessment, student_oen) |>
    window_order(
      desc(outcome_rank),
      desc(dot_rank),
      desc(sitting),
      attempt_id
    ) |>
    mutate(best_sitting = is.na(student_oen) | row_number() == 1L) |>
    ungroup() |>
    select(attempt_id, best_sitting)
}

# ---- one coding of the IPRC exceptionality in every year ---------------------------------------------------------------------

# The 2021-2022 files give one yes/no column per exceptionality (the spec reads each as `yes`, `no` or empty). From 2022-2023 the files give one coded column. The yes/no columns
# and the label of each. The build folds them into iprc_exceptionality and does not write them.
IPRC_YES_NO <- c(
  iprc_behaviour = "behavioural",
  iprc_autism = "autism_spectrum_disorder",
  iprc_deaf = "deaf_or_hard_of_hearing",
  iprc_language = "language_impairment",
  iprc_speech = "speech_impairment",
  iprc_learning = "learning_disability",
  iprc_gifted = "giftedness",
  iprc_intellectual = "mild_intellectual_disability",
  iprc_developmental = "developmental_disability",
  iprc_physical = "physical_disability",
  iprc_blind = "blind_or_low_vision",
  iprc_multiple = "multiple_exceptionalities"
)

# iprc_exceptionality from the yes column where the column has no value of its own: the one exceptionality with yes. Several yes (none in the real files:
# observed) is multiple_exceptionalities, EQAO's code for several (inferred). Does not drop the yes/no columns. with_iprc_gifted() replaces iprc_gifted.
with_iprc_exceptionality <- function(students) {
  cols <- intersect(names(IPRC_YES_NO), colnames(students))
  if (!length(cols)) {
    return(students)
  }
  is_yes <- map(cols, \(col) {
    rlang::expr(coalesce(!!rlang::sym(col) == "yes", FALSE))
  })
  n_yes <- reduce(map(is_yes, \(x) rlang::expr(if_else(!!x, 1L, 0L))), \(a, b) {
    rlang::expr(!!a + !!b)
  })
  one_yes <- map2(is_yes, IPRC_YES_NO[cols], \(x, label) {
    rlang::expr(!!x ~ !!label)
  })
  students |>
    mutate(
      iprc_exceptionality = coalesce(
        iprc_exceptionality,
        case_when(
          !!n_yes > 1L ~ "multiple_exceptionalities",
          !!!one_yes,
          .default = NA_character_
        )
      )
    )
}

# ---- how the student took the test ---------------------------------------------------------------------------------------------

# A record that names a braille, audio or print version took an alternative version of the test, even where the Alternative_version flag says online.
# (Some records give an audio version without the flag: observed.) A paper test stays paper. Empty (unknown) delivery with a version is alternative_version too.
with_delivery_mode <- function(students) {
  students |>
    mutate(
      delivery_mode = if_else(
        coalesce(braille_version %in% c("contracted", "uncontracted"), FALSE) |
          coalesce(audio_version != "none", FALSE) |
          coalesce(print_version != "none", FALSE),
        if_else(
          coalesce(delivery_mode == "paper", FALSE),
          "paper",
          "alternative_version"
        ),
        delivery_mode
      )
    )
}

# ---- a reason for an empty value only where the value is empty ----------------------------------------------------------

# The rows of the reasons table without those of `column` whose record holds a value in `students` (a column filled after its reason was read).
without_filled_reasons <- function(reasons, students, column) {
  filled <- students |>
    filter(!is.na(.data[[column]])) |>
    transmute(attempt_id, column_name = !!column)
  anti_join(reasons, filled, by = c("attempt_id", "column_name"))
}

# One row per column of `students` where the reasons table gives a reason to a record that holds a value there. Each row says how many records. There are none in a sound build.
reason_contradictions <- function(reasons, students) {
  columns <- reasons |>
    distinct(column_name) |>
    pull(column_name) |>
    intersect(colnames(students))
  map(columns, \(column) {
    records <- reasons |>
      filter(column_name == !!column) |>
      semi_join(
        students |> filter(!is.na(.data[[column]])) |> select(attempt_id),
        by = "attempt_id"
      ) |>
      distinct(attempt_id) |>
      count() |>
      pull(n)
    tibble(column_name = column, records = as.integer(records))
  }) |>
    list_rbind() |>
    filter(records > 0L) |>
    arrange(column_name)
}

# ---- one gifted flag in every year -------------------------------------------------------------------------

# TRUE when the exceptionality is giftedness, FALSE for every other student (also one without an IPRC), so that `iep == "has_iep" & !iprc_gifted` keeps them.
with_iprc_gifted <- function(students) {
  # the 2021-22 yes/no column of giftedness is its own answer: a student with gifted and another yes (folded into multiple_exceptionalities) is still gifted
  own_yes <- if ("iprc_gifted" %in% colnames(students)) {
    rlang::expr(coalesce(iprc_gifted == "yes", FALSE))
  } else {
    FALSE
  }
  students |>
    mutate(
      iprc_gifted = !!own_yes |
        coalesce(iprc_exceptionality == "giftedness", FALSE)
    )
}

# How many records have more than one yes among the 2021-22 yes/no IPRC columns (folded into multiple_exceptionalities, none in the real files checked).
# `cells` has one row per cell with file_name, row_id, tidy_table, role, output_name and value (the labelled cells of the build).
iprc_folded_records <- function(cells) {
  cells |>
    filter(
      tidy_table == "students",
      role == "student",
      output_name %in% !!names(IPRC_YES_NO),
      value == "yes"
    ) |>
    count(file_name, row_id) |>
    filter(n > 1L) |>
    count() |>
    pull(n) |>
    as.integer()
}

# A student with no exceptionality is empty in iprc_exceptionality, with the reason `missing_unknown`, in every year.
# From 2022-23, EQAO's code -1 says it. In 2021-22 there is one yes/no column per exceptionality, all "no". The cell is empty with no code to read, so the build adds the reason (inferred: EQAO has no code for "none").
# `has_iprc` holds the attempt_id of the records whose file has an IPRC column. A reason beside a value goes (a yes beside a -1 of another column).
with_iprc_reason <- function(reasons, students, has_iprc) {
  kept <- reasons |> without_filled_reasons(students, "iprc_exceptionality")
  empty <- students |>
    filter(is.na(iprc_exceptionality)) |>
    select(school_year, attempt_id) |>
    semi_join(has_iprc, by = "attempt_id") |>
    anti_join(
      kept |>
        filter(column_name == "iprc_exceptionality") |>
        distinct(attempt_id),
      by = "attempt_id"
    ) |>
    transmute(
      school_year,
      attempt_id,
      column_name = "iprc_exceptionality",
      reason = "missing_unknown"
    )
  union_all(kept, empty)
}


# ---- the questionnaire answers that are missing -------------------------------------------------------------

# EQAO counts an unanswered item as missing only for a respondent (a student who answered at least one item). The spec labels the unanswered code
# `response_missing` in every year (code 0 from 2022-2023, -9 in 2021-2022). A student who answered nothing has `not_a_respondent` instead, for that code
# and for -9 (`missing_unknown`). `answers`: attempt_id and response_na_reason (`none` for an answer).
with_respondent_reasons <- function(answers) {
  answers |>
    mutate(
      answered = sum(
        if_else(response_na_reason == "none", 1L, 0L),
        na.rm = TRUE
      ),
      .by = attempt_id
    ) |>
    mutate(
      response_na_reason = if_else(
        answered == 0L &
          response_na_reason %in% c("response_missing", "missing_unknown"),
        "not_a_respondent",
        response_na_reason
      )
    ) |>
    select(-answered)
}
