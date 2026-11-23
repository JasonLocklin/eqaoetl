# The analysis tables hold the figures of published_cells that most questions need, one table per kind of figure.
# The organisation level is a column (`org_level`), and student groups are in the `_by_group` table.
# The matching figures of the organisations above a row sit beside it (`board_`, `province_`, `all_students_` columns).
# Each table is one query over published_cells. This file builds the queries.
#
# Needs str_glue() and the helpers of catalog.R (sql_text). {published_cells} stands for the table in every query, as in DERIVED_TABLES.

# What tells an organisation, year and assessment apart, and what is said of the row. A key column that does not apply is `none`, never NA.
SPINE <- c(
  "school_year",
  "release",
  "org_level",
  "board_mident",
  "board_name",
  "school_mident",
  "school_name",
  "assessment",
  "eligibility",
  "administration",
  "language"
)
SPINE_STATUS <- c("record_status", "is_provisional")
# What identifies the organisation, year, assessment and administration of a row. The names and status are said of it and are not part of joins.
ORG_KEY <- c(
  "school_year",
  "release",
  "org_level",
  "board_mident",
  "school_mident",
  "assessment",
  "eligibility",
  "administration",
  "language"
)

# The columns a comparison row must agree on: the table's key without the organisation. Never record_status or is_provisional (funding_type is not in the analysis tables, published_cells has it).
MATCH <- c(
  "school_year",
  "release",
  "assessment",
  "eligibility",
  "administration",
  "language",
  "subject"
)

# Student groups: the type of each, so that the groups of one type are told apart from those of another (they overlap across types).
GROUP_TYPES <- c(
  male = "gender",
  female = "gender",
  english_language_learner = "language_learner",
  special_education_needs = "special_education_needs",
  french_immersion = "french_immersion",
  accommodated_iep_only = "accommodations",
  accommodated_iep_and_iprc = "accommodations",
  academic_course = "course_type",
  applied_course = "course_type",
  locally_developed_course = "course_type",
  esl_eld_course = "course_type",
  other_course = "course_type"
)

group_type_sql <- function(column = "subgroup") {
  str_c(
    "case ",
    column,
    " ",
    str_c(
      "when ",
      sql_text(names(GROUP_TYPES)),
      " then ",
      sql_text(GROUP_TYPES),
      collapse = " "
    ),
    " end"
  )
}

# The year's own achievement cells with the columns of the spine filled (`none` where an organisation column does not apply).
# The subject of Grade 9 and Grade 10 is spelled out. Grade 9 has one subject, mathematics. Grade 10 has one test, the literacy test (EQAO publishes subject none for them).
achievement_cells_sql <- function() {
  str_c(
    "select school_year, release, org_level, coalesce(board_mident, 'none') as board_mident, coalesce(board_name, 'none') as board_name, ",
    "coalesce(school_mident, 'none') as school_mident, coalesce(school_name, 'none') as school_name, ",
    "assessment, eligibility, administration, language, record_status, is_provisional, ",
    "case assessment when 'G9' then 'mathematics' when 'G10' then 'literacy' else subject end as subject, ",
    "subgroup, indicator, category, category_order, is_rollup, count, count_na_reason, percent, percent_na_reason ",
    "from {published_cells} where reporting_window = 'current' and product = 'achievement'"
  )
}

# A column of the final select for each value of an atom: `atom_values("fully_participating", c("count", "percent"))`.
pivot_columns <- function(atom, values, as = atom) {
  str_c(
    map_chr(values, \(v) {
      name <- if (v == "count") {
        str_c(as, "_count")
      } else if (v == "percent") {
        str_c(as, "_percent")
      } else {
        v
      }
      str_glue(
        "max({v}) filter (where atom = {sql_text(atom)}) as {name}, ",
        "coalesce(max({v}_na_reason) filter (where atom = {sql_text(atom)}), 'not_in_source') as {name}_na_reason"
      )
    }),
    collapse = ", "
  )
}

# The atom each cell is (or none): the three figures of a row of `results`. Registered students are published by subject (Grades 3 and 6), as
# `students` (Grade 9) or as `eligible` (Grade 10). The number of fully participating students of a group is `fully_participating` (Grades 9 and 10) or the
# students with an achievement level (Grades 3 and 6). Met the standard is level 3 or 4, or successful.
RESULT_ATOM_SQL <- str_c(
  "case ",
  "when subgroup = 'all' and indicator = 'students' and category in ('all', 'none') and (assessment = 'G9' or (assessment in ('G3', 'G6') and subject <> 'none')) then 'registered' ",
  "when subgroup = 'all' and indicator = 'eligible' then 'registered' ",
  "when indicator = 'fully_participating' and category = 'none' then 'fully_participating' ",
  "when indicator = 'overall_achievement' and category = 'with_achievement_level' and subgroup <> 'all' and assessment in ('G3', 'G6') then 'fully_participating' ",
  "when (indicator = 'overall_achievement' and category = 'level_3_or_4') or indicator = 'successful' then 'met_standard' ",
  "end"
)

# `results` and `results_by_group`: one row per organisation, year, assessment, eligibility, administration, language and subject (and student group).
results_figures_sql <- function() {
  str_c(
    "figures as (select ",
    str_c(c(SPINE, SPINE_STATUS), collapse = ", "),
    ", subject, subgroup, ",
    "case when subgroup = 'all' then 'none' else ",
    group_type_sql(),
    " end as group_type, ",
    "count, count_na_reason, percent, percent_na_reason, ",
    RESULT_ATOM_SQL,
    " as atom from cells)"
  )
}

results_pivot_sql <- function() {
  str_c(
    "pivoted as (select ",
    str_c(SPINE, collapse = ", "),
    ", any_value(record_status) as record_status, max(is_provisional) as is_provisional, subject, subgroup, any_value(group_type) as group_type, ",
    pivot_columns("registered", c("count", "percent")),
    ", ",
    pivot_columns("fully_participating", c("count", "percent")),
    ", ",
    pivot_columns("met_standard", c("count", "percent")),
    " from figures where atom is not null group by ",
    str_c(SPINE, collapse = ", "),
    ", subject, subgroup)"
  )
}

# The columns of one comparison. Beside the row, they hold the value of the same figure at the board and at the province (and, for a group, at everyone).
# When the value is not there, they hold the reason. There are three reasons.
#   The matched row's own reason.
#   not_in_source, when no row matches.
#   not_applicable, when the comparison does not apply to the level of the row (a board has no board above it).
comparison_columns <- function(values, prefix, applies) {
  str_c(
    map_chr(values, \(v) {
      str_glue(
        "case when {applies} then {prefix}.{v} end as {name}_{v}, case when {applies} then coalesce({prefix}.{v}_na_reason, 'not_in_source') else 'not_applicable' end as {name}_{v}_na_reason",
        name = c(b = "board", p = "province", a = "all_students")[[prefix]]
      )
    }),
    collapse = ", "
  )
}

# The join to the rows of `table` one organisation level above: same match columns, and for a school its own board. `extra`: more columns the rows must agree on.
level_join <- function(table, alias, level, match, extra = character()) {
  on <- str_c(
    alias,
    ".",
    unique(c(match, extra)),
    " = r.",
    unique(c(match, extra)),
    collapse = " and "
  )
  # equalities only, so that the engine hashes the join. The rows a level does not apply to are masked in the select (comparison_columns)
  str_c(
    "left join ",
    table,
    " ",
    alias,
    " on ",
    alias,
    ".org_level = ",
    sql_text(level),
    if (level == "board") {
      str_c(" and ", alias, ".board_mident = r.board_mident")
    },
    " and ",
    on
  )
}

# The select of a table with its comparison columns. `base` is the CTE of the table's rows, `cols` holds the columns of the table itself, and `values` holds the figures
# to copy. For a group table, `all` names the CTE of the rows of everyone (`all_students_`), joined on the same organisation.
with_comparisons <- function(
  base,
  cols,
  values,
  match = MATCH,
  extra = character(),
  all = NULL
) {
  all_join <- if (!is.null(all)) {
    str_c(
      "left join ",
      all,
      " a on a.org_level = r.org_level and a.board_mident = r.board_mident and a.school_mident = r.school_mident and ",
      str_c("a.", unique(match), " = r.", unique(match), collapse = " and ")
    )
  }
  str_c(
    "select ",
    cols,
    ", ",
    if (!is.null(all)) str_c(comparison_columns(values, "a", "true"), ", "),
    comparison_columns(values, "b", "r.org_level = 'school'"),
    ", ",
    comparison_columns(values, "p", "r.org_level in ('school', 'board')"),
    " from ",
    base,
    " r ",
    all_join,
    " ",
    level_join(base, "b", "board", match, extra),
    " ",
    level_join(base, "p", "province", match, extra)
  )
}

RESULT_COLUMNS <- c(
  "registered_count",
  "registered_count_na_reason",
  "registered_percent",
  "registered_percent_na_reason",
  "fully_participating_count",
  "fully_participating_count_na_reason",
  "fully_participating_percent",
  "fully_participating_percent_na_reason",
  "met_standard_count",
  "met_standard_count_na_reason",
  "met_standard_percent",
  "met_standard_percent_na_reason"
)
GROUP_RESULT_COLUMNS <- c(
  "fully_participating_count",
  "fully_participating_count_na_reason",
  "met_standard_count",
  "met_standard_count_na_reason",
  "met_standard_percent",
  "met_standard_percent_na_reason"
)

results_sql <- function(by_group = FALSE) {
  table_cols <- function(...) str_c("r.", c(...), collapse = ", ")
  if (!by_group) {
    str_c(
      "with cells as (",
      achievement_cells_sql(),
      "), ",
      results_figures_sql(),
      ", ",
      results_pivot_sql(),
      ", plain as materialized (select * exclude (subgroup, group_type) from pivoted where subgroup = 'all') ",
      with_comparisons(
        "plain",
        table_cols(SPINE, SPINE_STATUS, "subject", RESULT_COLUMNS),
        c("met_standard_percent", "fully_participating_percent")
      )
    )
  } else {
    str_c(
      "with cells as (",
      achievement_cells_sql(),
      "), ",
      results_figures_sql(),
      ", ",
      results_pivot_sql(),
      ", plain as materialized (select * exclude (subgroup, group_type) from pivoted where subgroup = 'all'), ",
      "grouped as materialized (select * from pivoted where subgroup <> 'all') ",
      with_comparisons(
        "grouped",
        table_cols(
          SPINE,
          SPINE_STATUS,
          "subject",
          "group_type",
          "subgroup",
          GROUP_RESULT_COLUMNS
        ),
        "met_standard_percent",
        extra = "subgroup",
        all = "plain"
      )
    )
  }
}

# `levels` and `levels_by_group`: one row per organisation, ..., subject, (student group) and outcome. The outcome is the level reached (Grades 3, 6 and 9) or
# successful / not_yet_successful (Grade 10). The totals of other rows (level 3 or 4, below level 3, with an achievement level) are not outcomes. Beside each row
# the number of students it is of (`fully_participating_count`, the same on every row of the group).
LEVEL_COLUMNS <- c(
  "outcome",
  "outcome_order",
  "count",
  "count_na_reason",
  "percent",
  "percent_na_reason",
  "fully_participating_count",
  "fully_participating_count_na_reason"
)

levels_rows_sql <- function() {
  str_c(
    "outcomes as (select ",
    str_c(c(SPINE, SPINE_STATUS), collapse = ", "),
    ", subject, subgroup, case when subgroup = 'all' then 'none' else ",
    group_type_sql(),
    " end as group_type, ",
    "case when indicator = 'overall_achievement' then category else indicator end as outcome, ",
    "case when indicator = 'overall_achievement' then category_order end as outcome_order, ",
    "count, count_na_reason, percent, percent_na_reason from cells ",
    "where (indicator = 'overall_achievement' and is_rollup = 0) or indicator in ('successful', 'not_yet_successful')), ",
    "bases as (select ",
    str_c(ORG_KEY, collapse = ", "),
    ", subject, subgroup, count as fully_participating_count, count_na_reason as fully_participating_count_na_reason from figures where atom = 'fully_participating'), ",
    "outcome_rows as (select o.*, b.fully_participating_count, coalesce(b.fully_participating_count_na_reason, 'not_in_source') as fully_participating_count_na_reason ",
    "from outcomes o left join bases b on ",
    str_c(
      "b.",
      c(ORG_KEY, "subject", "subgroup"),
      " = o.",
      c(ORG_KEY, "subject", "subgroup"),
      collapse = " and "
    ),
    ")"
  )
}

levels_sql <- function(by_group = FALSE) {
  table_cols <- function(...) str_c("r.", c(...), collapse = ", ")
  head <- str_c(
    "with cells as (",
    achievement_cells_sql(),
    "), ",
    results_figures_sql(),
    ", ",
    levels_rows_sql(),
    ", plain as materialized (select * exclude (subgroup, group_type) from outcome_rows where subgroup = 'all'), grouped as materialized (select * from outcome_rows where subgroup <> 'all') "
  )
  if (!by_group) {
    str_c(
      head,
      with_comparisons(
        "plain",
        table_cols(SPINE, SPINE_STATUS, "subject", LEVEL_COLUMNS),
        "percent",
        match = c(MATCH, "outcome")
      )
    )
  } else {
    str_c(
      head,
      with_comparisons(
        "grouped",
        table_cols(
          SPINE,
          SPINE_STATUS,
          "subject",
          "group_type",
          "subgroup",
          LEVEL_COLUMNS
        ),
        "percent",
        match = c(MATCH, "outcome"),
        extra = "subgroup",
        all = "plain"
      )
    )
  }
}

# ---- participation ----------------------------------------------------------------------------------------------------------------------------------

# The with-clause every table made from the achievement files starts with.
achievement_with_sql <- function() {
  str_c(
    "with cells as (",
    achievement_cells_sql(),
    "), ",
    results_figures_sql(),
    ", ",
    results_pivot_sql()
  )
}

STATUSES <- c(
  "fully_participating",
  "exempted",
  "exempt",
  "absent",
  "no_data",
  "deferred",
  "osslc",
  "insufficient_evidence"
)

# `participation`: one row per organisation, ..., subject and status. The statuses are rows (a status is not a column to forget when adding). The registered students
# the percent is of, and the share that met the standard (a context column), are beside each row.
participation_sql <- function() {
  str_c(
    achievement_with_sql(),
    ", statuses as (select ",
    str_c(c(SPINE, SPINE_STATUS), collapse = ", "),
    ", subject, case indicator when 'exempted' then 'exempt' else indicator end as status, count, count_na_reason, percent, percent_na_reason ",
    "from cells where subgroup = 'all' and category = 'none' and indicator in (",
    str_c(sql_text(STATUSES), collapse = ", "),
    ")), ",
    "rows as materialized (select s.*, p.registered_count, coalesce(p.registered_count_na_reason, 'not_in_source') as registered_count_na_reason, ",
    "p.met_standard_percent, coalesce(p.met_standard_percent_na_reason, 'not_in_source') as met_standard_percent_na_reason ",
    "from statuses s left join pivoted p on p.subgroup = 'all' and ",
    str_c(
      "p.",
      c(ORG_KEY, "subject"),
      " = s.",
      c(ORG_KEY, "subject"),
      collapse = " and "
    ),
    ") ",
    with_comparisons(
      "rows",
      str_c(
        "r.",
        c(
          SPINE,
          SPINE_STATUS,
          "subject",
          "status",
          "count",
          "count_na_reason",
          "percent",
          "percent_na_reason",
          "registered_count",
          "registered_count_na_reason",
          "met_standard_percent",
          "met_standard_percent_na_reason"
        ),
        collapse = ", "
      ),
      "percent",
      match = c(MATCH, "status")
    )
  )
}

# ---- assessments ------------------------------------------------------------------------------------------------------------------------------------

ASSESSMENT_ATOM_SQL <- str_c(
  "case ",
  "when indicator = 'students' and category = 'all' then 'students_registered' ",
  "when indicator in ('exempted', 'exempt') and category = 'all' then 'exempt_all_subjects' ",
  "when indicator = 'fully_participating' and category = 'all' then 'fully_participating_any_subject' ",
  "when indicator = 'eligible' then 'eligible' ",
  "when indicator = 'schools' then 'schools' ",
  "end"
)

ASSESSMENT_NA_REASONS <- c(
  "students_registered_count_na_reason",
  "students_registered_percent_na_reason",
  "exempt_all_subjects_count_na_reason",
  "exempt_all_subjects_percent_na_reason",
  "fully_participating_any_subject_count_na_reason",
  "fully_participating_any_subject_percent_na_reason",
  "eligible_count_na_reason",
  "schools_count_na_reason"
)

# `assessments`: the figures of a whole assessment of an organisation. They are not totals of the subject rows, because a student in the fully participating
# count of any subject need not be fully participating in all. There is one row per organisation, year, assessment, eligibility, administration and language.
assessments_sql <- function() {
  str_c(
    "with cells as (",
    achievement_cells_sql(),
    "), ",
    "atoms as (select ",
    str_c(c(SPINE, SPINE_STATUS), collapse = ", "),
    ", count, count_na_reason, percent, percent_na_reason, ",
    ASSESSMENT_ATOM_SQL,
    " as atom from cells where subgroup = 'all'), ",
    "rows as (select ",
    str_c(SPINE, collapse = ", "),
    ", any_value(record_status) as record_status, max(is_provisional) as is_provisional, ",
    pivot_columns("students_registered", c("count", "percent")),
    ", ",
    pivot_columns("exempt_all_subjects", c("count", "percent")),
    ", ",
    pivot_columns("fully_participating_any_subject", c("count", "percent")),
    ", ",
    pivot_columns("eligible", "count"),
    ", ",
    pivot_columns("schools", "count"),
    " from atoms where atom is not null group by ",
    str_c(SPINE, collapse = ", "),
    "), ",
    "respondents as (select ",
    str_c(SPINE, collapse = ", "),
    ", record_status, is_provisional, count as questionnaire_respondents_count, count_na_reason as questionnaire_respondents_count_na_reason ",
    "from {published_cells} where product = 'student_questionnaire' and reporting_window = 'current' and indicator = 'respondents' and subgroup = 'all'), ",
    "joined as (select r.*, q.questionnaire_respondents_count, coalesce(q.questionnaire_respondents_count_na_reason, 'not_in_source') as questionnaire_respondents_count_na_reason ",
    "from rows r left join respondents q on ",
    str_c("q.", ORG_KEY, " = r.", ORG_KEY, collapse = " and "),
    "), ",
    # an organisation with a questionnaire file and no achievement figure keeps its respondents: a row of its own, the other figures not in the source
    "alone as (select * from respondents q where not exists (select 1 from rows r where ",
    str_c("q.", ORG_KEY, " = r.", ORG_KEY, collapse = " and "),
    ")) ",
    "select * replace (",
    str_c(
      "coalesce(",
      ASSESSMENT_NA_REASONS,
      ", 'not_in_source') as ",
      ASSESSMENT_NA_REASONS,
      collapse = ", "
    ),
    ") ",
    "from (select * from joined union all by name select * from alone)"
  )
}

# ---- profile ----------------------------------------------------------------------------------------------------------------------------------------

PROFILE_EXCLUDED <- c(
  STATUSES,
  "students",
  "eligible",
  "schools",
  "overall_achievement",
  "successful",
  "not_yet_successful"
)

# `profile`: who the students are. One row per organisation, ..., subject, characteristic and value. A program (English language learner, special education needs,
# French Immersion, ...) is a characteristic with the value `yes`. `base_count` is the fully participating students (of the subject, or of any). The published percent is of the group EQAO's definition names, so it is not recomputed from count / base_count.
profile_sql <- function() {
  str_c(
    "with cells as (",
    achievement_cells_sql(),
    "), ",
    "bases as (select ",
    str_c(ORG_KEY, collapse = ", "),
    ", subject, category, count as base_count, count_na_reason as base_count_na_reason from cells ",
    "where subgroup = 'all' and indicator = 'fully_participating'), ",
    "rows as materialized (select ",
    str_c("c.", c(SPINE, SPINE_STATUS), collapse = ", "),
    ", c.subject, c.indicator as characteristic, ",
    "case when c.category <> 'none' then c.category when c.indicator = 'first_language' then 'english_or_french' else 'yes' end as value, c.count, c.count_na_reason, c.percent, c.percent_na_reason, ",
    "coalesce(s.base_count, a.base_count) as base_count, coalesce(coalesce(s.base_count_na_reason, a.base_count_na_reason), 'not_in_source') as base_count_na_reason ",
    "from cells c ",
    "left join bases s on s.category = 'none' and s.subject = c.subject and ",
    str_c("s.", ORG_KEY, " = c.", ORG_KEY, collapse = " and "),
    " ",
    "left join bases a on a.category = 'all' and a.subject = 'none' and c.subject = 'none' and ",
    str_c("a.", ORG_KEY, " = c.", ORG_KEY, collapse = " and "),
    " ",
    "where c.subgroup = 'all' and c.indicator not in (",
    str_c(sql_text(PROFILE_EXCLUDED), collapse = ", "),
    ")) ",
    with_comparisons(
      "rows",
      str_c(
        "r.",
        c(
          SPINE,
          SPINE_STATUS,
          "subject",
          "characteristic",
          "value",
          "count",
          "count_na_reason",
          "percent",
          "percent_na_reason",
          "base_count",
          "base_count_na_reason"
        ),
        collapse = ", "
      ),
      "percent",
      match = c(MATCH, "characteristic", "value")
    )
  )
}

# ---- questionnaires ---------------------------------------------------------------------------------------------------------------------------------

# The questionnaire cells with the columns of the spine filled. `respondent` says who answered.
questionnaire_cells_sql <- function() {
  str_c(
    "select school_year, release, org_level, coalesce(board_mident, 'none') as board_mident, coalesce(board_name, 'none') as board_name, ",
    "coalesce(school_mident, 'none') as school_mident, coalesce(school_name, 'none') as school_name, ",
    "assessment, eligibility, administration, language, record_status, is_provisional, ",
    "case when product = 'student_questionnaire' then 'student' when assessment = 'TQ' then 'teacher' else 'principal' end as respondent, ",
    "subject, case when assessment = 'TQ' then grade else 'none' end as grade_taught, school_level, ",
    "indicator as question, category as response, subgroup, count, count_na_reason, percent, percent_na_reason ",
    "from {published_cells} where reporting_window = 'current' and product in ('student_questionnaire', 'questionnaire') and category <> 'none' ",
    "and indicator not in ('fully_participating', 'overall_achievement') and indicator not like 'respondents%'"
  )
}

QUESTION_KEY <- c(
  "respondent",
  "subject",
  "grade_taught",
  "school_level",
  "question"
)

# `questionnaire` and `questionnaire_by_group`: one row per organisation, ..., respondent, question and response (and respondent gender). `respondents_count` is the
# number of respondents to the question: the sum of its responses, response_missing included (empty if any of them is withheld).
questionnaire_sql <- function(by_group = FALSE) {
  window <- str_c(
    "(partition by ",
    str_c(c(SPINE, "subgroup", QUESTION_KEY), collapse = ", "),
    ")"
  )
  columns <- c(
    SPINE,
    SPINE_STATUS,
    QUESTION_KEY,
    if (by_group) c("group_type", "subgroup"),
    "response",
    "count",
    "count_na_reason",
    "percent",
    "percent_na_reason",
    "respondents_count",
    "respondents_count_na_reason"
  )
  str_c(
    "with cells as (",
    questionnaire_cells_sql(),
    "), ",
    "rows as materialized (select *, case when count(*) over ",
    window,
    " = count(count) over ",
    window,
    " then sum(count) over ",
    window,
    " end as respondents_count, ",
    "coalesce(max(case when count_na_reason <> 'none' then count_na_reason end) over ",
    window,
    ", 'none') as respondents_count_na_reason from cells), ",
    "plain as materialized (select * exclude (subgroup) from rows where subgroup = 'all'), ",
    "grouped as materialized (select *, 'gender' as group_type from rows where subgroup <> 'all') ",
    with_comparisons(
      if (by_group) "grouped" else "plain",
      str_c("r.", columns, collapse = ", "),
      "percent",
      match = c(MATCH, QUESTION_KEY, "response"),
      extra = if (by_group) "subgroup" else character(),
      all = if (by_group) "plain"
    )
  )
}

# ---- strands and skills -----------------------------------------------------------------------------------------------------------------------------

# The strands EQAO reports a percent correct for: the content strands of mathematics and the three categories of the achievement chart.
CONTENT_STRANDS <- c(
  "number",
  "algebra",
  "data",
  "spatial",
  "financial",
  "geometry"
)
CATEGORY_STRANDS <- c("ku", "ap", "th")
STAT_COLUMNS <- c(
  "avg_pct_correct",
  "median_pct_correct",
  "min_pct_correct",
  "max_pct_correct",
  "middle50_pct_correct"
)

# The strand cells with the group they are for: everyone, a student group (subgroup), or the students at one achievement level (the level is the group).
strand_cells_sql <- function() {
  str_c(
    "select school_year, release, org_level, coalesce(board_mident, 'none') as board_mident, coalesce(board_name, 'none') as board_name, ",
    "coalesce(school_mident, 'none') as school_mident, coalesce(school_name, 'none') as school_name, ",
    "assessment, eligibility, administration, language, record_status, is_provisional, 'mathematics' as subject, indicator, ",
    "case when category <> 'none' then 'achievement_level' when subgroup = 'all' then 'none' else ",
    group_type_sql(),
    " end as group_type, ",
    "case when category <> 'none' then category else subgroup end as subgroup, count, count_na_reason, ",
    str_c(
      str_c(STAT_COLUMNS, ", ", STAT_COLUMNS, "_na_reason"),
      collapse = ", "
    ),
    " from {published_cells} where product = 'strands_skills' and reporting_window = 'current'"
  )
}

# `strands` and `strands_by_group`: one row per organisation, ..., strand and (student group). The statistics are variables of one observation, the students
# of the group. `fully_participating_count` is how many there are. For everyone, the share that met the standard is beside the row as context.
strands_sql <- function(by_group = FALSE) {
  strand_kind <- str_c(
    "case when indicator in (",
    str_c(sql_text(CATEGORY_STRANDS), collapse = ", "),
    ") then 'achievement_category' else 'content_strand' end"
  )
  columns <- c(
    SPINE,
    SPINE_STATUS,
    "subject",
    "strand",
    "strand_kind",
    if (by_group) c("group_type", "subgroup"),
    str_c(
      rep(STAT_COLUMNS, each = 2),
      rep(c("", "_na_reason"), times = length(STAT_COLUMNS))
    ),
    "fully_participating_count",
    "fully_participating_count_na_reason",
    if (!by_group) c("met_standard_percent", "met_standard_percent_na_reason")
  )
  str_c(
    "with cells as (",
    achievement_cells_sql(),
    "), ",
    results_figures_sql(),
    ", ",
    results_pivot_sql(),
    ", ",
    "strand_cells as materialized (",
    strand_cells_sql(),
    "), ",
    "bases as (select ",
    str_c(ORG_KEY, collapse = ", "),
    ", group_type, subgroup, count as fully_participating_count, count_na_reason as fully_participating_count_na_reason ",
    "from strand_cells where indicator in ('fully_participating', 'fully_participating_math')), ",
    "rows as materialized (select ",
    str_c("c.", c(SPINE, SPINE_STATUS), collapse = ", "),
    ", c.subject, ",
    "c.indicator as strand, ",
    str_replace_all(strand_kind, "indicator", "c.indicator"),
    " as strand_kind, c.group_type, ",
    "c.subgroup, ",
    str_c(
      "c.",
      rep(STAT_COLUMNS, each = 2),
      rep(c("", "_na_reason"), times = length(STAT_COLUMNS)),
      collapse = ", "
    ),
    ", ",
    "b.fully_participating_count, coalesce(b.fully_participating_count_na_reason, 'not_in_source') as fully_participating_count_na_reason, ",
    "p.met_standard_percent, coalesce(p.met_standard_percent_na_reason, 'not_in_source') as met_standard_percent_na_reason ",
    "from strand_cells c ",
    "left join bases b on b.group_type = c.group_type and b.subgroup = c.subgroup and ",
    str_c("b.", ORG_KEY, " = c.", ORG_KEY, collapse = " and "),
    " ",
    "left join pivoted p on p.subgroup = 'all' and p.subject = c.subject and ",
    str_c("p.", ORG_KEY, " = c.", ORG_KEY, collapse = " and "),
    " ",
    "where c.indicator in (",
    str_c(sql_text(c(CONTENT_STRANDS, CATEGORY_STRANDS)), collapse = ", "),
    ")), ",
    "plain as materialized (select * exclude (group_type, subgroup) from rows where group_type = 'none'), ",
    "grouped as materialized (select * from rows where group_type <> 'none') ",
    with_comparisons(
      if (by_group) "grouped" else "plain",
      str_c("r.", columns, collapse = ", "),
      "avg_pct_correct",
      match = c(MATCH, "strand"),
      extra = if (by_group) c("group_type", "subgroup"),
      all = if (by_group) "plain"
    )
  )
}

# ---- cohorts ----------------------------------------------------------------------------------------------------------------------------------------

LEVEL_LABELS <- c("below_level_1", "level_1", "level_2", "level_3", "level_4")

# The cohort cells: the students of a grade who were also tested in an earlier grade.
# The pairs are Grade 6 from Grade 3, Grade 9 from Grade 6, and Grade 10 from Grade 6. `assessment` is the later grade. `cohort` names the pair.
cohort_cells_sql <- function() {
  str_c(
    "select school_year, release, org_level, coalesce(board_mident, 'none') as board_mident, coalesce(board_name, 'none') as board_name, ",
    "coalesce(school_mident, 'none') as school_mident, coalesce(school_name, 'none') as school_name, ",
    "assessment, eligibility, administration, language, record_status, is_provisional, ",
    "case assessment when 'G6' then 'G3_G6' when 'G9' then 'G6_G9' when 'G10' then 'G6_G10' end as cohort, subject, indicator, ",
    "category, from_category, count, count_na_reason, percent, percent_na_reason ",
    "from {published_cells} where product = 'cohort' and reporting_window = 'current'"
  )
}

COHORT_KEY <- c("cohort", "subject")

# `cohorts`: how many students make up the cohort of an organisation and how many of them are matched with a fully participating record of the earlier grade.
cohorts_sql <- function() {
  columns <- c(
    SPINE,
    SPINE_STATUS,
    COHORT_KEY,
    "cohort_students_count",
    "cohort_students_count_na_reason",
    "cohort_fully_participating_count",
    "cohort_fully_participating_count_na_reason",
    "cohort_fully_participating_any_subject_count",
    "cohort_fully_participating_any_subject_count_na_reason",
    "cohort_matched_count",
    "cohort_matched_count_na_reason",
    "cohort_matched_percent",
    "cohort_matched_percent_na_reason",
    "cohort_eligible_count",
    "cohort_eligible_count_na_reason"
  )
  str_c(
    "with cells as (",
    cohort_cells_sql(),
    "), ",
    "atoms as (select *, case indicator when 'cohort_students' then 'cohort_students' when 'cohort_fully_participating' then 'cohort_fully_participating' ",
    "when 'cohort_fully_participating_any_subject' then 'cohort_fully_participating_any_subject' when 'cohort_matched_fully_participating' then 'cohort_matched' ",
    "when 'cohort_eligible' then 'cohort_eligible' end as atom from cells), ",
    "rows as materialized (select ",
    str_c(SPINE, collapse = ", "),
    ", any_value(record_status) as record_status, max(is_provisional) as is_provisional, cohort, subject, ",
    pivot_columns("cohort_students", "count"),
    ", ",
    pivot_columns("cohort_fully_participating", "count"),
    ", ",
    pivot_columns("cohort_fully_participating_any_subject", "count"),
    ", ",
    pivot_columns("cohort_matched", c("count", "percent")),
    ", ",
    pivot_columns("cohort_eligible", "count"),
    " from atoms where atom is not null group by ",
    str_c(SPINE, collapse = ", "),
    ", cohort, subject) ",
    with_comparisons(
      "rows",
      str_c("r.", columns, collapse = ", "),
      "cohort_matched_percent",
      match = c(MATCH, "cohort")
    )
  )
}

# `cohort_results`: the cohort split by whether its students met the standard in the earlier grade (the 2 by 2 of EQAO's L34 and B34 columns).
# For each part, it also gives how many met the standard in the later grade (Grade 10: were successful on the OSSLT).
cohort_results_sql <- function() {
  columns <- c(
    SPINE,
    SPINE_STATUS,
    COHORT_KEY,
    "prior_standard",
    "from_count",
    "from_count_na_reason",
    "met_standard_count",
    "met_standard_count_na_reason",
    "met_standard_percent",
    "met_standard_percent_na_reason"
  )
  str_c(
    "with cells as (",
    cohort_cells_sql(),
    "), ",
    "pairs as (select ",
    str_c(c(SPINE, SPINE_STATUS), collapse = ", "),
    ", cohort, subject, ",
    "case when indicator in ('g3_to_g6_transition', 'g6_to_g9_transition') then from_category else category end as prior, ",
    "case when indicator in ('g3_to_g6_transition', 'g6_to_g9_transition') then category when indicator = 'g6_level_g10_successful' then 'level_3_or_4' else 'below_level_3' end as later, ",
    "count, count_na_reason, percent, percent_na_reason ",
    "from cells where category in ('level_3_or_4', 'below_level_3') and (",
    "(indicator in ('g3_to_g6_transition', 'g6_to_g9_transition') and from_category in ('level_3_or_4', 'below_level_3')) ",
    "or indicator in ('g6_level_g10_successful', 'g6_level_g10_not_yet_successful'))), ",
    "rows as materialized (select ",
    str_c(SPINE, collapse = ", "),
    ", any_value(record_status) as record_status, max(is_provisional) as is_provisional, cohort, subject, ",
    "case prior when 'level_3_or_4' then 'met' else 'not_met' end as prior_standard, ",
    "case when count(*) = count(count) then sum(count) end as from_count, ",
    "coalesce(max(case when count_na_reason <> 'none' then count_na_reason end), 'none') as from_count_na_reason, ",
    "max(count) filter (where later = 'level_3_or_4') as met_standard_count, coalesce(max(count_na_reason) filter (where later = 'level_3_or_4'), 'not_in_source') as met_standard_count_na_reason, ",
    "max(percent) filter (where later = 'level_3_or_4') as met_standard_percent, coalesce(max(percent_na_reason) filter (where later = 'level_3_or_4'), 'not_in_source') as met_standard_percent_na_reason ",
    "from pairs group by ",
    str_c(SPINE, collapse = ", "),
    ", cohort, subject, prior) ",
    with_comparisons(
      "rows",
      str_c("r.", columns, collapse = ", "),
      "met_standard_percent",
      match = c(MATCH, "cohort", "prior_standard")
    )
  )
}

# `cohort_transitions`: the 5 by 5 of the level in the earlier grade and the level in the later grade.
# For Grade 10, it is the Grade 6 level and successful or not yet.
cohort_transitions_sql <- function() {
  columns <- c(
    SPINE,
    SPINE_STATUS,
    COHORT_KEY,
    "from_outcome",
    "to_outcome",
    "count",
    "count_na_reason",
    "percent",
    "percent_na_reason",
    "from_count",
    "from_count_na_reason"
  )
  levels <- str_c(sql_text(LEVEL_LABELS), collapse = ", ")
  str_c(
    "with cells as (",
    cohort_cells_sql(),
    "), ",
    "moves as (select *, case when indicator in ('g3_to_g6_transition', 'g6_to_g9_transition') then from_category else category end as from_outcome, ",
    "case indicator when 'g6_level_g10_successful' then 'successful' when 'g6_level_g10_not_yet_successful' then 'not_yet_successful' else category end as to_outcome ",
    "from cells where (indicator in ('g3_to_g6_transition', 'g6_to_g9_transition') and category in (",
    levels,
    ") and from_category in (",
    levels,
    ")) ",
    "or (indicator in ('g6_level_g10_successful', 'g6_level_g10_not_yet_successful') and category in (",
    levels,
    "))), ",
    "bases as (select ",
    str_c(ORG_KEY, collapse = ", "),
    ", cohort, subject, category as from_outcome, count as from_count, count_na_reason as from_count_na_reason ",
    "from cells where indicator in ('g3_matched_achievement', 'g6_matched_achievement')), ",
    "rows as materialized (select m.*, b.from_count, coalesce(b.from_count_na_reason, 'not_in_source') as from_count_na_reason from moves m left join bases b on ",
    str_c(
      "b.",
      c(ORG_KEY, "cohort", "subject", "from_outcome"),
      " = m.",
      c(ORG_KEY, "cohort", "subject", "from_outcome"),
      collapse = " and "
    ),
    ") ",
    with_comparisons(
      "rows",
      str_c("r.", columns, collapse = ", "),
      "percent",
      match = c(MATCH, "cohort", "from_outcome", "to_outcome")
    )
  )
}

# ---- the tables ---------------------------------------------------------------------------------------------------------------------------------------

ANALYSIS_TABLES <- list(
  results = results_sql(FALSE),
  results_by_group = results_sql(TRUE),
  levels = levels_sql(FALSE),
  levels_by_group = levels_sql(TRUE),
  participation = participation_sql(),
  assessments = assessments_sql(),
  profile = profile_sql(),
  questionnaire = questionnaire_sql(FALSE),
  questionnaire_by_group = questionnaire_sql(TRUE),
  strands = strands_sql(FALSE),
  strands_by_group = strands_sql(TRUE),
  cohorts = cohorts_sql(),
  cohort_results = cohort_results_sql(),
  cohort_transitions = cohort_transitions_sql()
) |>
  map(\(sql) list(needs = "published_cells", sql = sql))

DERIVED_TABLES <- c(DERIVED_TABLES, ANALYSIS_TABLES)
