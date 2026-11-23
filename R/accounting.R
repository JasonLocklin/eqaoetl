# Where every published number goes (the "do not lose data" rule). Each number of published_cells (the current window) has one HOME in an analysis table:
# a column that holds it once. A number the same students' other cells already give is a COPY of another cell (checked for equality where the data lets us). A few
# are DERIVABLE (the other cell of a 2 by 2) or not figures of the analysis tables (the respondents of a block of questions).
# For each home, the build compares how many numbers published_cells has with how many the table column holds.
# It stops when a number is in neither a home nor a named exclusion.
# Predicates are SQL over published_cells. `where` restricts the rows of the table (a column that also holds a copy).

ACHIEVEMENT <- "product = 'achievement'"
STATUS_INDICATORS <- "'exempted', 'exempt', 'absent', 'no_data', 'deferred', 'osslc', 'insufficient_evidence'"
PROFILE_EXCLUDED_SQL <- str_c(sql_text(PROFILE_EXCLUDED), collapse = ", ")
STRAND_INDICATORS <- str_c(
  sql_text(c(CONTENT_STRANDS, CATEGORY_STRANDS)),
  collapse = ", "
)
LEVELS_SQL <- str_c("(", str_c(sql_text(LEVEL_LABELS), collapse = ", "), ")")
QUESTION_CELLS <- "product in ('student_questionnaire', 'questionnaire') and category <> 'none' and indicator not in ('fully_participating', 'overall_achievement') and indicator not like 'respondents%'"
TRANSITIONS <- "indicator in ('g3_to_g6_transition', 'g6_to_g9_transition')"
GRADE10_FROM_LEVEL <- "indicator in ('g6_level_g10_successful', 'g6_level_g10_not_yet_successful')"

home <- function(id, table, columns, predicate, where = "true") {
  list(
    id = id,
    table = table,
    columns = columns,
    predicate = predicate,
    where = where
  )
}
STAT_NAMES <- c(
  "avg_pct_correct",
  "median_pct_correct",
  "min_pct_correct",
  "max_pct_correct",
  "middle50_pct_correct"
)

ANALYSIS_HOMES <- list(
  home(
    "registered students",
    "results",
    c(count = "registered_count", percent = "registered_percent"),
    str_c(
      ACHIEVEMENT,
      " and subgroup = 'all' and ((indicator = 'students' and category in ('all', 'none') and (assessment = 'G9' or (assessment in ('G3', 'G6') and subject <> 'none'))) or indicator = 'eligible')"
    )
  ),
  home(
    "fully participating students",
    "results",
    c(
      count = "fully_participating_count",
      percent = "fully_participating_percent"
    ),
    str_c(
      ACHIEVEMENT,
      " and subgroup = 'all' and indicator = 'fully_participating' and category = 'none'"
    )
  ),
  home(
    "met the standard (levels 3 and 4)",
    "results",
    c(count = "met_standard_count", percent = "met_standard_percent"),
    str_c(
      ACHIEVEMENT,
      " and subgroup = 'all' and indicator = 'overall_achievement' and category = 'level_3_or_4'"
    ),
    "assessment <> 'G10'"
  ),
  home(
    "fully participating students of a group",
    "results_by_group",
    c(count = "fully_participating_count"),
    str_c(
      ACHIEVEMENT,
      " and subgroup <> 'all' and ((indicator = 'fully_participating' and category = 'none') or (indicator = 'overall_achievement' and category = 'with_achievement_level' and assessment in ('G3', 'G6')))"
    )
  ),
  home(
    "met the standard, groups",
    "results_by_group",
    c(count = "met_standard_count", percent = "met_standard_percent"),
    str_c(
      ACHIEVEMENT,
      " and subgroup <> 'all' and indicator = 'overall_achievement' and category = 'level_3_or_4'"
    ),
    "assessment <> 'G10'"
  ),
  home(
    "levels and Grade 10 outcomes",
    "levels",
    c(count = "count", percent = "percent"),
    str_c(
      ACHIEVEMENT,
      " and subgroup = 'all' and ((indicator = 'overall_achievement' and is_rollup = 0) or indicator in ('successful', 'not_yet_successful'))"
    )
  ),
  home(
    "levels and Grade 10 outcomes, groups",
    "levels_by_group",
    c(count = "count", percent = "percent"),
    str_c(
      ACHIEVEMENT,
      " and subgroup <> 'all' and ((indicator = 'overall_achievement' and is_rollup = 0) or indicator in ('successful', 'not_yet_successful'))"
    )
  ),
  home(
    "participation statuses",
    "participation",
    c(count = "count", percent = "percent"),
    str_c(
      ACHIEVEMENT,
      " and subgroup = 'all' and category = 'none' and indicator in (",
      STATUS_INDICATORS,
      ")"
    ),
    "status <> 'fully_participating'"
  ),
  home(
    "registered students, all subjects",
    "assessments",
    c(
      count = "students_registered_count",
      percent = "students_registered_percent"
    ),
    str_c(
      ACHIEVEMENT,
      " and subgroup = 'all' and indicator = 'students' and category = 'all' and assessment in ('G3', 'G6')"
    ),
    "assessment in ('G3', 'G6')"
  ),
  home(
    "exempt in all subjects",
    "assessments",
    c(
      count = "exempt_all_subjects_count",
      percent = "exempt_all_subjects_percent"
    ),
    str_c(
      ACHIEVEMENT,
      " and subgroup = 'all' and indicator in ('exempted', 'exempt') and category = 'all'"
    )
  ),
  home(
    "fully participating in any subject",
    "assessments",
    c(
      count = "fully_participating_any_subject_count",
      percent = "fully_participating_any_subject_percent"
    ),
    str_c(
      ACHIEVEMENT,
      " and subgroup = 'all' and indicator = 'fully_participating' and category = 'all'"
    )
  ),
  home(
    "number of schools",
    "assessments",
    c(count = "schools_count"),
    str_c(ACHIEVEMENT, " and subgroup = 'all' and indicator = 'schools'")
  ),
  home(
    "student questionnaire respondents",
    "assessments",
    c(count = "questionnaire_respondents_count"),
    "product = 'student_questionnaire' and indicator = 'respondents' and subgroup = 'all'"
  ),
  home(
    "characteristics and programs",
    "profile",
    c(count = "count", percent = "percent"),
    str_c(
      ACHIEVEMENT,
      " and subgroup = 'all' and indicator not in (",
      PROFILE_EXCLUDED_SQL,
      ")"
    )
  ),
  home(
    "questionnaire responses",
    "questionnaire",
    c(count = "count", percent = "percent"),
    str_c(QUESTION_CELLS, " and subgroup = 'all'")
  ),
  home(
    "questionnaire responses by gender",
    "questionnaire_by_group",
    c(count = "count", percent = "percent"),
    str_c(QUESTION_CELLS, " and subgroup <> 'all'")
  ),
  home(
    "strand statistics",
    "strands",
    set_names(STAT_NAMES),
    str_c(
      "product = 'strands_skills' and indicator in (",
      STRAND_INDICATORS,
      ") and subgroup = 'all' and category = 'none'"
    )
  ),
  home(
    "strand statistics, groups",
    "strands_by_group",
    set_names(STAT_NAMES),
    str_c(
      "product = 'strands_skills' and indicator in (",
      STRAND_INDICATORS,
      ") and not (subgroup = 'all' and category = 'none')"
    )
  ),
  home(
    "cohort students",
    "cohorts",
    c(count = "cohort_students_count"),
    "product = 'cohort' and indicator = 'cohort_students'"
  ),
  home(
    "cohort fully participating",
    "cohorts",
    c(count = "cohort_fully_participating_count"),
    "product = 'cohort' and indicator = 'cohort_fully_participating'"
  ),
  home(
    "cohort fully participating, any subject",
    "cohorts",
    c(count = "cohort_fully_participating_any_subject_count"),
    "product = 'cohort' and indicator = 'cohort_fully_participating_any_subject'"
  ),
  home(
    "cohort matched students",
    "cohorts",
    c(count = "cohort_matched_count", percent = "cohort_matched_percent"),
    "product = 'cohort' and indicator = 'cohort_matched_fully_participating'"
  ),
  home(
    "cohort eligible students",
    "cohorts",
    c(count = "cohort_eligible_count"),
    "product = 'cohort' and indicator = 'cohort_eligible'"
  ),
  home(
    "cohort met the standard, by the earlier standard",
    "cohort_results",
    c(count = "met_standard_count", percent = "met_standard_percent"),
    str_c(
      "product = 'cohort' and ((",
      TRANSITIONS,
      " and from_category in ('level_3_or_4', 'below_level_3') and category = 'level_3_or_4') or (indicator = 'g6_level_g10_successful' and category in ('level_3_or_4', 'below_level_3')))"
    )
  ),
  home(
    "cohort level to level",
    "cohort_transitions",
    c(count = "count", percent = "percent"),
    str_c(
      "product = 'cohort' and ((",
      TRANSITIONS,
      " and from_category in ",
      LEVELS_SQL,
      " and category in ",
      LEVELS_SQL,
      ") or (",
      GRADE10_FROM_LEVEL,
      " and category in ",
      LEVELS_SQL,
      "))"
    )
  )
)

# What is not a home. `copy`: the same students' figure is held in the table named. `derivable`: the number is the total of the cell(s) held minus the cell held. `block`: not a
# figure of a table. Copies are compared with their source by the checks of the build where the data has both (warnings: the real data decides).
ANALYSIS_EXCLUSIONS <- list(
  list(
    id = "questionnaire files repeat the participation and achievement figures",
    kind = "copy",
    of = "results, results_by_group, levels_by_group",
    predicate = "product = 'student_questionnaire' and indicator in ('fully_participating', 'overall_achievement')"
  ),
  list(
    id = "respondents of a block of questions",
    kind = "block",
    of = "",
    predicate = "product = 'student_questionnaire' and (indicator like 'respondents_%' or (indicator = 'respondents' and subgroup <> 'all'))"
  ),
  list(
    id = "respondents of a teacher or principal question",
    kind = "block",
    of = "",
    predicate = "product = 'questionnaire' and category = 'none'"
  ),
  list(
    id = "strand files repeat the fully participating counts",
    kind = "copy",
    of = "results, results_by_group, levels",
    predicate = "product = 'strands_skills' and indicator in ('fully_participating', 'fully_participating_math')"
  ),
  list(
    id = "cohort files repeat the level distribution of the later grade",
    kind = "copy",
    of = "levels",
    predicate = "product = 'cohort' and indicator in ('g6_achievement', 'g9_achievement', 'g10_successful', 'g10_not_yet_successful')"
  ),
  list(
    id = "cohort files give the earlier level of the matched students",
    kind = "copy",
    of = "cohort_transitions (from_count)",
    predicate = "product = 'cohort' and indicator in ('g3_matched_achievement', 'g6_matched_achievement')"
  ),
  list(
    id = "the other cell of a 2 by 2 (below the standard in the later grade)",
    kind = "derivable",
    of = "cohort_results (from_count minus met_standard_count)",
    predicate = str_c(
      "product = 'cohort' and ((",
      TRANSITIONS,
      " and from_category in ('level_3_or_4', 'below_level_3') and category = 'below_level_3') or (",
      GRADE10_FROM_LEVEL,
      " and category in ('level_3_or_4', 'below_level_3') and not (indicator = 'g6_level_g10_successful')))"
    )
  ),
  list(
    id = "totals of other rows (below level 3, with an achievement level of everyone)",
    kind = "derivable",
    of = "levels (the sum of the levels)",
    predicate = str_c(
      ACHIEVEMENT,
      " and subgroup = 'all' and indicator = 'overall_achievement' and category in ('below_level_3', 'with_achievement_level')"
    )
  ),
  list(
    id = "totals of other rows, groups",
    kind = "derivable",
    of = "levels_by_group (the sum of the levels)",
    predicate = str_c(
      ACHIEVEMENT,
      " and subgroup <> 'all' and indicator = 'overall_achievement' and is_rollup = 1 and category not in ('level_3_or_4', 'with_achievement_level')"
    )
  )
)

ACCOUNT_STATS <- c("count", "percent", STAT_NAMES)

# The numbers (value columns whose reason is not not_in_source) of the current window that match `predicate`, by stat, as a count per stat.
numbers_matching_sql <- function(predicate, stats = ACCOUNT_STATS) {
  str_c(
    "select ",
    str_c(
      "count(*) filter (where ",
      stats,
      "_na_reason <> 'not_in_source') as ",
      stats,
      collapse = ", "
    ),
    " from {published_cells} where reporting_window = 'current' and (",
    predicate,
    ")"
  )
}

# What a home column holds: how many numbers.
numbers_held_sql <- function(table, column, where) {
  str_c(
    "select count(*) as n from ",
    table,
    " where (",
    where,
    ") and ",
    column,
    "_na_reason <> 'not_in_source'"
  )
}

# Source columns that a tidy table does not carry as a column of its own, and where each one is held. Nothing is dropped without a home: the build
# stops when a home column is missing from its table. `how` says what became of the source column.
COLUMN_HOMES <- tribble(
  ~source_column                                                                                                                                                                                   , ~table            , ~home                 , ~how                                                                           ,
  "IPRCBehaviour, IPRCAutism, IPRCDeaf, IPRCBlind, IPRCGifted, IPRCIntellectual, IPRCDevelopmental, IPRCMultiple, IPRCPhysical, IPRCSpeech, IPRCLanguage, IPRCLearning (2021-2022 yes/no columns)" , "students"        , "iprc_exceptionality" , "the column with yes names the exceptionality; IPRCGifted is also iprc_gifted" ,
  "PaperTest, Alternative_version"                                                                                                                                                                 , "students"        , "delivery_mode"       , "paper, alternative_version or online"                                         ,
  "AccBraille, AltVersion_Braille"                                                                                                                                                                 , "students"        , "braille_version"     , "contracted, uncontracted or none"                                             ,
  "AccAudioVersion, AltVersion_Audio"                                                                                                                                                              , "students"        , "audio_version"       , "the kind of audio version, or none"                                           ,
  "AltVersion_PDF"                                                                                                                                                                                 , "students"        , "print_version"       , "regular, large or none"                                                       ,
  "SchoolInclude, BoardInclude, ProvincialInclude, SQInclude (Grades 3 and 6: the overall row)"                                                                                                    , "student_results" , "include_school"      , "the overall row keeps them and every subject row repeats them"                ,
  "FundingType"                                                                                                                                                                                    , "published_cells" , "funding_type"        , "not in the analysis tables, which serve publicly funded boards"
)

# The homes whose column is not in its table: `columns_by_table` is a named list, table -> column names.
missing_column_homes <- function(columns_by_table) {
  COLUMN_HOMES |>
    filter(
      !map2_lgl(table, home, \(table, home) home %in% columns_by_table[[table]])
    )
}
