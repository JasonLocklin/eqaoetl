# The derived tables that are views in the catalog, not parquet files: a query over published_cells, small to compute.
VIEW_TABLES <- c("schools", "boards")

# The catalog schema of a table: audit or main. A `public_` view of the restricted flow goes where its table goes.
catalog_schema <- function(name) {
  if_else(str_remove(name, "^public_") %in% AUDIT_TABLES, "audit", "main")
}

# The macros. `signature` and `sql` make the macro. `description` goes in the dictionary. `needs` (optional): the tables it reads, as for
# the derived tables.
CATALOG_MACROS <- list(
  share = list(
    signature = "share(condition)",
    sql = "avg(case when condition then 1.0 else 0.0 end)",
    description = str_c(
      "Share of the rows for which condition is true, from 0 to 1; a condition that is unknown (NULL) counts ",
      "as false. Example: select school_year, share(percent_na_reason = 'not_reported') from results ",
      "group by school_year."
    )
  ),
  columns_of = list(
    signature = "columns_of(object_name)",
    sql = str_c(
      "table select column_position, column_name, column_type, column_description from dictionary ",
      "where name = object_name and column_name is not null order by column_position"
    ),
    description = "The columns of one table with their descriptions. Example: from columns_of('results')."
  ),
  source_changes = list(
    signature = "source_changes(old_year, new_year)",
    needs = "source_dictionary",
    sql = str_c(
      "table with ",
      "o as (select distinct assessment, product, eligibility, source_column, tidy_table, indicator, label_set, subject, subgroup, ",
      "category, from_category, reporting_window, stat from audit.source_dictionary where school_year = old_year), ",
      "n as (select distinct assessment, product, eligibility, source_column, tidy_table, indicator, label_set, subject, subgroup, ",
      "category, from_category, reporting_window, stat from audit.source_dictionary where school_year = new_year) ",
      "select case when o.source_column is null then 'added' when n.source_column is null then 'removed' else 'remapped' end as change, ",
      "coalesce(n.assessment, o.assessment) as assessment, coalesce(n.product, o.product) as product, ",
      "coalesce(n.eligibility, o.eligibility) as eligibility, coalesce(n.source_column, o.source_column) as source_column, ",
      "concat_ws(' / ', o.tidy_table, o.indicator, o.label_set, o.subject, o.subgroup, o.category, o.from_category, o.reporting_window, ",
      "o.stat) as was, ",
      "concat_ws(' / ', n.tidy_table, n.indicator, n.label_set, n.subject, n.subgroup, n.category, n.from_category, n.reporting_window, ",
      "n.stat) as now ",
      "from o full join n on o.assessment = n.assessment and o.product = n.product and o.eligibility = n.eligibility ",
      "and o.source_column = n.source_column ",
      "where o.source_column is null or n.source_column is null or ",
      "(o.tidy_table, o.indicator, o.label_set, o.subject, o.subgroup, o.category, o.from_category, o.reporting_window, o.stat) ",
      "is distinct from ",
      "(n.tidy_table, n.indicator, n.label_set, n.subject, n.subgroup, n.category, n.from_category, n.reporting_window, n.stat) ",
      "order by assessment, product, eligibility, source_column"
    ),
    description = str_c(
      "The source columns that differ between two school years, from source_dictionary: change is added (only in new_year), removed (only ",
      "in ",
      "old_year) or remapped (in both, but the tidy table, indicator, label set or coordinates differ), with the old and new mapping as ",
      "text. ",
      "Columns are matched by assessment, product, eligibility and source column, because file ids can change. ",
      "Example: from source_changes('2023-2024', '2024-2025')."
    )
  ),
  label_changes = list(
    signature = "label_changes(old_year, new_year)",
    needs = "label_codes",
    sql = str_c(
      "table select case when o.code is null then 'new code' when n.code is null then 'dropped code' else 'relabelled' end as change, ",
      "coalesce(n.label_set, o.label_set) as label_set, coalesce(n.code, o.code) as code, o.label as was, n.label as now ",
      "from (select * from audit.label_codes where school_year = old_year) o ",
      "full join (select * from audit.label_codes where school_year = new_year) n on o.label_set = n.label_set and o.code = n.code ",
      "where o.code is null or n.code is null or o.label <> n.label order by label_set, code"
    ),
    description = str_c(
      "The label-set codes that differ between two school years, from label_codes: new code, dropped code, or relabelled, with the old ",
      "and new label. ",
      "Example: from label_changes('2024-2025', '2025-2026')."
    )
  )
)

# A value of a student table on fewer rows than this is never listed (the dictionary's column_values, the pages' lists of values).
STUDENT_MIN_ROWS <- 5

# The columns of the `dictionary` table itself.
DICTIONARY_COLUMNS <- c(
  name = "Name of the table. For a macro, its call with its arguments.",
  schema = str_c(
    "The database schema the table is in: main (what analysts read) or audit (the build's copy of the source files, read as ",
    "audit.<name>). Empty for macros."
  ),
  kind = "table or macro.",
  flow = "The flow the table reads: restricted or public. Empty for macros and for dictionary.",
  description = "What a row of the table is. Empty on column rows.",
  key = "The columns a row is unique on. Empty on column rows.",
  source = "Which of EQAO's files the table is made from. Empty on column rows.",
  first_school_year = "The earliest school year the table has rows for. Empty on column rows and for a table with no school_year.",
  last_school_year = str_c(
    "The latest school year the table has rows for. Line the tables up with these two before joining across them. Empty on column rows ",
    "and for a table with no school_year."
  ),
  definition = "The SQL the table or macro is made of. Empty on column rows.",
  column_position = "Position of the column in the table. Empty on the row that describes the table itself.",
  column_name = "Name of the column. Empty on the row that describes the table itself.",
  column_type = "DuckDB type of the column.",
  column_description = "What the column holds.",
  column_values = str_c(
    "The values a coded column holds in this dataset, in their order, separated by commas: the answer to \"what can this column hold\". ",
    "Where they differ by assessment, one list per assessment (G3: ...; G9: ...). Empty for a column of numbers, names, ids or free text, ",
    "and for one with more than ", CODED_LIMIT, " values. The meaning of each value is in column_description (a question's wording is in ",
    "question_text)."
  )
)

# Which of EQAO's files each table is made from: the dictionary says where a table comes from and which years it covers.
TABLE_SOURCES <- c(
  results = "EQAO's school, board and province achievement files",
  results_by_group = "EQAO's school, board and province achievement files",
  levels = "EQAO's school, board and province achievement files",
  levels_by_group = "EQAO's school, board and province achievement files",
  participation = "EQAO's school, board and province achievement files",
  assessment_totals = "EQAO's school, board and province achievement and student questionnaire files",
  profile = "EQAO's school, board and province achievement files",
  questionnaire = "EQAO's student, teacher and principal questionnaire files",
  questionnaire_by_group = "EQAO's student, teacher and principal questionnaire files",
  strands = "EQAO's strands and skills files",
  strands_by_group = "EQAO's strands and skills files",
  cohorts = "EQAO's cohort files",
  cohort_results = "EQAO's cohort files",
  cohort_transitions = "EQAO's cohort files",
  schools = "the schools named in EQAO's school, board and province files",
  boards = "the boards named in EQAO's school, board and province files",
  published_cells = "EQAO's school, board and province files",
  published_numbers = "EQAO's school, board and province files",
  coverage = "EQAO's school, board and province files",
  source_files = "every file the build read",
  source_dictionary = "the column names of EQAO's files and EQAO's definitions of them",
  label_codes = "EQAO's definitions of the coded columns of its files",
  students = "EQAO's student-level files",
  student_results = "EQAO's student-level files",
  student_other_attempts = "EQAO's student-level files",
  student_prior_grade_results = "EQAO's student-level files",
  student_answers = "EQAO's student-level files",
  student_missing_reasons = "EQAO's student-level files",
  student_cohort_records = "EQAO's student-level cohort files",
  student_cohort_results = "EQAO's student-level cohort files"
)

# The dictionary rows of one catalog object: one row for the object itself (column_name NA) and one per column.
object_rows <- function(
  con,
  name,
  kind,
  flow,
  description,
  key,
  definition,
  column_text
) {
  schema <- catalog_schema(name)
  columns <- DBI::dbGetQuery(con, str_c("describe ", sql_name(schema), ".", sql_name(name)))
  years <- school_years(con, schema, name, columns)
  min_rows <- if (str_starts(name, "student")) STUDENT_MIN_ROWS else 0
  values <- coded_values(con, schema, name, columns, min_rows)
  bind_rows(
    tibble(
      name = name,
      schema = schema,
      kind = kind,
      flow = flow,
      description = description,
      key = key,
      source = unname(TABLE_SOURCES[str_remove(name, "^public_")]),
      first_school_year = years[1],
      last_school_year = years[2],
      definition = definition
    ),
    tibble(
      name = name,
      schema = schema,
      kind = kind,
      flow = flow,
      column_position = seq_len(nrow(columns)),
      column_name = columns$column_name,
      column_type = columns$column_type,
      column_description = unname(column_text[columns$column_name]),
      column_values = unname(values[columns$column_name])
    )
  )
}
