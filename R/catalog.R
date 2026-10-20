# The catalog: one small DuckDB file beside the data that names everything an analyst uses. It holds no
# data, only views over the parquet files, a few macros, the descriptions of all of them as comments, and one
# table, `dictionary`, that lists every table, view, column and macro with its description and business rule.
#
#   <root>/eqao.duckdb                 views over <root>/restricted and <root>/public (whichever exist)
#   <root>/public/eqao_public.duckdb   the same over the public folder alone, so that folder can be shared by itself
#
# The views name the parquet files by paths RELATIVE to the folder the catalog is in, so the folder can be moved
# or synced to another machine. DuckDB resolves a relative path against a session setting, so every session
# opens the catalog and then says where it is:
#
#   con <- DBI::dbConnect(duckdb::duckdb(), file.path(root, "eqao.duckdb"), read_only = TRUE)
#   DBI::dbExecute(con, paste0("SET file_search_path = '", root, "'"))
#
# Everyone opens it read-only (a read-write connection would lock the others out); scratch tables go in
# temporary tables or in a database of your own attached beside it.
# Needs NUMBER_VALUES from tables.R (the value columns that hold a number; middle50_pct_correct is text and stays out of
# `numbers`), and the tidyverse.

# A value as a quoted SQL string, and a name as a quoted SQL identifier.
sql_text <- \(x) str_c("'", str_replace_all(x, "'", "''"), "'")
sql_name <- \(x) str_c('"', x, '"')

# ---- what the catalog adds to the tables ---------------------------------------------------------

# One branch of the `numbers` view: the rows of `results` that publish the value column `column`.
numbers_branch <- function(column) {
  str_glue(
    "select * exclude ({exclude}), '{column}' as stat, cast({column} as double) as value, ",
    "{column}_na_reason as na_reason from results where {column}_na_reason <> 'not_in_source'",
    exclude = str_c(c(NUMBER_VALUES, str_c(NUMBER_VALUES, "_na_reason"), "middle50_pct_correct",
                      "middle50_pct_correct_na_reason"), collapse = ", ")
  )
}

# The convenience views. Each entry: `needs` (the tables it reads; the view is made only when they exist),
# `description` (what a row is and the business rule the view applies, shown in the dictionary), `sql`, and
# `columns` (descriptions of the columns the view adds; the others keep the description of the table's column).
CATALOG_VIEWS <- list(
  results_current = list(
    needs = "results",
    description = str_c(
      "The rows of results that describe the school year of their own file (reporting_window = current). ",
      "EQAO files repeat last year's and the year before's figures beside the current ones; those rows are ",
      "left out here, so adding or comparing across years does not count a year twice. Use this view unless ",
      "you are checking EQAO's restated prior-year figures."
    ),
    sql = "select * from results where reporting_window = 'current'"
  ),
  board_results = list(
    needs = "results",
    description = str_c(
      "The current-year rows of results for boards only (org_level = board, reporting_window = current): ",
      "one row per board, year, assessment, indicator, subgroup and category. The starting point for ",
      "board-level statistics."
    ),
    sql = "select * from results where reporting_window = 'current' and org_level = 'board'"
  ),
  numbers = list(
    needs = "results",
    description = str_c(
      "One row per published number: the count, percent and strands-and-skills statistics of results stacked ",
      "into one value column, with stat naming which it is. A value column EQAO does not publish for a cell ",
      "(reason not_in_source) gives no row. For questions about every number whatever its kind: how many are ",
      "suppressed, do the two releases agree. The text statistic middle50_pct_correct is not included."
    ),
    sql = str_c(map_chr(NUMBER_VALUES, numbers_branch), collapse = " union all "),
    columns = list(
      stat = "Which value column of results the number is: count, percent, avg_pct_correct, ...",
      value = "The number; empty where na_reason is not none.",
      na_reason = "Why value is empty (not_reported, no_data, below_one_percent, not_applicable); none when it is present."
    )
  ),
  schools = list(
    needs = "results",
    description = str_c(
      "One row per school and school year found in results: its Mident number, its name and its board. ",
      "A lookup for names and for counting schools. A name spelled two ways in one year gives the last in ",
      "alphabetical order."
    ),
    sql = str_c(
      "select school_year, board_mident, max(board_name) as board_name, school_mident, ",
      "max(school_name) as school_name from results where org_level = 'school' ",
      "group by school_year, board_mident, school_mident"
    )
  ),
  boards = list(
    needs = "results",
    description = str_c(
      "One row per board and school year found in results: its Mident number, its name and how many of its ",
      "schools have rows that year."
    ),
    sql = str_c(
      "select school_year, board_mident, max(board_name) as board_name, ",
      "count(distinct case when org_level = 'school' then school_mident end) as schools ",
      "from results where org_level <> 'province' group by school_year, board_mident"
    ),
    columns = list(schools = "Number of the board's schools with at least one row in results that year.")
  ),
  student_current_results = list(
    needs = c("students", "student_results"),
    description = str_c(
      "One row per test attempt and subject: the student record joined to the result of the grade the record ",
      "is for (is_prior_grade = 0). The results a record carries from an earlier grade are left out, so an ",
      "attempt has one row per subject. Only the records of the student-level files (product = 'isd'): the ",
      "cohort files (product = 'isd_cohort') hold the same students again, so a student counts once here; ",
      "their earlier and current levels stay in students and student_results under product = 'isd_cohort'. ",
      "Restricted data: it holds the students' personal columns."
    ),
    sql = str_c(
      "select s.*, r.* exclude (school_year, assessment, product, release, student_id, administration, grade, ",
      "attempt_id, is_prior_grade) from students s join student_results r using (attempt_id) ",
      "where r.is_prior_grade = 0 and s.product = 'isd'"
    )
  ),
  coverage = list(
    needs = "results",
    description = str_c(
      "One row per school year, assessment, product and release: how many files were read and how many cells ",
      "and organisations results holds. A combination with no row was not loaded: pivot it by school_year to ",
      "see the holes."
    ),
    sql = str_c(
      "select school_year, assessment, product, release, count(distinct source_file) as files, ",
      "count(*) as cells, count(distinct org_level || '/' || board_mident || '/' || school_mident) ",
      "as organisations from results group by school_year, assessment, product, release"
    ),
    columns = list(
      files = "Number of source files that gave rows.",
      cells = "Number of rows of results.",
      organisations = "Number of distinct organisations (province, boards, schools) with rows."
    )
  )
)

# The macros. `signature` and `sql` make the macro; `description` goes in the dictionary; `needs` (optional): the tables it reads, as for
# the views.
CATALOG_MACROS <- list(
  share = list(
    signature = "share(condition)",
    sql = "avg(case when condition then 1.0 else 0.0 end)",
    description = str_c(
      "Share of the rows for which condition is true, from 0 to 1; a condition that is unknown (NULL) counts ",
      "as false. Example: select school_year, share(percent_na_reason = 'not_reported') from results_current ",
      "group by school_year."
    )
  ),
  columns_of = list(
    signature = "columns_of(object_name)",
    sql = str_c(
      "table select column_position, column_name, column_type, column_description from dictionary ",
      "where name = object_name and column_name is not null order by column_position"
    ),
    description = "The columns of one table or view with their descriptions. Example: from columns_of('results')."
  ),
  source_changes = list(
    signature = "source_changes(old_year, new_year)",
    needs = "source_dictionary",
    sql = str_c(
      "table with ",
      "o as (select distinct assessment, product, eligibility, source_column, tidy_table, indicator, label_set, subject, subgroup, ",
      "category, from_category, reporting_window, stat from source_dictionary where school_year = old_year), ",
      "n as (select distinct assessment, product, eligibility, source_column, tidy_table, indicator, label_set, subject, subgroup, ",
      "category, from_category, reporting_window, stat from source_dictionary where school_year = new_year) ",
      "select case when o.source_column is null then 'added' when n.source_column is null then 'removed' else 'remapped' end as change, ",
      "coalesce(n.assessment, o.assessment) as assessment, coalesce(n.product, o.product) as product, ",
      "coalesce(n.eligibility, o.eligibility) as eligibility, coalesce(n.source_column, o.source_column) as source_column, ",
      "concat_ws(' / ', o.tidy_table, o.indicator, o.label_set, o.subject, o.subgroup, o.category, o.from_category, o.reporting_window, o.stat) as was, ",
      "concat_ws(' / ', n.tidy_table, n.indicator, n.label_set, n.subject, n.subgroup, n.category, n.from_category, n.reporting_window, n.stat) as now ",
      "from o full join n on o.assessment = n.assessment and o.product = n.product and o.eligibility = n.eligibility ",
      "and o.source_column = n.source_column ",
      "where o.source_column is null or n.source_column is null or ",
      "(o.tidy_table, o.indicator, o.label_set, o.subject, o.subgroup, o.category, o.from_category, o.reporting_window, o.stat) ",
      "is distinct from ",
      "(n.tidy_table, n.indicator, n.label_set, n.subject, n.subgroup, n.category, n.from_category, n.reporting_window, n.stat) ",
      "order by assessment, product, eligibility, source_column"
    ),
    description = str_c(
      "The source columns that differ between two school years, from source_dictionary: change is added (only in new_year), removed (only in ",
      "old_year) or remapped (in both, but the tidy table, indicator, label set or coordinates differ), with the old and new mapping as text. ",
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
      "from (select * from label_codes where school_year = old_year) o ",
      "full join (select * from label_codes where school_year = new_year) n on o.label_set = n.label_set and o.code = n.code ",
      "where o.code is null or n.code is null or o.label <> n.label order by label_set, code"
    ),
    description = str_c(
      "The label-set codes that differ between two school years, from label_codes: new code, dropped code, or relabelled, with the old and new label. ",
      "Example: from label_changes('2024-2025', '2025-2026')."
    )
  )
)

# The columns of the `dictionary` table itself.
DICTIONARY_COLUMNS <- c(
  name = "Name of the table or view; for a macro, its call with its arguments.",
  kind = "table, view or macro.",
  flow = "The flow the object reads: restricted, public or both. Empty for macros and for dictionary.",
  description = "What a row of the object is and, for a view, the rule it applies. Empty on column rows.",
  key = "Tables: the columns a row is unique on. Empty for views (see the description) and on column rows.",
  definition = "The SQL the object is made of. Empty on column rows.",
  column_position = "Position of the column in the object; empty on the row that describes the object itself.",
  column_name = "Name of the column; empty on the row that describes the object itself.",
  column_type = "DuckDB type of the column.",
  column_description = "What the column holds."
)

# The dictionary rows of one catalog object: one row for the object itself (column_name NA) and one per column.
object_rows <- function(con, name, kind, flow, description, key, definition, column_text) {
  columns <- DBI::dbGetQuery(con, str_c("describe ", sql_name(name)))
  bind_rows(
    tibble(name = name, kind = kind, flow = flow, description = description, key = key, definition = definition),
    tibble(
      name = name, kind = kind, flow = flow,
      column_position = seq_len(nrow(columns)),
      column_name = columns$column_name,
      column_type = columns$column_type,
      column_description = unname(column_text[columns$column_name])
    )
  )
}

# The dictionary's descriptions as comments on the views, the dictionary table and their columns. DuckDB shows them in
# duckdb_views(), duckdb_columns() and the COMMENT columns of information_schema.tables and .columns, where GUI tools read them.
comment_catalog <- function(con, dictionary) {
  objects <- dictionary |> filter(is.na(column_name), kind != "macro", !is.na(description))
  pwalk(objects, \(name, kind, description, ...) {
    DBI::dbExecute(con, str_c("comment on ", kind, " ", sql_name(name), " is ", sql_text(description)))
  })
  columns <- dictionary |> filter(!is.na(column_name), !is.na(column_description))
  pwalk(columns, \(name, column_name, column_description, ...) {
    DBI::dbExecute(con, str_c("comment on column ", sql_name(name), ".", sql_name(column_name), " is ",
                              sql_text(column_description)))
  })
}
