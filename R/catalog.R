# The catalog: one small DuckDB file beside the data that names everything an analyst uses. It holds no
# data, only a view of each parquet file, a few macros, the descriptions of all of them as comments, and one
# table, `dictionary`, that lists every table, column and macro with its description.
#
#   <root>/<flow>/eqao.duckdb          a view of each table of that flow's folder (restricted or public); the restricted one also shows
#                                      the public tables beside its own (public_results, ...)
#
# The database names the parquet files by paths RELATIVE to the folder the catalog is in, so the folder can be moved
# or synced to another machine. DuckDB resolves a relative path against a session setting, so every session
# opens the catalog and then says where it is:
#
#   con <- DBI::dbConnect(duckdb::duckdb(), file.path(folder, "eqao.duckdb"), read_only = TRUE)
#   DBI::dbExecute(con, paste0("SET file_search_path = ", DBI::dbQuoteString(con, folder)))
#
# Everyone opens it read-only (a read-write connection would lock the others out); scratch tables go in
# temporary tables or in a database of your own attached beside it.
# Needs NUMBER_VALUES from tables.R (the value columns that hold a number; middle50_pct_correct is text and stays out of
# `published_numbers`), and the tidyverse.

# A value as a quoted SQL string, and a name as a quoted SQL identifier.
sql_text <- \(x) str_c("'", str_replace_all(x, "'", "''"), "'")
sql_name <- \(x) str_c('"', x, '"')

# ---- the tables built from other tables -----------------------------------------------------------

# One branch of `published_numbers`: the rows of published_cells that publish the value column `column`.
numbers_branch <- function(column) {
  str_glue(
    "select * exclude ({exclude}), '{column}' as stat, cast({column} as double) as value, ",
    "{column}_na_reason as na_reason from {{published_cells}} where {column}_na_reason <> 'not_in_source'",
    exclude = str_c(
      c(
        NUMBER_VALUES,
        str_c(NUMBER_VALUES, "_na_reason"),
        "middle50_pct_correct",
        "middle50_pct_correct_na_reason"
      ),
      collapse = ", "
    )
  )
}

# The tables that are made from the others by a query. They are written as parquet and described exactly like the others
# (their descriptions are in spec/tidy.yaml, a column that is also in another table keeps that table's description). Each entry:
# `needs` (the tables the query reads; the table is made only when they exist) and `sql`, in which {published_cells} stands for that table. The keys are in TABLE_KEYS.
DERIVED_TABLES <- list(
  published_numbers = list(
    needs = "published_cells",
    sql = str_c(
      map_chr(NUMBER_VALUES, numbers_branch),
      collapse = " union all "
    )
  ),
  schools = list(
    needs = "published_cells",
    sql = str_c(
      "select school_year, board_mident, max(board_name) as board_name, school_mident, ",
      "max(school_name) as school_name from {published_cells} where org_level = 'school' ",
      "group by school_year, board_mident, school_mident"
    )
  ),
  boards = list(
    needs = "published_cells",
    sql = str_c(
      "select school_year, board_mident, max(board_name) as board_name, ",
      "cast(count(distinct case when org_level = 'school' then school_mident end) as integer) as schools ",
      "from {published_cells} where org_level <> 'province' group by school_year, board_mident"
    )
  ),
  coverage = list(
    needs = "published_cells",
    sql = str_c(
      "select school_year, assessment, product, release, cast(count(distinct source_file) as integer) as files, ",
      "cast(count(*) as integer) as cells, ",
      "cast(count(distinct org_level || '/' || board_mident || '/' || school_mident) as integer) as organisations ",
      "from {published_cells} group by school_year, assessment, product, release"
    )
  )
)

# ---- the analysis tables -------------------------------------------------------------------

# The columns that tell an organisation, school year and assessment apart, and what is said of the row, for the tables of one level: a school's
# board and school, a board's board, nothing for the province.
analysis_id_columns <- function(level) {
  str_c(
    c(
      "school_year",
      "release",
      "assessment",
      "eligibility",
      "language",
      "org_level",
      if (level != "province") c("board_mident", "board_name"),
      if (level == "school") c("school_mident", "school_name", "funding_type"),
      "record_status",
      "is_provisional",
      "subject",
      "subgroup"
    ),
    collapse = ", "
  )
}

# The families of the achievement files. `outcome` tables have one row per level of achievement (Grade 10: successful or not yet
# successful); `standard` tables one row for the share that met the standard (levels 3 and 4; Grade 10: successful). Totals of other rows
# (level_3_or_4, below_level_3, with_achievement_level) and the Grade 10 fall and spring administrations are not rows of these tables: they
# are in published_cells. `by_group` says which student groups the table is for: everyone (subgroup all) or the groups (every other
# subgroup; they overlap).
ANALYSIS_FAMILIES <- list(
  achievement = list(kind = "outcome", by_group = FALSE),
  achievement_by_group = list(kind = "outcome", by_group = TRUE),
  met_standard = list(kind = "standard", by_group = FALSE),
  met_standard_by_group = list(kind = "standard", by_group = TRUE)
)

# The year's own achievement cells of one organisation level.
achievement_cells_sql <- function(level) {
  str_c(
    "select * from {published_cells} where reporting_window = 'current' and product = 'achievement' and org_level = ",
    sql_text(level)
  )
}

# The rows of `cells` that become a row of the family's table, with the table's own column names.
achievement_rows_sql <- function(cells, level, family) {
  outcome <- family$kind == "outcome"
  rows <- if (outcome) {
    "(indicator = 'overall_achievement' and is_rollup = 0) or (indicator in ('successful', 'not_yet_successful') and administration = 'overall')"
  } else {
    "(indicator = 'overall_achievement' and category = 'level_3_or_4') or (indicator = 'successful' and administration = 'overall')"
  }
  values <- if (outcome) {
    str_c(
      "case when indicator = 'overall_achievement' then category else indicator end as outcome, ",
      "case when indicator = 'overall_achievement' then category_order end as outcome_order, ",
      "count, count_na_reason, percent, percent_na_reason"
    )
  } else {
    str_c(
      "count as met_standard_count, count_na_reason as met_standard_count_na_reason, ",
      "percent as met_standard_percent, percent_na_reason as met_standard_percent_na_reason"
    )
  }
  str_c(
    "select ",
    analysis_id_columns(level),
    ", ",
    values,
    " from ",
    cells,
    " where (",
    rows,
    ") and subgroup ",
    if (family$by_group) "<>" else "=",
    " 'all'"
  )
}

# The cells, the rows of the table (`shown`) and the cells that say how many students each row is of (`base`): the students with an
# achievement level (Grades 3 and 6) or else the fully participating ones (Grades 9 and 10, whose count has subject none).
achievement_with_sql <- function(level, name) {
  org <- ANALYSIS_ORG_COLUMNS[[level]]
  base_columns <- str_c(
    c("school_year", "release", "assessment", "eligibility", "language", org, "subject", "subgroup"),
    collapse = ", "
  )
  str_c(
    "with pc as (",
    achievement_cells_sql(level),
    "), shown as (",
    achievement_rows_sql("pc", level, ANALYSIS_FAMILIES[[name]]),
    "), base as (select ",
    base_columns,
    ", count, count_na_reason, 1 as priority from pc where indicator = 'overall_achievement' and category = 'with_achievement_level' ",
    "union all select ",
    base_columns,
    ", count, count_na_reason, 2 as priority from pc where indicator = 'fully_participating' and category = 'none' ",
    "and administration in ('overall', 'none')) "
  )
}

# A row of `shown` and the cells of `base` that could be its base: the same organisation, year, assessment and group, of its subject or of none.
achievement_join_sql <- function(level) {
  on <- str_c(
    "b.",
    c("school_year", "release", "assessment", "eligibility", "language", ANALYSIS_ORG_COLUMNS[[level]], "subgroup"),
    " = s.",
    c("school_year", "release", "assessment", "eligibility", "language", ANALYSIS_ORG_COLUMNS[[level]], "subgroup"),
    collapse = " and "
  )
  str_c("from shown s left join base b on ", on, " and b.subject in (s.subject, 'none') ")
}

# The SQL of one achievement table: its rows, each with the number of students it is of (the base) beside it. Grade 10 has no subject:
# it is the literacy test.
achievement_sql <- function(level, name) {
  family <- ANALYSIS_FAMILIES[[name]]
  str_c(
    achievement_with_sql(level, name),
    "select s.*",
    if (!family$by_group) " exclude (subgroup)",
    " replace (case when s.assessment = 'G10' and s.subject = 'none' then 'literacy' else s.subject end as subject)",
    ", b.count as fully_participating_count, coalesce(b.count_na_reason, 'not_in_source') as fully_participating_count_na_reason ",
    achievement_join_sql(level),
    "qualify row_number() over (partition by ",
    str_c("s.", analysis_key(level, name), collapse = ", "),
    " order by b.priority, case when b.subject = 'none' then 1 else 0 end) = 1"
  )
}

# The rows with more than one equally good base: the join would pick one of them by chance. There must be none.
achievement_ambiguous_sql <- function(level, name) {
  str_c(
    achievement_with_sql(level, name),
    "select count(*) as n from (select ",
    str_c("s.", analysis_key(level, name), collapse = ", "),
    ", b.priority, b.subject = 'none' as generic from shown s join base b on ",
    str_remove(achievement_join_sql(level), "^from shown s left join base b on "),
    "group by all having count(*) > 1)"
  )
}

# The names of the value columns of an achievement table: its count and percent.
achievement_value_columns <- function(name) {
  if (ANALYSIS_FAMILIES[[name]]$kind == "outcome") {
    c(count = "count", percent = "percent")
  } else {
    c(count = "met_standard_count", percent = "met_standard_percent")
  }
}

# What the table must hold, counted from published_cells without the join to the base: its rows and the sum of its counts and of its percents.
achievement_expected_sql <- function(level, name) {
  values <- achievement_value_columns(name)
  str_c(
    "select count(*) as n, coalesce(sum(",
    values[["count"]],
    "), 0) as count_sum, coalesce(sum(",
    values[["percent"]],
    "), 0) as percent_sum from (",
    achievement_rows_sql(str_c("(", achievement_cells_sql(level), ") c"), level, ANALYSIS_FAMILIES[[name]]),
    ")"
  )
}

# '<level>_<family>' -> the part before and after the first underscore.
analysis_parts <- function(table) {
  level <- str_extract(table, "^[a-z]+")
  c(level = level, family = str_remove(table, str_c("^", level, "_")))
}

# One derived table per level and family, read from published_cells.
DERIVED_TABLES <- c(
  DERIVED_TABLES,
  ANALYSIS_LEVELS |>
    map(\(level) {
      map(names(ANALYSIS_FAMILIES), \(name) {
        list(needs = "published_cells", sql = achievement_sql(level, name))
      }) |>
        set_names(analysis_name(level, names(ANALYSIS_FAMILIES)))
    }) |>
    list_flatten()
)

# The SQL of a derived table with the names of the tables it reads filled in (`names`: table -> name in the query).
derived_sql <- function(table, names) {
  str_glue_data(names, DERIVED_TABLES[[table]]$sql)
}

# The macros. `signature` and `sql` make the macro; `description` goes in the dictionary; `needs` (optional): the tables it reads, as for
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
  name = "Name of the table; for a macro, its call with its arguments.",
  kind = "table or macro.",
  flow = "The flow the table reads: restricted or public. Empty for macros and for dictionary.",
  description = "What a row of the table is. Empty on column rows.",
  key = "The columns a row is unique on. Empty on column rows.",
  definition = "The SQL the table or macro is made of. Empty on column rows.",
  column_position = "Position of the column in the table; empty on the row that describes the table itself.",
  column_name = "Name of the column; empty on the row that describes the table itself.",
  column_type = "DuckDB type of the column.",
  column_description = "What the column holds."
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
  columns <- DBI::dbGetQuery(con, str_c("describe ", sql_name(name)))
  bind_rows(
    tibble(
      name = name,
      kind = kind,
      flow = flow,
      description = description,
      key = key,
      definition = definition
    ),
    tibble(
      name = name,
      kind = kind,
      flow = flow,
      column_position = seq_len(nrow(columns)),
      column_name = columns$column_name,
      column_type = columns$column_type,
      column_description = unname(column_text[columns$column_name])
    )
  )
}

# The dictionary's descriptions as comments on the tables (views over their parquet files), the dictionary table and their columns. DuckDB shows them in
# duckdb_views(), duckdb_columns() and the COMMENT columns of information_schema.tables and .columns, where GUI tools read them.
comment_catalog <- function(con, dictionary) {
  objects <- dictionary |>
    filter(is.na(column_name), kind != "macro", !is.na(description))
  pwalk(objects, \(name, kind, description, ...) {
    DBI::dbExecute(
      con,
      str_c(
        "comment on ",
        kind,
        " ",
        sql_name(name),
        " is ",
        sql_text(description)
      )
    )
  })
  columns <- dictionary |>
    filter(!is.na(column_name), !is.na(column_description))
  pwalk(columns, \(name, column_name, column_description, ...) {
    DBI::dbExecute(
      con,
      str_c(
        "comment on column ",
        sql_name(name),
        ".",
        sql_name(column_name),
        " is ",
        sql_text(column_description)
      )
    )
  })
}
