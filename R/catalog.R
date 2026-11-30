# The catalog is one small DuckDB file beside the data. It names everything an analyst uses. It holds no data.
# It holds a view of each parquet file, a few macros, and the descriptions of all of them as comments.
# It also holds one table, `dictionary`, that lists every table, column and macro with its description.
#
#   <root>/<flow>/eqao.duckdb          a view of each table of that flow's folder (restricted or public). The restricted one also shows
#                                      the public tables beside its own (public_results, ...)
#
# The database names the parquet files by paths RELATIVE to the folder the catalog is in, so you can move the folder
# or sync it to another machine. DuckDB resolves a relative path against a session setting. So every session
# opens the catalog and then says where it is:
#
#   con <- DBI::dbConnect(duckdb::duckdb(), file.path(folder, "eqao.duckdb"), read_only = TRUE)
#   DBI::dbExecute(con, paste0("SET file_search_path = ", DBI::dbQuoteString(con, folder)))
#
# Everyone opens it read-only (a read-write connection would lock the others out). Scratch tables go in
# temporary tables or in a database of your own attached beside it.
# Needs NUMBER_VALUES from tables.R (the value columns that hold a number. `middle50_pct_correct` is text and stays out of
# `published_numbers`), and the tidyverse.

# A value as a quoted SQL string, and a name as a quoted SQL identifier.
sql_text <- \(x) str_c("'", str_replace_all(x, "'", "''"), "'")
sql_name <- \(x) str_c('"', str_replace_all(x, '"', '""'), '"')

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
# `needs` (the tables the query reads, the table is made only when they exist) and `sql`, in which {published_cells} stands for that table. The keys are in TABLE_KEYS.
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

# The SQL of a derived table with the names of the tables it reads filled in (`names`: table -> name in the query).
derived_sql <- function(table, names) {
  str_glue_data(names, DERIVED_TABLES[[table]]$sql)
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
  name = "Name of the table. For a macro, its call with its arguments.",
  kind = "table or macro.",
  flow = "The flow the table reads: restricted or public. Empty for macros and for dictionary.",
  description = "What a row of the table is. Empty on column rows.",
  key = "The columns a row is unique on. Empty on column rows.",
  definition = "The SQL the table or macro is made of. Empty on column rows.",
  column_position = "Position of the column in the table. Empty on the row that describes the table itself.",
  column_name = "Name of the column. Empty on the row that describes the table itself.",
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
# `schema`: the attached database the objects are in (one name, quoted as one identifier: "eqao", never "eqao.main"); none for the default.
comment_catalog <- function(con, dictionary, schema = NULL) {
  prefix <- if (is.null(schema)) "" else str_c(sql_name(schema), ".")
  objects <- dictionary |>
    filter(is.na(column_name), kind != "macro", !is.na(description))
  pwalk(objects, \(name, kind, description, ...) {
    DBI::dbExecute(
      con,
      str_c(
        "comment on ",
        kind,
        " ",
        prefix,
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
        prefix,
        sql_name(name),
        ".",
        sql_name(column_name),
        " is ",
        sql_text(column_description)
      )
    )
  })
}
