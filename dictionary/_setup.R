# What every page of the dictionary shares: the packages, the helpers of R/dictionary.R, and the way objects are written as tables.
# Each page sets `flow` (the dataset it describes) before it includes the pages' bodies.
for (p in c(
  "DBI",
  "arrow",
  "dplyr",
  "duckdb",
  "knitr",
  "purrr",
  "stringr",
  "tibble"
)) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}
library(dplyr)
library(purrr)
library(stringr)
source(Find(
  file.exists,
  c("R/dictionary.R", file.path(strrep("../", 1:2), "R/dictionary.R"))
)) # from the project folder, dictionary/ or dictionary/tables/

# The flows that have been built where EQAO_DATA points.
root <- eqao_root()
built <- \(flow) {
  status <- file.path(root, flow, "_status.txt")
  file.exists(status) && isTRUE(readLines(status, 1, warn = FALSE) == "OK")
}

# A pipe table. The dashes set the relative column widths. One line of text per cell.
md_table <- function(df, widths) {
  stopifnot("one width for each column" = length(widths) == ncol(df))
  table <- df |>
    mutate(across(everything(), \(x) {
      x |> str_replace_all("\\s+", " ") |> str_replace_all("\\|", "\\\\|")
    })) |>
    knitr::kable(format = "pipe")
  table[2] <- str_c("|:", str_c(strrep("-", widths), collapse = "|:"), "|")
  cat(table, sep = "\n")
}

# The dictionary table of a flow.
read_dictionary <- \(flow) {
  arrow::read_parquet(file.path(eqao_dir(flow, root), "dictionary.parquet"))
}

# The columns of a table, with the type letter and the description: the key columns first, in key order. A `_na_reason` column that
# repeats the wording of an earlier one says so.
show_columns <- function(object, dictionary) {
  keys <- str_split_1(coalesce(object$key, ""), ",\\s*")
  columns <- dictionary |> filter(name == !!object$name, !is.na(column_name))
  columns <- columns |>
    arrange(
      match(column_name, keys, nomatch = length(keys) + 1L),
      column_position
    )
  reasons <- str_subset(columns$column_name, "_na_reason$")
  columns |>
    mutate(
      same_as = if_else(
        str_detect(column_name, "_na_reason$") & column_name != reasons[1],
        reasons[1],
        NA_character_
      ),
      column_description = if_else(
        !is.na(same_as),
        str_c(
          "Why `",
          str_remove(column_name, "_na_reason$"),
          "` is empty. The reasons are those of `",
          same_as,
          "`."
        ),
        column_description
      )
    ) |>
    transmute(
      column = str_c(
        "`",
        column_name,
        "`",
        if_else(column_name %in% keys, " (key)", "")
      ),
      type = type_letter(column_type),
      description = column_description
    ) |>
    md_table(c(26, 6, 68))
}

# ---- the levels of the columns ---------------------------------------------------------------------

# A text column with at most this many different values has its values listed.
LEVEL_LIMIT <- 40

# In a student table a value held by fewer rows than this is not listed: a rare value may identify a student.
STUDENT_MIN_ROWS <- 5

# The values of the text columns that have few: one row per column, the values in the order of `<column>_order` where the table has it,
# else alphabetically. A value held by fewer than `min_rows` rows is left out (the student tables, where a rare value may identify a student). Says which text columns have more values than that (names, ids, file names) and are not listed.
show_levels <- function(
  con,
  table,
  dictionary,
  skip = character(),
  min_rows = 0
) {
  # personal columns are never listed, whatever their number of values
  personal <- c(
    "eqao_yearly_student_id",
    "test_taker_id",
    "student_oen",
    "first_name",
    "last_name",
    "date_of_birth",
    "attempt_id",
    "source_file"
  )
  columns <- dictionary |>
    filter(
      name == !!table,
      !is.na(column_name),
      column_type == "VARCHAR",
      !column_name %in% c(skip, personal),
      !str_detect(
        column_name,
        "_code$|_na_reason$|_mident$|^(board|school)_name$|^org_id$"
      )
    )
  if (nrow(columns) == 0) {
    return(invisible())
  }
  quoted <- DBI::dbQuoteIdentifier(con, columns$column_name)
  # each count stops at LEVEL_LIMIT + 1 different values, so a column of ids is not counted in full
  counts <- DBI::dbGetQuery(
    con,
    str_c(
      "select ",
      str_c(
        "(select count(*) from (select distinct ",
        quoted,
        " from ",
        DBI::dbQuoteIdentifier(con, table),
        " where ",
        quoted,
        " is not null limit ",
        LEVEL_LIMIT + 1,
        ")) as c",
        seq_along(quoted),
        collapse = ", "
      )
    )
  )
  few <- columns$column_name[unlist(counts) <= LEVEL_LIMIT & unlist(counts) > 0]
  many <- columns$column_name[unlist(counts) > LEVEL_LIMIT]
  listed <- map_chr(few, \(column) {
    order_column <- str_c(column, "_order")
    q <- DBI::dbQuoteIdentifier(con, column)
    sql <- str_c(
      "select ",
      q,
      " as level from ",
      DBI::dbQuoteIdentifier(con, table),
      " where ",
      q,
      " is not null group by all having count(*) >= ",
      min_rows,
      " order by ",
      if (order_column %in% dictionary$column_name[dictionary$name == table]) {
        str_c(
          "min(",
          DBI::dbQuoteIdentifier(con, order_column),
          ") nulls last, "
        )
      },
      q
    )
    levels <- DBI::dbGetQuery(con, sql)$level
    if (column == "org_level") {
      shown_first <- c("province", "board", "school")
      levels <- c(intersect(shown_first, levels), setdiff(levels, shown_first))
    }
    if (length(levels) == 0) {
      "none held by enough rows"
    } else {
      str_c("`", levels, "`", collapse = ", ")
    }
  })
  if (length(few)) {
    tibble(column = str_c("`", few, "`"), `values, in order` = listed) |>
      md_table(c(24, 76))
  }
  if (min_rows > 0 && length(few)) {
    cat(
      "\nA value held by fewer than ",
      min_rows,
      " rows is not listed.\n",
      sep = ""
    )
  }
  if (length(many)) {
    cat(
      "\nNot listed, more than ",
      LEVEL_LIMIT,
      " different values: ",
      str_c("`", many, "`", collapse = ", "),
      ".\n",
      sep = ""
    )
  }
  invisible()
}

# `published_cells`: what the wide column headers of EQAO's files became. The indicator says what is counted, the category splits it. A filter picks
# an indicator, then one of its categories.
show_indicators <- function(con) {
  rows <- dplyr::tbl(con, "published_cells") |>
    dplyr::distinct(
      product,
      indicator,
      assessment,
      subject,
      subgroup,
      category,
      category_order,
      from_category
    ) |>
    dplyr::collect()
  listing <- \(x) {
    if (length(x) == 0) "`none`" else str_c("`", x, "`", collapse = ", ")
  }
  by_product <- rows |>
    arrange(category_order, category) |>
    summarise(
      assessments = listing(sort(unique(assessment))),
      subjects = listing(sort(unique(subject[subject != "none"]))),
      subgroups = listing(sort(unique(subgroup))),
      categories = listing(unique(category[category != "none"])),
      earlier = listing(unique(from_category[from_category != "none"])),
      .by = c(product, indicator)
    ) |>
    arrange(product, indicator) |>
    group_split(product)
  products <- map_chr(by_product, \(x) x$product[1])
  cat(
    "\nProducts: ",
    str_c(
      "[",
      products,
      "](#",
      products,
      ")",
      collapse = " · "
    ),
    "\n",
    sep = ""
  )
  walk(by_product, \(x) {
    cat("\n### ", x$product[1], "\n\n", sep = "")
    with_earlier <- any(x$earlier != "`none`")
    x |>
      transmute(
        indicator = str_c("`", indicator, "`"),
        assessments,
        subjects,
        subgroups,
        categories,
        `earlier category` = if (with_earlier) earlier else NULL
      ) |>
      md_table(
        if (with_earlier) c(18, 8, 12, 16, 28, 18) else c(20, 8, 14, 18, 40)
      )
  })
}

# `student_answers`: the questionnaire items and the answers each allows.
show_questions <- function(con) {
  rows <- dplyr::tbl(con, "student_answers") |>
    dplyr::distinct(assessment, question, response, response_order) |>
    dplyr::collect()
  listing <- \(x) str_c("`", x, "`", collapse = ", ")
  rows |>
    filter(!is.na(response)) |>
    arrange(response_order, response) |>
    summarise(
      assessments = listing(sort(unique(assessment))),
      responses = listing(unique(response)),
      .by = question
    ) |>
    arrange(question) |>
    transmute(
      question = str_c("`", question, "`"),
      assessments,
      `answers, in order` = responses
    ) |>
    md_table(c(30, 10, 60))
}

# The dataset the reference pages read: the restricted one, else the public one.
reference_flow <- \(flow = c("restricted", "public")) keep(flow, built)[1]
