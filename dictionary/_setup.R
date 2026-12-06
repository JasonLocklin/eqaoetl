# What every page of the dictionary shares: the packages, the helpers of R/, and the way objects are written as tables.
# Each page sets `flow` (the dataset it describes) before it includes the pages' bodies.
library(dplyr)
library(purrr)
library(stringr)
source(rprojroot::find_root_file("R", "load.R", criterion = rprojroot::has_file("_quarto.yml")))

# The flows that have been built where EQAO_DATA points.
root <- eqao_root()
built <- \(flow) {
  status <- file.path(root, flow, "_status.txt")
  file.exists(status) && isTRUE(readLines(status, 1, warn = FALSE) == "OK")
}

# Text as Markdown that shows it unchanged: `*`, `_` and an opening `'` outside code spans are escaped, because a lone one
# (`all_students_`, a quoted `' || '`) can be read as an unclosed mark. An apostrophe (EQAO's) stays, so that it is still curled.
md_text <- function(x) {
  str_replace_all(x, "`[^`]*`|[*_]|(?<!\\w)'", \(m) if_else(str_starts(m, "`"), m, str_c("\\", m)))
}

# A pipe table. The dashes set the relative column widths. One line of text per cell.
md_table <- function(df, widths) {
  stopifnot("one width for each column" = length(widths) == ncol(df))
  table <- df |>
    mutate(across(everything(), \(x) {
      x |> str_replace_all("\\s+", " ") |> md_text() # kable() writes a | in a cell as &#124;
    })) |>
    knitr::kable(format = "pipe")
  table[2] <- str_c("|:", str_c(strrep("-", widths), collapse = "|:"), "|")
  cat(table, sep = "\n")
}

read_dictionary <- \(flow) {
  arrow::read_parquet(file.path(eqao_dir(flow, root), "dictionary.parquet"))
}

# The columns of a table, with the type letter and the description: the key columns first, in key order.
show_columns <- function(object, dictionary) {
  keys <- str_split_1(coalesce(object$key, ""), ",\\s*")
  columns <- dictionary |> filter(name == !!object$name, !is.na(column_name))
  columns |>
    arrange(
      match(column_name, keys, nomatch = length(keys) + 1L),
      column_position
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

# The values of the text columns, as the dictionary lists them (column_values: in the order of `<column>_order` where the table has it,
# else alphabetically, with one list per assessment where the lists differ). Says which text columns are not listed (names, ids, many
# values).
show_levels <- function(table, dictionary, skip = character(), min_rows = 0) {
  # personal columns are never shown, whatever their values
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
  listed <- filter(columns, !is.na(column_values))
  if (nrow(listed)) {
    tibble(
      column = str_c("`", listed$column_name, "`"),
      `values, in order` = listed$column_values
    ) |>
      md_table(c(24, 76))
    if (min_rows > 0) {
      cat("\nA value held by fewer than ", min_rows, " rows is not listed.\n", sep = "")
    }
  }
  many <- setdiff(columns$column_name, listed$column_name)
  if (length(many)) {
    cat(
      "\nNot listed (names, ids, or too many different values): ",
      str_c("`", many, "`", collapse = ", "),
      ".\n",
      sep = ""
    )
  }
  invisible()
}

# Values as one line of code spans, or `none` for an empty set.
listing <- \(x) {
  if (length(x) == 0) "`none`" else str_c("`", x, "`", collapse = ", ")
}

# `published_cells`: what the wide column headers of EQAO's files became. The indicator says what is counted, the category splits it. A
# filter picks an indicator, then one of its categories.
show_indicators <- function(con) {
  rows <- tbl(con, DBI::Id("audit", "published_cells")) |>
    distinct(
      product,
      indicator,
      assessment,
      subject,
      subgroup,
      category,
      category_order,
      from_category
    ) |>
    collect()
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
  rows <- tbl(con, "student_answers") |>
    distinct(assessment, question, response, response_order) |>
    collect()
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
