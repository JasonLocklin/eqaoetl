# What every page of the dictionary shares: the packages, the helpers of R/dictionary.R, and the way objects are written as tables.
# Each page sets `flow` (the dataset it describes) before it includes the pages' bodies.
for (p in c("DBI", "arrow", "dplyr", "duckdb", "knitr", "purrr", "stringr", "tibble")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
library(dplyr)
library(purrr)
library(stringr)
source(Find(file.exists, c("R/dictionary.R", "../R/dictionary.R")))   # from the project folder or from dictionary/

# The flows that have been built where EQAO_DATA points.
root <- eqao_root()
built <- \(flow) file.exists(file.path(root, flow, "_status.txt"))

# A pipe table; the dashes set the relative column widths. One line of text per cell.
md_table <- function(df, widths) {
  table <- df |>
    mutate(across(everything(), \(x) x |> str_replace_all("\\s+", " ") |> str_replace_all("\\|", "\\\\|"))) |>
    knitr::kable(format = "pipe")
  table[2] <- str_c("|:", str_c(strrep("-", widths), collapse = "|:"), "|")
  cat(table, sep = "\n")
}

# The dictionary table of a flow.
read_dictionary <- \(flow) arrow::read_parquet(file.path(eqao_dir(flow, root), "dictionary.parquet"))

# One table or view: heading, description, key, columns (type as one letter: see the overview).
show_object <- function(object, dictionary) {
  name <- object$name
  keys <- str_split_1(coalesce(object$key, ""), ",\\s*")
  cat("\n\n## ", name, "\n\n", object$kind, "\n\n", object$description, "\n\n", sep = "")
  if (!is.na(object$key)) cat("Key: ", str_c("`", keys, "`", collapse = ", "), "\n\n", sep = "")
  dictionary |>
    filter(name == !!name, !is.na(column_name)) |>
    arrange(column_position) |>
    transmute(column = str_c("`", column_name, "`", if_else(column_name %in% keys, " (key)", "")),
              type = type_letter(column_type), description = column_description) |>
    md_table(c(26, 6, 68))
}

# The tables (or the views) of one flow, one section each. Says so when the flow has not been built.
show_flow <- function(flow, kind) {
  if (!built(flow)) {
    cat("The ", flow, " dataset is not built in `", file.path(root, flow), "`. Set `EQAO_DATA`, or render the site again (the Build page).\n", sep = "")
    return(invisible())
  }
  dictionary <- read_dictionary(flow)
  # the restricted dictionary also describes the public tables shown beside it: they are on the public pages
  objects <- dictionary |> filter(is.na(column_name), .data$kind == !!kind, is.na(.data$flow) | .data$flow %in% c(!!flow, "both"))
  objects |> select(name, description) |> mutate(description = coalesce(str_extract(description, "^.*?[.:](?=\\s|$)"), description)) |> md_table(c(28, 72))
  objects |> split(seq_len(nrow(objects))) |> walk(show_object, dictionary = dictionary)
}

# The dataset the reference pages read: the restricted one, else the public one.
reference_flow <- \(flow = c("restricted", "public")) keep(flow, built)[1]
