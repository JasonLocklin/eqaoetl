# The Quarto project of the package (inst/project) copied into etl/ of a folder of your own, kept up to date, and the spec files the documents read.
# The folder: etl/ (the project), data/ (the datasets) and docs/ (the rendered site, written by quarto).
#   eqao_project("C:/EQAO")                    a new project: the documents and pages, without the specs (they are read from the package)
#   eqao_project("C:/EQAO", copy_spec = TRUE)  the same, with a copy of every spec in spec/ to edit
#   eqao_update("C:/EQAO")                     after the package was updated: the files you did not edit are replaced, an edited one gets a .new beside it

# The list of the files eqao_project() copied: their path in the project, `md5` (the file as copied, to see an edit), `shipped` (the package's
# file at the last copy or update, to see that the package changed), and the package version.
MANIFEST <- "_eqaoetl.csv"

# The files the package ships for a project: `file` (path from etl/; inst/top's are beside it, in ../) and `from` (where it is installed).
# With `spec`, also the spec files of those names (or every one, `TRUE`) as spec/<name>.
shipped_files <- function(spec = FALSE) {
  one <- function(folder, prefix) {
    template <- system.file(folder, package = "eqaoetl", mustWork = TRUE)
    files <- list.files(template, recursive = TRUE, all.files = TRUE)
    # the package cannot hold a file named .gitignore: it ships as gitignore
    tibble::tibble(
      file = str_c(prefix, sub("^gitignore$", ".gitignore", files)),
      from = file.path(template, files)
    )
  }
  # the project first: etl/ must exist before a path through it
  out <- bind_rows(one("project", ""), one("top", "../"))
  specs <- list.files(
    system.file("spec", package = "eqaoetl", mustWork = TRUE),
    full.names = TRUE
  )
  if (!isFALSE(spec)) {
    specs <- if (isTRUE(spec)) specs else specs[basename(specs) %in% spec]
    out <- bind_rows(
      out,
      tibble::tibble(file = file.path("spec", basename(specs)), from = specs)
    )
  }
  out
}

# The project folder of `path`: its etl/, or `path` itself when it is the etl/ folder (or is no project).
etl_dir <- function(path) {
  etl <- file.path(path, "etl")
  if (file.exists(file.path(etl, MANIFEST))) etl else path
}

md5 <- function(paths) unname(tools::md5sum(paths))

write_manifest <- function(path, file, md5, shipped = md5) {
  version <- as.character(utils::packageVersion("eqaoetl"))
  utils::write.csv(
    tibble::tibble(file, md5, shipped, version),
    file.path(path, MANIFEST),
    row.names = FALSE
  )
}

read_manifest <- function(path) {
  m <- utils::read.csv(file.path(path, MANIFEST), colClasses = "character")
  if (is.null(m$shipped)) {
    m$shipped <- m$md5
  } # a list written before the column existed
  m
}

#' Make an EQAO project
#'
#' Makes `path` (created if missing) with the package's Quarto project in `etl/` and a `data/` folder for the datasets. Put
#' the EQAO files in `etl/data_raw/`, then run `quarto render` in `etl/`: the site is written to `docs/` beside it. Stops before copying anything if `path` is already a project or holds any file.
#'
#' @param path The top folder of the new project.
#' @param copy_spec `TRUE` to copy every spec into `spec/` to edit; by default the documents read the package's specs.
#' @return The paths of the copied files (from `etl/`), invisibly.
#' @examples
#' path <- file.path(tempdir(), "eqao")
#' eqao_project(path)
#' list.files(file.path(path, "etl"))
#' unlink(path, recursive = TRUE)
eqao_project <- function(path = ".", copy_spec = FALSE) {
  if (file.exists(file.path(etl_dir(path), MANIFEST))) {
    stop(
      path,
      " is already an EQAO project: to bring it up to date, run eqaoetl::eqao_update(\"",
      path,
      "\")",
      call. = FALSE
    )
  }
  if (length(list.files(path, all.files = TRUE, no.. = TRUE))) {
    stop(
      "nothing was copied: ",
      path,
      " is not empty. Give a new folder, or an empty one",
      call. = FALSE
    )
  }
  files <- shipped_files(copy_spec)
  etl <- file.path(path, "etl")
  copy_into(etl, files)
  write_manifest(etl, files$file, md5(files$from))
  message(
    "EQAO project made in ",
    normalizePath(path, winslash = "/"),
    ": put the EQAO files in etl/data_raw/, then run `quarto render` in etl/."
  )
  invisible(files$file)
}

copy_into <- function(path, files) {
  targets <- file.path(path, files$file)
  for (folder in unique(dirname(targets))) {
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  }
  stopifnot(all(file.copy(files$from, targets, overwrite = TRUE)))
}

#' Bring a project up to date with the installed package
#'
#' For each file the package ships (and each spec the project copied from it): a missing file is copied, a file unchanged
#' since it was copied is replaced, and an edited file is left alone with the new version written beside it as `<file>.new`.
#'
#' @param path The top folder of the project, or its `etl/` folder.
#' @return A data frame of `file` and `action` (`added`, `replaced`, `unchanged` or `edited`), invisibly.
#' @examples
#' path <- file.path(tempdir(), "eqao")
#' eqao_project(path)
#' eqao_update(path)
#' unlink(path, recursive = TRUE)
eqao_update <- function(path = ".") {
  path <- etl_dir(path)
  if (!file.exists(file.path(path, MANIFEST))) {
    stop(
      path,
      " is not an EQAO project (no ",
      MANIFEST,
      "): make one with eqaoetl::eqao_project()",
      call. = FALSE
    )
  }
  # up to 1.0.0 the project was the top folder itself; its data/ and docs/ would land outside it
  if (basename(normalizePath(path, winslash = "/")) != "etl") {
    stop(
      path,
      " was made by an earlier eqaoetl, and nothing was changed: move everything in it into a new folder etl/ inside it, ",
      "move etl/data_clean/ to data/ beside etl/, and run eqaoetl::eqao_update() again",
      call. = FALSE
    )
  }
  old <- read_manifest(path)
  # a copied spec the user deleted stays deleted: the package's is read instead
  copied_specs <- basename(old$file[
    startsWith(old$file, "spec/") &
      endsWith(old$file, ".yaml") &
      file.exists(file.path(path, old$file))
  ])
  files <- shipped_files(if (length(copied_specs)) copied_specs else FALSE)
  target <- file.path(path, files$file)
  current <- ifelse(file.exists(target), md5(target), NA_character_)
  copied <- old$md5[match(files$file, old$file)]
  files$action <- case_when(
    is.na(current) ~ "added",
    current == md5(files$from) ~ "unchanged",
    !is.na(copied) & current == copied ~ "replaced",
    .default = "edited"
  )
  copy_into(path, filter(files, action %in% c("added", "replaced")))
  edited <- filter(files, action == "edited")
  if (nrow(edited)) {
    stopifnot(all(file.copy(
      edited$from,
      file.path(path, str_c(edited$file, ".new")),
      overwrite = TRUE
    )))
  }
  # a file the package no longer ships is named, not deleted, and stays on the list until it is deleted by hand
  gone <- old[
    !old$file %in% files$file & file.exists(file.path(path, old$file)),
  ]
  # an edited file keeps the md5 it was copied with, so the next update still sees the edit
  write_manifest(
    path,
    c(files$file, gone$file),
    c(if_else(files$action == "edited", copied, md5(files$from)), gone$md5),
    c(md5(files$from), gone$shipped)
  )
  for (action in c("added", "replaced", "edited")) {
    hit <- files$file[files$action == action]
    if (length(hit)) message(action, ": ", str_c(hit, collapse = ", "))
  }
  if (length(edited$file)) {
    message(
      "Compare each edited file with its .new, keep what you want, then delete the .new."
    )
  }
  if (nrow(gone)) {
    message(
      "No longer in the package (delete if you did not edit them): ",
      str_c(gone$file, collapse = ", ")
    )
  }
  invisible(select(files, file, action))
}

#' The package version of a project
#'
#' @param path The top folder of the project, or its `etl/` folder.
#' @return The version of eqaoetl the project was made or last updated with, or `""` when `path` is not a project.
project_version <- function(path = ".") {
  path <- etl_dir(path)
  if (!file.exists(file.path(path, MANIFEST))) {
    return("")
  }
  read_manifest(path)$version[1]
}

#' Stop when a project is older than the installed package
#'
#' Stops when a file the package ships changed (or is new) since the folder was made or last updated. The contents are
#' compared, not the version number, so a release that kept its number is caught too. A folder that is not a project is
#' not checked.
#'
#' @param path The top folder of the project, or its `etl/` folder.
#' @return `TRUE`, invisibly, when the project is up to date.
stop_if_stale <- function(path = ".") {
  path <- etl_dir(path)
  if (!file.exists(file.path(path, MANIFEST))) {
    return(invisible(TRUE))
  }
  shipped <- shipped_files()
  m <- read_manifest(path)
  had <- m$shipped[match(shipped$file, m$file)]
  if (anyNA(had) || any(had != md5(shipped$from))) {
    stop(
      "this folder was made or updated with eqaoetl ",
      project_version(path),
      ", and the installed eqaoetl ",
      as.character(utils::packageVersion("eqaoetl")),
      " ships other files: run eqaoetl::eqao_update(\"",
      normalizePath(path, winslash = "/"),
      "\") first",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' The spec files the documents read
#'
#' Every spec of the package, except where the project's `spec/` folder has a file of the same name, which wins. A school
#' year that only the project has is read too.
#'
#' @param project_spec The project's spec folder.
#' @return A data frame of `name`, `path` and `from` (`project` or `package`).
#' @examples
#' spec_files()
spec_files <- function(project_spec = "spec") {
  own <- list.files(project_spec, "\\.yaml$", full.names = TRUE)
  shipped <- list.files(
    system.file("spec", package = "eqaoetl", mustWork = TRUE),
    "\\.yaml$",
    full.names = TRUE
  )
  shipped <- shipped[!basename(shipped) %in% basename(own)]
  tibble::tibble(
    name = basename(c(own, shipped)),
    path = c(own, shipped),
    from = rep(c("project", "package"), c(length(own), length(shipped)))
  ) |>
    arrange(name)
}

#' Read the specs
#'
#' Reads every school year's spec with the year-independent definitions (`tidy.yaml`, the project's if it has one).
#'
#' @inheritParams spec_files
#' @return A list of specs, one per school year.
#' @examples
#' specs <- read_specs()
#' vapply(specs, `[[`, "", "school_year")
read_specs <- function(project_spec = "spec") {
  files <- spec_files(project_spec)
  tidy <- files$path[files$name == "tidy.yaml"]
  years <- files$path[str_detect(files$name, "^[0-9]{4}-[0-9]{4}\\.yaml$")]
  map(years, \(p) {
    spec <- read_spec(p, tidy = tidy)
    # a copy renamed for a new year but not edited would claim last year's files beside last year's own spec
    if (basename(p) != str_c(spec$school_year, ".yaml")) {
      stop(
        "the spec ",
        p,
        " says school_year ",
        spec$school_year,
        ": a spec's file name is its school year",
        call. = FALSE
      )
    }
    spec
  })
}
