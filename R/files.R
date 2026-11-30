# Source files: find every EQAO file in a folder, say what each one is from its name (through the specs), choose
# the files of one flow, and read each as text. Nothing is tidied here, and a file that cannot be explained is
# reported, never skipped silently.
#   public      reads suppressed files only (release digit 1). It never opens an unsuppressed file.
#   restricted  reads unsuppressed files only (release digit 0), and reports one that holds a suppression token.
# It also holds the check that every kind of file read in one school year was read in the others.
# Needs match_files(), ignored_files() and file_rule() from spec.R, flag() from build.R, and the tidyverse.

# The tokens EQAO writes in place of a suppressed number, in English and French. An unsuppressed file has none.
SUPPRESSION_TOKENS <- c("N/R", "S. R.")

# ---- classification (by name only) -------------------------------------------------------------

# The spring year in a file name (G9_2025_... -> 2025). NA when the name has none.
spec_year_of <- function(file_name) {
  as.integer(str_match(file_name, "^[A-Za-z0-9]+_(\\d{4})_")[, 2])
}

# The specs as a list named by one of their keys: "school_year" ("2024-2025") or "file_year" ("2025").
specs_by <- function(specs, key) {
  set_names(specs, map_chr(specs, \(spec) as.character(spec[[key]])))
}

# `specs`: list of loaded specs. The result has one row per distinct file name, with its `action`.
# The action is "load" (with the id, assessment, product, release and embargo tag of its file rule), "ignored", or "error" (with the `problem`).
classify_files <- function(file_names, specs) {
  # An empty data folder still gives the classification columns.
  if (!length(file_names)) {
    return(tibble(
      file_name = character(),
      file_year = integer(),
      action = character(),
      problem = character(),
      id = character(),
      assessment = character(),
      product = character(),
      release = character(),
      embargoed = logical()
    ))
  }
  by_year <- specs_by(specs, "file_year")
  tibble(file_name = sort(unique(file_names))) |>
    mutate(
      file_year = spec_year_of(file_name),
      result = map2(file_name, file_year, \(name, year) {
        classify_one(name, by_year[[as.character(year)]], specs)
      })
    ) |>
    unnest(result)
}

# One file name -> one row of classify_files(). `spec` is the spec of the year in the name, or NULL when there is
# none. `specs` holds all specs. With them, the ignore rule of any spec can still ignore a file with no year in its name (a board's own derived student file).
classify_one <- function(file_name, spec, specs = list()) {
  not_loaded <- \(action, problem) {
    tibble(
      action = action,
      problem = problem,
      id = NA_character_,
      assessment = NA_character_,
      product = NA_character_,
      release = NA_character_,
      embargoed = NA
    )
  }
  fail <- \(why) not_loaded("error", why)
  ignored <- \() not_loaded("ignored", NA_character_)
  ignored_by <- \(one_spec) length(ignored_files(file_name, one_spec)) > 0

  if (is.null(spec)) {
    if (!is.na(spec_year_of(file_name))) {
      return(fail("no spec for the year in the file name"))
    }
    if (any(map_lgl(specs, ignored_by))) {
      return(ignored())
    }
    return(fail(
      "matches no file rule and no ignore rule (no school year in the name)"
    ))
  }
  if (ignored_by(spec)) {
    return(ignored())
  }
  matched <- match_files(file_name, spec)
  if (nrow(matched) > 1) {
    return(fail(str_c(
      "matched by several rules: ",
      str_c(matched$id, collapse = ", ")
    )))
  }
  if (nrow(matched) == 0) {
    is_french <- str_detect(file_name, "(?i)_[BP][01]F")
    return(fail(
      if (is_french) {
        "French-language file (the spec accepts English files only)"
      } else {
        "matches no file rule and no ignore rule"
      }
    ))
  }
  if (is.na(matched$release)) {
    return(fail("the release (suppressed or not) cannot be read from the name"))
  }
  tibble(
    action = "load",
    problem = NA_character_,
    id = matched$id,
    assessment = matched$assessment,
    product = matched$product,
    release = matched$release,
    embargoed = matched$embargoed
  )
}

# Which of these file names belong to the other flow (a loadable file whose release digit is not this flow's). The function finds them from the name alone,
# so a flow never opens, hashes or unzips the other flow's files.
other_flow_names <- function(file_names, specs, flow) {
  classified <- classify_files(unique(file_names), specs)
  at <- match(file_names, classified$file_name)
  classified$action[at] == "load" &
    str_sub(classified$release[at], -1) != flow_release[[flow]]
}

# The suppression digit of the file names each flow reads.
flow_release <- c(public = "1", restricted = "0")

# `classified`: from classify_files(). Returns its loadable rows with `skip`: NA for a file this flow reads,
# otherwise the reason it does not. An embargoed file is read only when no final file of that name exists.
select_for_flow <- function(classified, flow) {
  stopifnot(flow %in% names(flow_release))
  loadable <- classified |>
    filter(action == "load") |>
    mutate(suppression = str_sub(release, -1))
  finals <- loadable$file_name[!loadable$embargoed]
  # File rules ignore case, so the embargo tag and the final's name are compared without regard to case too.
  final_name <- str_remove(
    loadable$file_name,
    regex("_Embargoed", ignore_case = TRUE)
  )
  has_final <- str_to_lower(final_name) %in% str_to_lower(finals)
  loadable |>
    mutate(
      skip = case_when(
        suppression != flow_release[[flow]] ~ "other flow",
        embargoed & has_final ~ "a final file of the same name exists",
        .default = NA_character_
      )
    )
}

# ---- reading -----------------------------------------------------------------------------------

# The most bytes one file may hold: R holds a file's text as one string, and a string holds at most 2^31 - 1 bytes. EQAO's largest file so far
# is about 6 MB (observed, 2026-11-18), so a larger file is more likely not an EQAO file than one that needs streaming.
MAX_FILE_BYTES <- 2^31 - 1

# The bytes of one .csv or .csv.gz file (gzfile() reads both). The only place bytes are read, so tests can watch it.
# R's gzfile() hands back the part it could read of a truncated gzip file without a word. So for a gzip file, the function compares the size
# its trailer records with the bytes read. A damaged file, or one larger than `max_bytes` (once unzipped), stops with its name.
read_file_bytes <- function(path, max_bytes = MAX_FILE_BYTES) {
  con <- gzfile(path, "rb")
  on.exit(close(con))
  chunks <- list()
  total <- 0
  withCallingHandlers(
    repeat {
      bytes <- readBin(con, "raw", min(64 * 1024^2, max_bytes + 1))
      if (!length(bytes)) {
        break
      }
      total <- total + length(bytes)
      if (total > max_bytes) {
        stop(
          "cannot read ",
          basename(path),
          ": it holds more than ",
          format(max_bytes, big.mark = ",", scientific = FALSE),
          " bytes, the most one text can hold in R; check that it is an EQAO CSV file",
          call. = FALSE
        )
      }
      chunks[[length(chunks) + 1]] <- bytes
    },
    warning = \(w) {
      stop(
        "cannot read ",
        basename(path),
        " completely: ",
        conditionMessage(w),
        call. = FALSE
      )
    }
  )
  all_bytes <- do.call(c, chunks) %||% raw()
  size <- file.size(path)
  if (size > 4 && identical(readBin(path, "raw", 2), as.raw(c(0x1f, 0x8b)))) {
    trailer <- file(path, "rb")
    seek(trailer, size - 4)
    recorded <- sum(as.numeric(readBin(trailer, "raw", 4)) * 256^(0:3))
    close(trailer)
    if (recorded != length(all_bytes) %% 2^32) {
      stop(
        "cannot read ",
        basename(path),
        " completely: the gzip file is truncated or damaged",
        call. = FALSE
      )
    }
  }
  all_bytes
}

# Bytes -> list(text, encoding). The encoding is found from the content, never assumed: a byte-order mark,
# else valid UTF-8, else Windows-1252. A UTF-16 file (its byte-order mark, or the NUL bytes of its ASCII letters) stops with a message that says so:
# EQAO writes none, and R cannot hold a NUL byte in a string.
decode_text <- function(bytes) {
  utf16 <- length(bytes) >= 2 &&
    (all(bytes[1:2] == as.raw(c(0xff, 0xfe))) ||
      all(bytes[1:2] == as.raw(c(0xfe, 0xff))))
  if (utf16) {
    stop(
      "the file is UTF-16 (it starts with a UTF-16 byte-order mark): save it again as a UTF-8 CSV",
      call. = FALSE
    )
  }
  if (any(bytes == as.raw(0))) {
    stop(
      "the file holds NUL bytes, so it is UTF-16 or not a text file: save it again as a UTF-8 CSV",
      call. = FALSE
    )
  }
  bom <- length(bytes) >= 3 && all(bytes[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))
  if (bom) {
    bytes <- bytes[-(1:3)]
  }
  text <- rawToChar(bytes)
  if (validUTF8(text)) {
    return(list(text = text, encoding = if (bom) "utf-8-bom" else "utf-8"))
  }
  text <- iconv(text, "CP1252", "UTF-8")
  if (is.na(text)) {
    stop("bytes are neither UTF-8 nor Windows-1252", call. = FALSE)
  }
  list(text = text, encoding = "cp1252")
}

# CSV text -> a tibble of character columns, exactly as written. There is no type guessing, no NA conversion and no
# trimming. Repeated header names stay (the spec resolves them afterwards).
parse_text <- function(text) {
  # Blank lines after the last row (an export's trailing newlines) are not rows. A blank line anywhere else still is.
  text <- str_replace(text, "(\r?\n)+$", "\n")
  read_csv(
    I(text),
    col_types = cols(.default = col_character()),
    na = character(),
    trim_ws = FALSE,
    name_repair = "minimal",
    skip_empty_rows = FALSE,
    progress = FALSE
  )
}

# ---- the plan of a run ------------------------------------------------------------------------

# The school year of the spec that covers a file name. Stops unless exactly one spec does.
spec_year_for <- function(file_name, specs) {
  spec <- keep(specs, \(s) s$file_year == spec_year_of(file_name))
  if (length(spec) != 1) {
    stop("no single spec for ", file_name, call. = FALSE)
  }
  spec[[1]]$school_year
}

# Checks on the plan of a run. Each returns findings in the shape of the linter's (severity, check, where, message):
#   severity "error"    the output cannot be trusted
#   severity "warning"  look at it before using the data (a file read in other years is absent)

# A file whose published values are almost all "no number" is probably empty or misread. The threshold is a
# guess, not an EQAO rule: tune it on real data.
MAX_NO_VALUE_SHARE <- 0.95

# The release digit in a file name: G9_2025_B0E67059.csv -> "0". NA when the name has no release tag.
# The letter after it is E (English) or 1, which the 2021-2022 and some 2022-2023 names carry in its place.
name_release <- function(file_name) {
  str_match(file_name, "(?i)_[BP]([01])[E1]")[, 2]
}

# FALSE for a file rule that cannot hold a file of release `digit`. Its pattern names the one release digit it
# reads (`(?<suppression>1)`), as the rules do that tell the suppressed variant of a file from the unsuppressed.
# The other flow does not expect such a rule, because its sibling rule reads the file there.
rule_reads_release <- function(rule, spec, digit) {
  named <- str_match(file_regex(rule, spec), "\\(\\?<suppression>([01])\\)")[,
    2
  ]
  is.na(named) || is.na(digit) || named == digit
}

# The organisation level and the language in a file name: G9_2025_B0E67059.csv -> board, E; P0E -> province, E.
# The 1 of the 2022 names stands where the E is (an accepted variant of the English file). Here the two are one English file,
# so that the check below does not expect an E file of a year that has a 1 file. No data column is made from it.
# NA when the name has no release tag.
name_org_level <- function(file_name) {
  org <- str_to_upper(str_match(file_name, "(?i)_([BP])[01][A-Z1]")[, 2])
  case_when(org == "B" ~ "board", org == "P" ~ "province")
}
name_language <- function(file_name) {
  language <- str_to_upper(str_match(file_name, "(?i)_[BP][01]([A-Z1])")[, 2])
  if_else(language == "1", "E", language)
}

# 1. What the files read should hold, as the files read in other years say: every file rule (with its organisation level and language) read in one
# year is expected in every year whose spec has that rule. A level is expected apart from the other, so a year with a province file and no board file of the
# same rule is a gap. A missing file is a warning. A year with no file at all of an assessment is an error. A school year of the specs with no
# file at all, whether between two years that were read or before the first or after the last, is a warning too.
# `read`: only its `files` (file_name, id) is used, so the plan of a run can be checked before any file is read.
check_files_found <- function(read, specs) {
  by_year <- specs_by(specs, "file_year")
  found <- read$files |>
    transmute(
      file_year = as.character(spec_year_of(file_name)),
      # a rule split off another (`part_of`) stands for that rule: its files are not missing from it
      id = map2_chr(file_year, id, \(year, id) {
        pluck(file_rule(by_year[[year]], id), "part_of") %||% id
      }),
      org_level = name_org_level(file_name),
      language = name_language(file_name),
      release = name_release(file_name)
    )
  bind_rows(years_not_read(by_year, found), files_missing(by_year, found))
}

# The page speaks of school years (2024-2025), not of the spring year of the file names.
school_year_of_file_year <- function(by_year, file_year) {
  map_chr(file_year, \(year) by_year[[year]]$school_year)
}

# The school years of the specs with no file read (`found`, of check_files_found()): inside the range of the years read, and before and after it.
years_not_read <- function(by_year, found) {
  read_years <- as.integer(unique(found$file_year))
  if (!length(read_years)) {
    return(no_findings())
  }
  years <- setdiff(as.integer(names(by_year)), read_years)
  flag(
    "files_found",
    tibble(
      school_year = school_year_of_file_year(by_year, as.character(years)),
      why = if_else(
        years > min(read_years) & years < max(read_years),
        "though earlier and later years have files",
        "though its spec exists"
      )
    ),
    "{school_year}",
    "no file of this school year was read, {why}",
    "warning"
  )
}

# The file rules (with their organisation level and language) of `found` that a year read misses though its spec has them: one finding per year and
# assessment, an error when the year has no file of that assessment at all. A year with no file at all is years_not_read()'s.
files_missing <- function(by_year, found) {
  of_rule <- \(year, id, field) pluck(file_rule(by_year[[year]], id), field)
  # the release the flow reads, from the names read (NA when they are of both, as in a test of the check alone)
  digit <- unique(na.omit(found$release))
  digit <- if (length(digit) == 1) digit else NA_character_
  # not a rule the year's spec lacks, nor one that reads the other release only
  expected <- \(id, year) {
    rule <- file_rule(by_year[[year]], id)
    !is.null(rule) && rule_reads_release(rule, by_year[[year]], digit)
  }
  missing <- found |>
    distinct(id, org_level, language) |>
    crossing(file_year = unique(found$file_year)) |>
    filter(map2_lgl(id, file_year, expected)) |>
    anti_join(found, by = c("id", "org_level", "language", "file_year"))
  if (!nrow(missing)) {
    return(no_findings())
  }
  present <- found |>
    transmute(
      year_assessment = str_c(
        file_year,
        map2_chr(file_year, id, \(y, i) of_rule(y, i, "assessment"))
      )
    )
  holes <- missing |>
    mutate(
      assessment = map2_chr(file_year, id, \(y, i) of_rule(y, i, "assessment")),
      what = str_c(
        assessment,
        " ",
        map2_chr(file_year, id, \(y, i) of_rule(y, i, "product")),
        " (file rule ",
        id,
        "; ",
        org_level,
        ", ",
        language,
        ")"
      )
    ) |>
    summarise(
      ids = str_c(what, collapse = ", "),
      n = n(),
      .by = c(file_year, assessment)
    ) |>
    mutate(
      where = str_c(
        school_year_of_file_year(by_year, file_year),
        " ",
        assessment
      ),
      whole = !str_c(file_year, assessment) %in% present$year_assessment
    )
  bind_rows(
    flag(
      "files_found",
      filter(holes, whole),
      "{where}",
      "no file of this assessment was read, but other years have {n} ({ids})"
    ),
    flag(
      "files_found",
      filter(holes, !whole),
      "{where}",
      "{n} file(s) read in other years are missing: {ids}",
      "warning"
    )
  )
}
