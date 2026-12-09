# Reading and updating a school-year spec

Each file `<school_year>.yaml` tells the build documents (`_01_raw.qmd`, `_02_tidy.qmd`) how to read that year's EQAO files. The file `tidy.yaml` holds the definitions of the tidy dataset
that do not change from year to year (statistics, subgroups, the data dictionary), and `students.yaml` the descriptions of the student tables. A year's spec does not
repeat them.

This folder holds the school-year specs and `students.yaml`. An update of the project (`git pull`) brings new ones. Your edit is your own commit: when it meets a change of ours, `git pull` names the file and the lines.
`tidy.yaml` comes with the package OnSchools. A `tidy.yaml` in this folder replaces it.

## What a spec holds, top to bottom

| Section | What it says |
|---|---|
| `files` | One rule per kind of file: a name pattern, and the assessment and product it holds. Every file must match one rule or an `ignore` rule. The product becomes the `product` column of `published_cells` and the student tables. The build never merges rows of two products. Two products are student-level and fill the student tables. These are `isd` (the `_ISD_SQ_` files) and `isd_cohort` (the `_ISD_Cohort_` files, which hold the students of that year's `isd` files a second time). Give a new student-level file whichever of the two names fits it. Analysts count students in `students` and `student_results`, which hold the `isd` records only (their dictionary pages say how to count). |
| `id_columns`, `student_fields` | The columns that identify a row, and the student-level columns, each with its output name and label set. |
| `subjects`, `windows`, `label_order`, `no_value_tokens` | Vocabularies of this year's files. |
| `label_sets` | Source code to readable label, one set per column family. |
| `columns` | For each file rule, the families of columns it holds (below). |
| `source_text` | EQAO's own wording of each source column, by file rule. |

## Reading a family

A family is a compact way to write many columns:

```yaml
template: '{stat}{variable}[_{subgroup}][_{category}][_{subject}]'
families:
  - {variable: {Students: students}, stat: [cnt, pct], category: [L4, L3], subject: [Read, Write]}
```

Every combination of the lists is one source column. This example makes `cntStudents_L4_Read`, `cntStudents_L4_Write`,
`cntStudents_L3_Read`, `pctStudents_L4_Read`, and so on. The template fills `{stat}`, `{variable}`, `{category}` and `{subject}`. It leaves out a
`[...]` part when the family does not give that field.

`variable` is either a map or a plain list.

* A map gives EQAO's name and our indicator (`Students: students`).
* In a plain list, each name becomes its own words in snake_case (`Interest_MathFavourite` becomes `interest_math_favourite`, `SQRespondents_ConfidenceMath` becomes `respondents_confidence_math`).
* Where EQAO spells one question two ways, write the item as `{Awareof_MentalHealthSupport: aware_of_mental_health_support}`, so that the spelling does not decide the name.

`labels` names the label set that turns the category codes into words.

You do not need to expand a family in your head. The expansion is a table in the dataset:

```r
tbl(con, DBI::Id("audit", "source_dictionary")) |>
  filter(school_year == "2025-2026", file_id == "g3_main_1") |>
  select(source_column, eqao_text, indicator, subject, category, stat)
```

The dictionary pages of the site (`index.qmd`, `dictionary/`) show the same expansion, with the changes between years.

## Updating for a new school year

A new school year usually arrives with an update of the project. To write one yourself:

1. Copy last year's file under the new name, and change `school_year` and `file_year`. In R, from the top folder (the one with `_quarto.yml`):
   `file.copy("spec/2025-2026.yaml", "spec/2026-2027.yaml")`.
2. Edit only what EQAO changed: a file pattern, a column or a family, or a new code in a label set. Map a column that EQAO renamed to the same
   output name as before.
3. Where EQAO's documentation for the new year words a column differently, replace the wording in `source_text`. Add entries for new columns.
4. Render the two documents. The build stops on anything the spec does not cover: a file no pattern matches, a column no rule maps, a
   code with no label, a column with no description. Its verdict names each one. Fix the spec and render again.
5. Compare with last year in SQL: the `source_dictionary` and `label_codes` tables list every column and code of every year.

Put a change to what the tidy tables mean (a new indicator to describe, a new table column) in `tidy.yaml` (or, for a student table, `students.yaml`), once: copy `tidy.yaml` here first with
`file.copy(system.file("spec", "tidy.yaml", package = "OnSchools"), "spec/tidy.yaml")`.
