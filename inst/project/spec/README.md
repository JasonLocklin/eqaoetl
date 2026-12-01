# Reading and updating a school-year spec

Each file `<school_year>.yaml` tells the build documents (`_01_raw.qmd`, `_02_tidy.qmd`) how to read that year's EQAO files. The file `tidy.yaml` holds the definitions of the tidy dataset
that do not change from year to year (statistics, subgroups, the data dictionary). A year's spec does not
repeat them.

The specs are in the package eqaoetl (`system.file("spec", package = "eqaoetl")` is their folder), and an update of the package brings new ones.
This folder, `spec/`, is for your own: a file here replaces the package's file of the same name, and a school year that only this folder has is
read too. Each build report names the files of this folder it read. Delete your copy when the package has what you need.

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
* Where EQAO spells one question two ways, write the item as `{Awareof_MentalHealthSupport: aware_of_mental_health_support}`, so that the spelling does not decide the name. `docs/indicator_names.csv` lists the earlier names.

`labels` names the label set that turns the category codes into words.

You do not need to expand a family in your head. The expansion is a table in the dataset:

```r
tbl(con, "source_dictionary") |>
  filter(school_year == "2025-2026", file_id == "g3_main_1") |>
  select(source_column, eqao_text, indicator, subject, category, stat)
```

The dictionary pages of the site (`index.qmd`, `dictionary/`) show the same expansion, with the changes between years.

## Updating for a new school year

A new school year usually arrives with an update of the package. To write one yourself:

1. Copy last year's file into this folder under the new name, and change `school_year` and `file_year`. In R, from the top folder (the one with `_quarto.yml`):
   `file.copy(file.path(system.file("spec", package = "eqaoetl"), "2025-2026.yaml"), "spec/2026-2027.yaml")`.
2. From the top folder, run `Rscript spec/lint_spec.R spec/<new>.yaml <last>.yaml` (last year's spec is found in this folder, else in the package). It lists what does not fit the new year's files. The second argument adds notes
   on what differs from last year.
3. Edit only what EQAO changed: a file pattern, a column or a family, or a new code in a label set. Map a column that EQAO renamed to the same
   output name as before. A code with no label stops the document. That is what you want.
4. Where EQAO's documentation for the new year words a column differently, replace the wording in `source_text`. Add entries for new columns.
5. Render the two documents. Compare with last year in SQL: the `source_dictionary` and `label_codes` tables list every column and code of every year.

Put a change to what the tidy tables mean (a new indicator to describe, a new table column) in `tidy.yaml`, once (copy it here first, as above).
