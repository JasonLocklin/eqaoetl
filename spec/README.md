# Reading and updating a school-year spec

Each file `spec/<school_year>.yaml` tells the build documents (`_01_raw.qmd`, `_02_tidy.qmd`) how to read that year's EQAO files. The definitions of the tidy dataset
that do not change from year to year (statistics, subgroups, the data dictionary) are in `tidy.yaml`; a year's spec does not
repeat them.

## What a spec holds, top to bottom

| Section | What it says |
|---|---|
| `files` | One rule per kind of file: a name pattern, and the assessment and product it holds. Every file must match one rule or an `ignore` rule. The product becomes the `product` column of every tidy table, and rows of two products are never merged. Two products are student-level and fill the student tables: `isd` (the `_ISD_SQ_` files) and `isd_cohort` (the `_ISD_Cohort_` files, which hold the students of the `isd` files of their year a second time). Give a new student-level file one of these two names, by which of the two it is: analysts count students in `student_attempts` (`is_counted_attempt = 1`), which holds the `isd` records only. |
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

Every combination of the lists is one source column. This one makes `cntStudents_L4_Read`, `cntStudents_L4_Write`,
`cntStudents_L3_Read`, `pctStudents_L4_Read`, and so on: the template fills `{stat}`, `{variable}`, `{category}` and `{subject}`, and a
`[...]` part is left out when its field is not given. `variable` maps EQAO's name to our indicator (`Students: students`), or is a plain list of names, each of which becomes its own words in snake_case (`Interest_MathFavourite` becomes `interest_math_favourite`, `SQRespondents_ConfidenceMath` becomes `respondents_confidence_math`); where EQAO spells one question two ways, write the item as `{Awareof_MentalHealthSupport: aware_of_mental_health_support}` so that the spelling does not decide the name (`docs/indicator_names.csv` lists the earlier names); `labels`
names the label set that turns the category codes into words.

You do not need to expand a family in your head. The expansion is a table in the dataset:

```r
tbl(con, "source_dictionary") |>
  filter(school_year == "2025-2026", file_id == "g3_main_1") |>
  select(source_column, eqao_text, indicator, subject, category, stat)
```

The dictionary pages of the site (`index.qmd`, `dictionary/`) show the same, with the changes between years.

## Updating for a new school year

1. Copy last year's file to `spec/<new school year>.yaml`. Change `school_year` and `file_year`.
2. Run `Rscript spec/lint_spec.R spec/<new>.yaml spec/<last>.yaml` from the top folder (the one with `_quarto.yml`). It lists what does not fit the new year's files; the second argument adds notes
   on what differs from last year.
3. Edit only what EQAO changed: a file pattern, a column or a family, a new code in a label set. A column EQAO renamed maps to the same
   output name as before. A code with no label stops the document, which is what you want.
4. Replace the wording in `source_text` where EQAO's documentation for the new year words a column differently, and add entries for new columns.
5. Render the two documents. Compare with last year in SQL: the `source_dictionary` and `label_codes` tables list every column and code of every year.

A change to what the tidy tables mean (a new indicator to describe, a new table column) goes in `tidy.yaml`, once.
