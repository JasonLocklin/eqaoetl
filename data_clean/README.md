# data_clean/: what the documents write

`01_raw.qmd` and `02_tidy.qmd` write here, one folder per flow:

* `restricted/` holds the dataset built from the unsuppressed files and the student-level files. It contains student data. Do not share it.
* `public/` holds the dataset built from the suppressed files only. You can share this folder by itself.

Render the two documents again to rebuild everything in these folders. To start a flow from scratch, delete its folder first.
Git does not track these folders. The top-level README.md describes the files.
