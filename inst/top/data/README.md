# data/: what the documents write

The build documents of `etl/` write here, one folder per flow, unless the environment variable `EQAO_DATA` names another folder:

* `restricted/` holds the dataset built from the unsuppressed files and the student-level files. It contains student data. Do not share it.
* `public/` holds the dataset built from the suppressed files only. You can share this folder by itself.

Run `quarto render` in `etl/` again to rebuild everything in these folders. To start a flow from scratch, delete its folder first.
Git does not track these folders. The About page of the site describes the files.
