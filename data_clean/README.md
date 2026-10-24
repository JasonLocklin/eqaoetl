# data_clean/: what the documents write

`01_raw.qmd` and `02_tidy.qmd` write here, one folder per flow:

* `restricted/`: the dataset built from the unsuppressed files and the student-level files. It holds student data: do not share it.
* `public/`: the dataset built from the suppressed files only. This folder can be shared by itself.

Everything in these folders is rebuilt by rendering the two documents again; delete a folder to start that flow from scratch.
Git does not track them. README.md (the top folder) describes the files.
