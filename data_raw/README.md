# data_raw/: put the EQAO files here

Copy the files EQAO sent into this folder, **as received**: CSV files, gzipped CSV files (`.csv.gz`), or ZIPs of them, in any sub-folders.
There is no need to unzip anything. Nothing in this folder is ever changed or deleted by the documents, and git does not track it
(the files hold student data).

* The same file name found twice (two ZIPs that both hold `G9_2025_B0E67059.csv`) must hold the same bytes; otherwise stage 1 reports an error.
* A file whose name no spec recognises is reported by the checks that run first when the site is rendered, and by the raw build documents; `spec/README.md` says how to add a rule for it.
* Put in the files of every school year you want in the dataset; the years in the file names (`G9_2025_...` is school year 2024-2025) must have a spec in `spec/`.

Then, from the folder above this one: `quarto render` (the Setup page of the site says what it does).
