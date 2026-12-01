# data_raw/: put the EQAO files here

Copy the files EQAO sent into this folder as received. They can be CSV files, gzipped CSV files (`.csv.gz`) or ZIPs of them, in any sub-folders.
You do not need to unzip anything. The documents never change or delete anything in this folder. Git does not track it
because the files hold student data.

* If the same file name appears twice (two ZIPs that both hold `G9_2025_B0E67059.csv`), both copies must hold the same bytes. Otherwise stage 1 reports an error.
* If no spec recognises a file name, the checks that run first when the site is rendered report it, and so do the raw build documents. `spec/README.md` says how to add a rule for it.
* Put in the files of every school year you want in the dataset. Each year in a file name must have a spec in `spec/` (`G9_2025_...` is school year 2024-2025).

Then, from `etl/`, the folder above this one, run `quarto render`. The Setup page of the site says what it does.
