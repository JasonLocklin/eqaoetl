# data_clean/: what the documents write

The build documents write here, one folder per flow (when the environment variable `EQAO_DATA` is set, they write to the folder it names instead):

* `restricted/`: the dataset built from the unsuppressed files and the student-level files. It holds student data: do not share it.
* `public/`: the dataset built from the suppressed files only. This folder can be shared by itself.

Everything in these folders is rebuilt by rendering the site again; delete a folder to start that flow from scratch.
Git does not track them. The Setup page of the site describes the files.
