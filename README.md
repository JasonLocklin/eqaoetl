# eqaoetl

eqaoetl turns the files that Ontario's Education Quality and Accountability Office (EQAO) sends a school board into a tidy,
self-documenting dataset: Parquet files and a DuckDB database, with a data dictionary site. Quarto documents build it, and
each one checks what it reads and stops on anything it cannot encode without loss.

This repository is the project itself: clone it, put your EQAO files in it and render it.

## Use

You need R 4.6 or newer, [Quarto](https://quarto.org) 1.10 or newer and git.

```
git clone https://github.com/JasonLocklin/eqaoetl EQAO
cd EQAO
```

In R, install what the project needs:

```r
install.packages("pak")
pak::local_install_deps(".")
```

Copy the EQAO files into `data_raw/`, then run `quarto render`. The datasets are written to `data/` and the
site to `_site/`. The Setup page of the rendered site (`setup.qmd`) explains each step, and the Build page shows the verdict of each document.
To update, run `git pull` and `pak::local_install_deps(".")` again. If you do not use git, `setup.qmd` says how to work from a ZIP of a release.

The project holds no EQAO data.

The province's open school data, with the same keys and column names, is in the R package
[OnSchools](https://github.com/JasonLocklin/OnSchools). `OnSchools::onschools_connect(dir = "data/restricted")` opens a dataset this project builds.

Attestation: LLMs were used in the development of this project. It is not AI-free code.

## License

MIT
