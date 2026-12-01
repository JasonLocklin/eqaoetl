# eqaoetl

[![R-CMD-check](https://github.com/JasonLocklin/eqaoetl/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/JasonLocklin/eqaoetl/actions/workflows/R-CMD-check.yaml)

eqaoetl turns the files that Ontario's Education Quality and Accountability Office (EQAO) sends a school board into a tidy,
self-documenting dataset: Parquet files and a DuckDB database, with a data dictionary site. Quarto documents build it, and
each one checks what it reads and stops on anything it cannot encode without loss.

## Install

You need R 4.6 or newer and [Quarto](https://quarto.org) 1.10 or newer.

```r
install.packages("pak")
pak::pak("JasonLocklin/eqaoetl")
```

## Use

```r
eqaoetl::eqao_project("C:/EQAO")   # a new project folder
```

Copy the EQAO files into `etl/data_raw/`, then run `quarto render` in `etl/`. The datasets are written to `data/` and the
site to `docs/`, both beside `etl/`. The Setup page of the rendered
site (`setup.qmd`) explains each step, and the Build page shows the verdict of each document. After you update the
package, run `eqaoetl::eqao_update("C:/EQAO")`.

The package holds no EQAO data.

## License

MIT
