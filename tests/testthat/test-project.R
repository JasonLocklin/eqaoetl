test_that("a new project holds the files the package ships, and an update keeps an edited file", {
  top <- withr::local_tempdir()
  expect_message(eqao_project(top), "EQAO project made")
  path <- file.path(top, "etl")
  expect_true(file.exists(file.path(path, "_quarto.yml")))
  expect_equal(project_version(path), as.character(packageVersion("eqaoetl")))
  expect_true(stop_if_stale(path))
  write("# my edit", file.path(path, "index.qmd"), append = TRUE)
  done <- suppressMessages(eqao_update(path))
  expect_equal(done$action[done$file == "index.qmd"], "edited")
  expect_true(file.exists(file.path(path, "index.qmd.new")))
})

test_that("a folder that is not empty is refused", {
  path <- withr::local_tempdir()
  write("x", file.path(path, "notes.txt"))
  expect_error(eqao_project(path), "not empty")
  expect_error(eqao_update(path), "not an EQAO project")
})
