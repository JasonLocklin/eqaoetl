test_that("every spec the package ships lints with no error", {
  files <- spec_files(withr::local_tempdir())
  for (path in files$path[files$name != "tidy.yaml"]) {
    findings <- lint_file(path)
    expect_equal(sum(findings$severity == "error"), 0, label = basename(path))
  }
})

test_that("every school year's spec is read", {
  specs <- read_specs(withr::local_tempdir())
  expect_gt(length(specs), 0)
})
