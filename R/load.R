# Loads the helpers of this folder: the documents call `source("R/load.R")` (`source("../R/load.R")` from a folder below this one),
# after they load their own packages. Every R file here is a helper except this one and the two render scripts.
suppressPackageStartupMessages({
  library(tidyverse)
  library(OnSchools) # the helpers eqaoetl shares with Ontario's open school data
  library(dbplyr)
  library(yaml)
})
local({
  files <- list.files(
    file.path(
      rprojroot::find_root(rprojroot::has_file("_quarto.yml")),
      "R"
    ),
    "\\.R$",
    full.names = TRUE
  )
  for (file in files[!basename(files) %in% c("load.R", "pre_render.R", "post_render.R")]) {
    source(file)
  }
})
