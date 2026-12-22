# Usage: Rscript tests/testthat.R   (from the project root)
suppressPackageStartupMessages({
  library(tidyverse)
  library(testthat)
  library(rvest)
  library(readxl)
})
walk(c("R/names.R", "R/parse.R", "R/identity.R"), source)
test_dir("tests/testthat", env = globalenv(), stop_on_failure = TRUE)
