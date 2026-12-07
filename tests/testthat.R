# Runs the testthat suite of the module (from the module folder):  Rscript tests/testthat.R
library(testthat)
lib <- Sys.getenv("TS_REFLIB"); if (nzchar(lib)) .libPaths(c(lib, .libPaths()))
path <- if (dir.exists("tests/testthat")) "tests/testthat" else "testthat"
test_dir(path, stop_on_failure = TRUE)
