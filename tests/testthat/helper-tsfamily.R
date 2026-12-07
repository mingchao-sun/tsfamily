# Loads the module code from R/ (the .h.R files are written by jmvtools::prepare).
library(testthat)
suppressMessages({library(jmvcore); library(R6)})
root <- normalizePath(file.path(test_path(), "..", ".."))
datafile <- function(f) file.path(root, "data", f)
for (f in c(file.path(root, "R", "00jmv.R"), file.path(root, "R", "common.R"),
            list.files(file.path(root, "R"), "^engine_.*[.]R$", full.names = TRUE),
            list.files(file.path(root, "R"), "[.]h[.]R$", full.names = TRUE),
            list.files(file.path(root, "R"), "[.]b[.]R$", full.names = TRUE)))
    if (file.exists(f)) source(f)
