# run_tests.R
# Runs every test file and stops with an error if any test fails.
# Usage, from the repository's top folder:  Rscript tests/run_tests.R

args <- commandArgs(trailingOnly = FALSE)
this <- sub("^--file=", "", args[grep("^--file=", args)])
root <- if (length(this)) normalizePath(file.path(dirname(this), "..")) else normalizePath(".")
Sys.setenv(CHILL_ROOT = root)

library(testthat)
source(file.path(root, "tests", "helper_reference.R"))
cat("Reference implementations:\n")
for (p in c("chillR", "degday")) cat("  ", p, ": ", ref_origin(p), "\n", sep = "")

res <- as.data.frame(test_dir(file.path(root, "tests"), reporter = "summary", stop_on_failure = FALSE))
cat("\nTests run: ", sum(res$nb), "  failed: ", sum(res$failed), "  errors: ", sum(res$error),
    "  skipped: ", sum(res$skipped), "\n", sep = "")
if (sum(res$failed) > 0 || any(res$error)) quit(status = 1)
