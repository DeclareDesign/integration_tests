# Run each package's own tests against the siblings in library/. Its own CI
# tests it against the CRAN releases of the others.
lib <- normalizePath(commandArgs(TRUE)[1])
.libPaths(c(lib, .libPaths()))
Sys.setenv(NOT_CRAN = "true")

packages <- basename(readLines("packages.txt"))
results <- parallel::mclapply(packages, mc.cores = 4, mc.preschedule = FALSE, FUN = \(package) {
  tests <- as.data.frame(testthat::test_dir(
    file.path("sources", package, "tests/testthat"),
    package = package, load_package = "installed",
    reporter = "silent", stop_on_failure = FALSE
  ))
  cbind(package = rep(package, nrow(tests)), tests[c("file", "test", "nb", "failed", "error", "skipped", "real")])
})
stopifnot("a suite did not run" = all(vapply(results, \(r) is.data.frame(r) && nrow(r) > 0, logical(1))))
results <- do.call(rbind, results)
print(aggregate(cbind(nb, failed, error, skipped, real) ~ package, results, sum))
print(results[results$failed > 0 | results$error | results$skipped, c("package", "file", "test")])
# The ri package is no longer on CRAN
expected_skip <- results$package == "randomizr" & results$test == "matches ri package"
stopifnot(
  "a test failed" = !any(results$failed > 0 | results$error),
  "a test was skipped" = !any(results$skipped & !expected_skip)
)
