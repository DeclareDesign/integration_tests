# Run each package's own tests against the siblings in library/. Its own CI
# tests it against the CRAN releases of the others.
lib <- normalizePath(commandArgs(TRUE)[1])
.libPaths(c(lib, .libPaths()))
Sys.setenv(NOT_CRAN = "true")

packages <- basename(readLines("packages.txt"))
results <- parallel::mclapply(packages, mc.cores = 4, mc.preschedule = FALSE, FUN = \(package) tryCatch({
  tests <- as.data.frame(testthat::test_dir(
    file.path("sources", package, "tests/testthat"),
    package = package, load_package = "installed",
    reporter = "silent", stop_on_failure = FALSE
  ))
  cbind(package = rep(package, nrow(tests)), tests[c("file", "test", "nb", "failed", "error", "skipped", "real")])
}, error = identity))
ran <- vapply(results, \(r) is.data.frame(r) && nrow(r) > 0, logical(1))
for (i in which(!ran)) {
  reason <- if (inherits(results[[i]], "condition")) {
    conditionMessage(results[[i]])
  } else if (is.data.frame(results[[i]])) {
    "it has no tests"
  } else {
    "its worker died"
  }
  message(packages[i], " did not run: ", reason)
}
stopifnot("a suite did not run" = all(ran))
results <- do.call(rbind, results)
print(aggregate(cbind(nb, failed, error, skipped, real) ~ package, results, sum))
print(results[results$failed > 0 | results$error | results$skipped, c("package", "file", "test")])
# ri, blkvar, and interference are not on CRAN, and clubSandwich 0.7.1 dropped the methods the
# third test needs
expected_skip <- paste(results$package, results$test) %in% c(
  "randomizr matches ri package",
  "estimatr the blkvar recording is still what blkvar and randomizr produce",
  "estimatr vcovHC() keeps estimatr's bread when clubSandwich's methods are registered",
  "DesignLibrary network_experiment: make_design() builds and simulate_design() runs once"
)
stopifnot(
  "a test failed" = !any(results$failed > 0 | results$error),
  "a test was skipped" = !any(results$skipped & !expected_skip)
)
