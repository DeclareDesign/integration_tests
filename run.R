# Test the seams between the packages in library/ (see install.sh)
lib <- normalizePath(commandArgs(TRUE)[1])
.libPaths(c(lib, .libPaths()))

packages <- basename(readLines("packages.txt"))
installed <- vapply(packages, \(package) dirname(find.package(package)), character(1))
stopifnot("a package was not loaded from the given library" = all(installed == lib))

results <- as.data.frame(testthat::test_dir("tests", stop_on_failure = FALSE))
print(results[, c("file", "nb", "failed", "skipped", "error", "real")])
stopifnot(
  "a test failed" = !any(results$failed > 0 | results$error),
  "a test was skipped" = !any(results$skipped),
  "fewer tests ran than are written" =
    nrow(results) == sum(lengths(lapply(
      list.files("tests", "^test-", full.names = TRUE),
      \(file) grep("^test_that\\(", readLines(file))
    )))
)
