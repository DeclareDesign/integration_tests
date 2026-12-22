# The hand-made lists are the reference for every other file.

test_that("there is a design for every class randomizr declares", {
  constructors <- ls(asNamespace("randomizr"), pattern = "^obtain_num_permutations\\.ra_")
  classes <- sub("obtain_num_permutations.", "", constructors, fixed = TRUE)
  covered <- map(designs, \(d) class(d$declaration)) |> unlist() |> unique()
  expect_gte(length(classes), 5)
  expect_setequal(setdiff(classes, covered), character(0))
})

test_that("randomizr lists the assignments we list, with the same probabilities", {
  for (name in names(designs)) {
    d <- designs[[name]]
    if (is_balanced(d) || name == "custom") next
    listed <- label_assignments(obtain_permutation_matrix(d$declaration))
    prob <- tapply(obtain_permutation_probabilities(d$declaration), listed, sum)
    expect_equal(c(prob), c(tapply(d$prob, label_assignments(d$Z), sum)), label = name)
  }
})

test_that("randomizr draws only the assignments we list, and all of the likely ones", {
  set.seed(343)
  for (name in names(designs)) {
    d <- designs[[name]]
    drawn <- replicate(1000, paste(conduct_ra(d$declaration), collapse = " "))
    listed <- label_assignments(d$Z)
    expect_true(all(drawn %in% listed), label = paste(name, "draws are listed"))
    # Missed with probability below 1e-8
    expect_true(all(listed[d$prob > 0.02] %in% drawn), label = paste(name, "likely ones drawn"))
  }
})
