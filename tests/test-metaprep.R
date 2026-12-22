# prep_fit() matches rows of estimatr's tidy() to entries of its vcov() by
# name. A comparison's variance is s1^2 / n1 + s0^2 / n0, and two comparisons
# that share a control group covary by s0^2 / n0.

dat <- tibble(
  Z = factor(rep(c("control", "a", "b"), c(3, 4, 5)), levels = c("control", "a", "b")),
  Y = c(3, 4, 8, 5, 10, 6, 8, 5, 7, 2, 9, 4),
  W = c(1, 6, 2, 9, 4, 4, 7, 3, 8, 5, 2, 6)
)

vcov_by_hand <- function(y) {
  v <- tapply(y, dat$Z, var) / table(dat$Z)
  matrix(c(v[["a"]] + v[["control"]], v[["control"]], v[["control"]], v[["b"]] + v[["control"]]), 2)
}

test_that("prep_fit() carries the shared control group's covariance", {
  prepped <- metaprep::prep_fit(lm_robust(Y ~ Z, data = dat), term = c("Zb", "Za"))
  estimates <- prepped$tidy_obj[[1]]
  vcov <- as.matrix(prepped$vcov_obj[[1]])
  means <- tapply(dat$Y, dat$Z, mean)
  expect_equal(estimates$estimate, as.vector(means[c("a", "b")] - means["control"]))
  expect_equal(estimates$term, rownames(vcov))
  expect_equal(unname(vcov), vcov_by_hand(dat$Y))
  expect_equal(estimates$std.error^2, unname(diag(vcov)))
})

test_that("prep_fit() keeps two outcomes apart", {
  prepped <- metaprep::prep_fit(lm_robust(cbind(Y, W) ~ Z, data = dat), term = c("W:Za", "W:Zb"))
  estimates <- prepped$tidy_obj[[1]]
  means <- tapply(dat$W, dat$Z, mean)
  expect_equal(estimates$estimate, as.vector(means[c("a", "b")] - means["control"]))
  expect_equal(unname(as.matrix(prepped$vcov_obj[[1]])), vcov_by_hand(dat$W))
})

test_that("prep_fit() reads the design-based estimators", {
  two <- filter(dat, Z != "b") |> mutate(Z = as.integer(Z == "a"))
  # horvitz_thompson() names its term for the condition, not the variable. A term
  # that is not in the fit selects no rows and gives no error.
  fits <- list(
    Z = difference_in_means(Y ~ Z, data = two),
    `1` = horvitz_thompson(Y ~ Z, data = two, condition_prs = declare_ra(N = 7, m = 4))
  )
  for (term in names(fits)) {
    prepped <- metaprep::prep_fit(fits[[term]], term = term)
    expect_equal(prepped$tidy_obj[[1]]$std.error, tidy(fits[[term]])$std.error)
    expect_equal(prepped$tidy_obj[[1]]$std.error^2, c(prepped$vcov_obj[[1]]))
  }
})
