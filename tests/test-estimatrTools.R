# estimatrTools reads randomizr's declarations and refits estimatr's estimators.

test_that("wild_bootstrap() takes the clusters from the declaration", {
  # One coin per cluster, so the number of sequences of flips counts the clusters
  units <- c(complete = 6, clustered = 4, balanced_clustered = 4)
  for (name in names(units)) {
    d <- designs[[name]]
    dat <- tibble(Z = d$Z[, 1], Y = y0[1:6])
    # Finite standard errors need both arms
    boot <- estimatrTools::wild_bootstrap(
      Y ~ Z, data = dat, estimator = horvitz_thompson,
      condition_prs = d$declaration, times = NULL
    )
    fit <- tidy(horvitz_thompson(Y ~ Z, data = dat, condition_prs = d$declaration))
    expect_equal(boot$draws, 2^units[[name]], label = paste(name, "draws"))
    expect_equal(boot$estimate, fit$estimate, label = paste(name, "estimate"))
    expect_equal(boot$std.error, fit$std.error, label = paste(name, "standard error"))
  }
})

test_that("prep_dis() and difference_in_means() give the difference in slopes", {
  dat <- tibble(Z = rep(0:1, each = 4), X = c(1, 2, 4, 3, 2, 5, 1, 4), Y = y0)
  slope <- function(d) cov(d$X, d$Y) / var(d$X)
  fit <- difference_in_means(.dis ~ Z, data = estimatrTools::prep_dis(Y ~ Z + X, data = dat))
  by_hand <- slope(filter(dat, Z == 1)) - slope(filter(dat, Z == 0))
  expect_equal(unname(coef(fit)), by_hand)
})
