# check_balance() reads estimatr's glance() and randomizr's declarations.

test_that("the robust F-statistic for one covariate is its squared t-ratio", {
  dat <- tibble(Z = rep(0:1, each = 4), X_1 = c(1, 2, 4, 3, 2, 5, 1, 7))
  balance <- suppressWarnings(excheckr::check_balance(dat, Z, X_1))
  x <- cbind(1, dat$X_1)
  bread <- solve(crossprod(x))
  e <- drop(dat$Z - x %*% bread %*% crossprod(x, dat$Z))
  h <- rowSums((x %*% bread) * x)
  v <- bread %*% crossprod(x * e / sqrt(1 - h)) %*% bread
  slope <- (bread %*% crossprod(x, dat$Z))[2]
  expect_equal(unlist(balance$joint_test$F_stat, use.names = FALSE), slope^2 / v[2, 2])
})

test_that("a declaration gives the exact p-value", {
  d <- designs$complete
  dat <- tibble(X_1 = y0[1:6])
  distance <- apply(d$Z, 2, \(z) abs(mean(dat$X_1[z == 1]) - mean(dat$X_1[z == 0])))
  for (i in seq_along(d$prob)) {
    balance <- excheckr::check_balance(
      mutate(dat, Z = d$Z[, i]), Z, X_1, declaration = d$declaration
    )
    expect_equal(balance$joint_test$p_value, mean(distance >= distance[i] - 1e-9), label = i)
  }
})
