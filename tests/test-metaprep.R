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
  # estimatr has no glance() for several outcomes, so metaprep warns and fills in NA
  expect_warning(
    prepped <- metaprep::prep_fit(lm_robust(cbind(Y, W) ~ Z, data = dat), term = c("W:Za", "W:Zb")),
    "Could not extract glance"
  )
  expect_true(all(is.na(prepped$glance_obj[[1]])))
  estimates <- prepped$tidy_obj[[1]]
  means <- tapply(dat$W, dat$Z, mean)
  expect_equal(estimates$estimate, as.vector(means[c("a", "b")] - means["control"]))
  expect_equal(unname(as.matrix(prepped$vcov_obj[[1]])), vcov_by_hand(dat$W))
})

test_that("prep_fit() reads the design-based estimators", {
  two <- filter(dat, Z != "b") |> mutate(Z = as.integer(Z == "a"))
  fits <- list(
    difference_in_means(Y ~ Z, data = two),
    horvitz_thompson(Y ~ Z, data = two, condition_prs = declare_ra(N = 7, m = 4))
  )
  for (fit in fits) {
    prepped <- metaprep::prep_fit(fit, term = "Z")
    expect_equal(prepped$tidy_obj[[1]]$std.error, tidy(fit)$std.error)
    expect_equal(prepped$tidy_obj[[1]]$std.error^2, c(prepped$vcov_obj[[1]]))
  }
})

test_that("prep_fit() reads clustered, weighted, fixed-effects, interacted, and IV fits", {
  more <- mutate(dat,
    X_1 = c(2, 5, 1, 4, 4, 7, 3, 6, 2, 8, 5, 1), block = rep(1:3, 4),
    cluster = rep(1:6, each = 2), took = c(0, 1, 0, 1, 1, 0, 1, 1, 0, 1, 1, 0)
  )
  a <- as.numeric(more$Z == "a")
  b <- as.numeric(more$Z == "b")
  x_c <- more$X_1 - mean(more$X_1)
  arms <- c("Za", "Zb")
  cases <- list(
    clustered = list(
      fit = lm_robust(Y ~ Z, data = more, clusters = cluster, se_type = "CR0"), term = arms,
      by_hand = sandwich_by_hand(cbind(a, b, 1), more$Y, clusters = more$cluster)
    ),
    weighted_fixed_effects = list(
      fit = lm_robust(Y ~ Z, data = more, weights = W, fixed_effects = ~block, se_type = "HC0"), term = arms,
      by_hand = sandwich_by_hand(cbind(a, b, model.matrix(~ factor(block), more)), more$Y, w = more$W)
    ),
    interacted = list(
      fit = lm_lin(Y ~ Z, covariates = ~X_1, data = more, se_type = "HC0"), term = arms,
      by_hand = sandwich_by_hand(cbind(a, b, 1, x_c, a * x_c, b * x_c), more$Y)
    ),
    iv = list(
      fit = iv_robust(Y ~ took | X_1, data = more, se_type = "HC0"), term = "took",
      by_hand = sandwich_by_hand(cbind(more$took, 1), more$Y, z = cbind(more$X_1, 1))
    )
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    prepped <- metaprep::prep_fit(case$fit, term = case$term)
    kept <- seq_along(case$term)
    vcov <- as.matrix(prepped$vcov_obj[[1]])
    expect_equal(prepped$tidy_obj[[1]]$term, case$term, label = name)
    expect_equal(rownames(vcov), case$term, label = name)
    expect_equal(prepped$tidy_obj[[1]]$estimate, unname(case$by_hand$estimate[kept]), label = name)
    expect_equal(unname(vcov), unname(case$by_hand$vcov[kept, kept, drop = FALSE]), label = name)
    expect_equal(prepped$tidy_obj[[1]]$std.error^2, unname(diag(vcov)), label = name)
  }
})

test_that("prep_fit() refuses the hypothesis row of lh_robust(), which has no variance", {
  fit <- lh_robust(Y ~ Z, data = dat, linear_hypothesis = "Zb - Za = 0")
  expect_error(metaprep::prep_fit(fit, term = "Zb - Za = 0"), "do not match")
  expect_error(metaprep::prep_fit(fit, term = c("Za", "Zb - Za = 0")), "do not match")
  prepped <- metaprep::prep_fit(fit, term = c("Za", "Zb"))
  expect_equal(unname(as.matrix(prepped$vcov_obj[[1]])), vcov_by_hand(dat$Y))
})
