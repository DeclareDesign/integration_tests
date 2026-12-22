# The whole chain: fabricatr makes the data and reveals the outcomes, randomizr
# assigns, estimatr estimates, and DeclareDesign runs and diagnoses it.

chain <- function(d, assignment = declare_assignment(Z = conduct_ra(d$declaration))) {
  n <- nrow(d$Z)
  declare_model(N = n, Y_Z_0 = y0[1:n], Y_Z_1 = y1[1:n]) +
    declare_inquiry(ATE = mean(Y_Z_1 - Y_Z_0)) +
    assignment +
    declare_measurement(Y = reveal_outcomes(Y ~ Z)) +
    declare_estimator(
      Y ~ Z, .method = horvitz_thompson, condition_prs = d$declaration, inquiry = "ATE"
    )
}

test_that("every run gives the estimate its assignment implies", {
  set.seed(343)
  for (name in c("complete", "blocked", "clustered", "simple_unequal", "balanced")) {
    d <- designs[[name]]
    n <- nrow(d$Z)
    prob <- drop(d$Z %*% d$prob)
    possible <- apply(d$Z, 2, \(z) mean(z * y1[1:n] / prob - (1 - z) * y0[1:n] / (1 - prob)))
    runs <- simulate_design(chain(d), sims = 40)
    distance <- map_dbl(runs$estimate, \(estimate) min(abs(estimate - possible)))
    expect_equal(nrow(runs), 40, label = name)
    expect_lt(max(distance), 1e-8, label = name)
    expect_gt(n_distinct(round(runs$estimate, 8)), 2, label = name)
    expect_equal(unique(runs$estimand), mean(y1[1:n] - y0[1:n]), label = name)
  }
})

test_that("diagnosing one run per assignment gives the exact answers", {
  d <- designs$complete
  # One draw per assignment, in order, in place of random ones
  runs <- map(seq_along(d$prob), \(i) {
    z <- d$Z[, i]
    run_design(chain(d, declare_assignment(Z = z))) |>
      mutate(sim_ID = i)
  }) |> list_rbind()
  ate <- mean(y1[1:6] - y0[1:6])
  diagnosis <- diagnose_design(
    runs, bootstrap_sims = FALSE,
    diagnosands = declare_diagnosands(
      bias = mean(estimate - estimand),
      rmse = sqrt(mean((estimate - estimand)^2)),
      mean_variance = mean(std.error^2)
    )
  )$diagnosands_df
  # Neyman: complete assignment of three of six
  true_variance <- var(y1[1:6]) / 3 + var(y0[1:6]) / 3 - var(y1[1:6] - y0[1:6]) / 6
  expect_equal(diagnosis$bias, 0)
  expect_equal(diagnosis$rmse^2, true_variance)
  expect_equal(diagnosis$mean_variance, true_variance + sum((y1[1:6] - y0[1:6])^2) / 36)
  expect_equal(unique(runs$estimand), ate)
})

# The smallest distance from each run to a row of the list
nearest <- function(runs, possible) {
  apply(runs, 1, \(run) min(apply(abs(t(possible) - run), 2, max)))
}

test_that("the default estimator follows sampling and three arms", {
  d <- designs$three_arms
  outcomes <- cbind(T1 = y0, T2 = y1, T3 = rev(y0))
  design <- declare_model(N = 8, Y_Z_T1 = y0, Y_Z_T2 = y1, Y_Z_T3 = rev(y0)) +
    declare_inquiry(second = mean(Y_Z_T2 - Y_Z_T1), third = mean(Y_Z_T3 - Y_Z_T1)) +
    declare_sampling(S = complete_rs(N, n = 6)) +
    declare_assignment(Z = conduct_ra(d$declaration)) +
    declare_measurement(Y = reveal_outcomes(Y ~ Z)) +
    declare_estimator(Y ~ Z, term = c("ZT2", "ZT3"), inquiry = c("second", "third"))
  possible <- map(asplit(combn(8, 6), 2), \(rows) {
    means <- map(colnames(outcomes), \(arm) colSums((d$Z == arm) * outcomes[rows, arm]) / 2)
    cbind(means[[2]] - means[[1]], means[[3]] - means[[1]])
  }) |> do.call(what = rbind)

  set.seed(343)
  runs <- simulate_design(design, sims = 40)
  second <- filter(runs, term == "ZT2")
  third <- filter(runs, term == "ZT3")
  expect_equal(c(nrow(second), nrow(third)), c(40, 40))
  expect_lt(max(nearest(cbind(second$estimate, third$estimate), possible)), 1e-8)
  expect_gt(n_distinct(round(second$estimate, 8)), 10)
  expect_equal(unique(second$inquiry), "second")
  expect_equal(unique(third$inquiry), "third")
  expect_equal(unique(second$estimand), mean(y1 - y0))
  expect_equal(unique(third$estimand), 0)
})

test_that("the default estimator clusters its standard errors", {
  d <- designs$clustered
  design <- declare_model(N = 6, cluster = clusters, Y_Z_0 = y0[1:6], Y_Z_1 = y1[1:6]) +
    declare_inquiry(ATE = mean(Y_Z_1 - Y_Z_0)) +
    declare_assignment(Z = conduct_ra(d$declaration)) +
    declare_measurement(Y = reveal_outcomes(Y ~ Z)) +
    declare_estimator(Y ~ Z, clusters = cluster, se_type = "CR0", inquiry = "ATE")
  possible <- apply(d$Z, 2, \(z) {
    by_hand <- sandwich_by_hand(cbind(z, 1), ifelse(z == 1, y1[1:6], y0[1:6]), clusters = clusters)
    c(by_hand$estimate[[1]], sqrt(by_hand$vcov[1, 1]))
  }) |> t()

  set.seed(343)
  runs <- simulate_design(design, sims = 40)
  expect_equal(nrow(runs), 40)
  expect_lt(max(nearest(cbind(runs$estimate, runs$std.error), possible)), 1e-8)
  expect_gt(n_distinct(round(runs$estimate, 8)), 2)
})

test_that("conduct_ri() works as a test in a design", {
  d <- designs$complete
  design <- declare_model(N = 6, Y_Z_0 = y0[1:6], Y_Z_1 = y1[1:6]) +
    declare_assignment(Z = conduct_ra(d$declaration)) +
    declare_measurement(Y = reveal_outcomes(Y ~ Z)) +
    declare_test(Y ~ Z, .method = ri2::conduct_ri, declaration = d$declaration)
  p_by_hand <- apply(d$Z, 2, \(z) {
    y <- ifelse(z == 1, y1[1:6], y0[1:6])
    distance <- apply(d$Z, 2, \(a) abs(mean(y[a == 1]) - mean(y[a == 0])))
    mean(distance >= abs(mean(y[z == 1]) - mean(y[z == 0])) - 1e-9)
  })
  set.seed(343)
  runs <- simulate_design(design, sims = 40)
  expect_equal(nrow(runs), 40)
  expect_lt(max(nearest(cbind(runs$p.value), cbind(p_by_hand))), 1e-8)
  expect_gt(n_distinct(round(runs$p.value, 8)), 2)
})
