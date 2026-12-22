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
