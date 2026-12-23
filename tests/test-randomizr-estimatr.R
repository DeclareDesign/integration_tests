# horvitz_thompson() reads the class, probabilities, blocks, clusters, and
# formula of a declaration. Its estimate and variance are the ones we get, at
# every assignment, from our own list of the design's assignments.

# Each unit (or cluster) has two outcomes, one per condition. `seen` says which
# are seen in each assignment, and s gives them the sign they have in the
# estimate. Two outcomes that are never seen together contribute s_i^2 + s_j^2
# to the variance in place of -2 * s_i * s_j, by Young's inequality.
horvitz_thompson_by_hand <- function(d, conditions, n) {
  unit <- d$declaration$clusters %||% seq_len(n)
  Z <- d$Z[!duplicated(unit), ]
  seen <- rbind(Z == conditions[2], Z == conditions[1]) * 1
  s <- c(rowsum(y1[1:n], unit), -rowsum(y0[1:n], unit))
  joint <- seen %*% (d$prob * t(seen))
  prob <- diag(joint)
  # Sums of probabilities, so exactly zero for two outcomes never seen together
  together <- joint > 0
  product <- ifelse(together, (joint - outer(prob, prob)) / (joint * outer(prob, prob)), 0)
  never_with <- rowSums(!together)
  tibble(
    estimate = colSums(seen * s / prob) / n,
    variance = apply(seen * s, 2, \(x) {
      drop(x %*% product %*% x) + sum(x^2 / prob * never_with)
    }) / n^2,
    both_arms = colSums(Z == conditions[1]) > 0 & colSums(Z == conditions[2]) > 0,
    excess = sum(outer(s, s, `+`)[!together]^2) / 2 / n^2
  )
}

test_that("estimates and variances match ours at every assignment of every design", {
  for (name in names(designs)) {
    d <- designs[[name]]
    n <- nrow(d$Z)
    for (treatment in arms_of(d)[-1]) {
      conditions <- c(arms_of(d)[1], treatment)
      label <- paste(name, treatment)
      by_hand <- horvitz_thompson_by_hand(d, conditions, n)

      # Our own answers are right on average: unbiased, with a variance too
      # large by exactly the cost of the outcomes never seen together
      ate <- mean(y1[1:n] - y0[1:n])
      true_variance <- sum(d$prob * (by_hand$estimate - ate)^2)
      expect_equal(sum(d$prob * by_hand$estimate), ate, label = paste(label, "mean by hand"))
      expect_equal(
        sum(d$prob * by_hand$variance), true_variance + by_hand$excess[1],
        label = paste(label, "variance by hand")
      )

      # A negative variance, or an empty arm, is reported as NA with a warning
      fits <- map(seq_along(d$prob), \(i) {
        dat <- tibble(Z = d$Z[, i], Y = ifelse(Z == treatment, y1[1:n], y0[1:n]))
        fit <- suppressWarnings(horvitz_thompson(
          Y ~ Z, data = dat, condition_prs = d$declaration,
          condition1 = conditions[1], condition2 = conditions[2]
        ))
        tibble(estimate = unname(fit$coefficients), variance = unname(fit$std.error)^2)
      }) |> list_rbind()
      reported <- by_hand$both_arms & by_hand$variance > 0
      expect_gt(sum(reported), 0, label = paste(label, "standard errors to compare"))
      expect_equal(fits$estimate, by_hand$estimate, label = paste(label, "estimates"))
      expect_equal(
        fits$variance, ifelse(reported, by_hand$variance, NA),
        label = paste(label, "variances")
      )
    }
  }
})

test_that("two units rarely treated together are not taken for two that never are", {
  p <- 5e-7
  z2 <- every_assignment(2)
  d <- design(declare_ra(N = 2, prob = p, simple = TRUE), z2, independent(z2, p))
  by_hand <- horvitz_thompson_by_hand(d, 0:1, 2)

  # Under independent assignment the variance is a sum over units
  bernoulli <- apply(d$Z, 2, \(z) sum(ifelse(z == 1, y1[1:2] / p, y0[1:2] / (1 - p))^2)) / 4
  expect_equal(by_hand$variance, bernoulli, tolerance = 1e-9)

  variance <- map_dbl(which(by_hand$both_arms), \(i) {
    dat <- tibble(Z = d$Z[, i], Y = ifelse(Z == 1, y1[1:2], y0[1:2]))
    unname(horvitz_thompson(Y ~ Z, data = dat, condition_prs = d$declaration)$std.error)^2
  })
  expect_equal(variance, by_hand$variance[by_hand$both_arms], tolerance = 1e-9)
})
