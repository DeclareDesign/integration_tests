# conduct_ri() refits estimatr's estimators at every assignment. Its p-values for
# statistics other than the difference in means are the ones from our own list.

d <- designs$complete
y <- y0[1:6]
x <- c(1, 5, 2, 8, 3, 3)

p_by_hand <- function(statistic) {
  every <- apply(d$Z, 2, statistic)
  map_dbl(every, \(observed) mean(every >= observed - 1e-9))
}
p_from_ri2 <- function(...) {
  map_dbl(seq_along(d$prob), \(i) {
    dat <- data.frame(Y = y, X = x, Z = d$Z[, i])
    ri2::tidy(ri2::conduct_ri(..., declaration = d$declaration, data = dat, p = "upper"))$p.value
  })
}

test_that("the studentized statistic is the t-ratio with separate variances", {
  t_ratio <- function(z) {
    (mean(y[z == 1]) - mean(y[z == 0])) / sqrt(var(y[z == 1]) / 3 + var(y[z == 0]) / 3)
  }
  expect_equal(p_from_ri2(Y ~ Z, studentize = TRUE), p_by_hand(t_ratio))
})

test_that("a covariate enters the regression at every assignment", {
  slope <- function(z) qr.coef(qr(cbind(z, 1, x)), y)[[1]]
  expect_equal(p_from_ri2(Y ~ Z + X), p_by_hand(slope))
})

test_that("nested models are compared by their F-statistic", {
  rss <- function(design) sum(qr.resid(qr(design), y)^2)
  f_statistic <- function(z) (rss(cbind(1, x)) - rss(cbind(1, x, z))) / (rss(cbind(1, x, z)) / 3)
  expect_equal(p_from_ri2(model_1 = Y ~ X, model_2 = Y ~ X + Z), p_by_hand(f_statistic))
})

test_that("a test function can call an estimator that reads the declaration", {
  estimate <- function(data) {
    coef(horvitz_thompson(Y ~ Z, data = data, condition_prs = d$declaration))[["Z"]]
  }
  expect_equal(
    p_from_ri2(test_function = estimate),
    p_by_hand(\(z) (sum(y[z == 1]) - sum(y[z == 0])) / 3)
  )
})
