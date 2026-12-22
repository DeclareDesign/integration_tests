# conduct_ri() enumerates a declaration's assignments and weights them. For
# every assignment that could have been observed, its p-value is the one we get
# from our own list.

# The estimate weighted by inverse assignment probabilities
difference <- function(y, z, prob, conditions) {
  arm <- map(conditions, \(condition) z == condition)
  if (!any(arm[[1]]) || !any(arm[[2]])) return(NA)
  weighted.mean(y[arm[[2]]], 1 / prob[arm[[2]], conditions[2]]) -
    weighted.mean(y[arm[[1]]], 1 / prob[arm[[1]], conditions[1]])
}

# Upper-tail p-values by hand for each comparison with the first arm. A
# comparison uses only assignments with the same units in every other arm.
p_by_hand <- function(d, observed, y) {
  arms <- as.character(arms_of(d))
  Z <- d$Z
  prob <- map(arms, \(arm) drop((Z == arm) %*% d$prob)) |> do.call(what = cbind)
  colnames(prob) <- arms
  map_dbl(arms[-1], \(arm) {
    pair <- c(arms[1], arm)
    z <- Z[, observed]
    others <- !z %in% pair
    same <- colSums(Z[others, , drop = FALSE] != z[others]) == 0 &
      apply(Z, 2, \(a) all(a[!others] %in% pair))
    estimates <- apply(Z[, same, drop = FALSE], 2, difference, y = y, prob = prob, conditions = pair)
    chance <- d$prob[same][!is.na(estimates)]
    extreme <- na.omit(estimates) >= difference(y, z, prob, pair) - 1e-9
    sum(chance[extreme]) / sum(chance)
  })
}

p_from_ri2 <- function(d, observed, y, ...) {
  dat <- data.frame(Y = y, Z = d$Z[, observed])
  suppressMessages(conduct_ri_upper(Y ~ Z, data = dat, ...))
}
conduct_ri_upper <- function(...) ri2::tidy(ri2::conduct_ri(..., p = "upper"))$p.value

test_that("p-values match the hand-made list at every observed assignment", {
  for (name in names(designs)) {
    d <- designs[[name]]
    if (is_balanced(d)) next
    y <- y0[seq_len(nrow(d$Z))]
    everyone_compared <- apply(d$Z, 2, \(z) all(arms_of(d) %in% z))
    observed <- which(everyone_compared)
    if (length(observed) == 0) next
    p <- map(observed, \(i) p_from_ri2(d, i, y, declaration = d$declaration)) |> do.call(what = rbind)
    by_hand <- map(observed, \(i) p_by_hand(d, i, y)) |> do.call(what = rbind)
    expect_equal(p, by_hand, label = name)

    # Under the sharp null, p <= alpha happens with probability at most alpha
    if (length(arms_of(d)) == 2) {
      chance <- d$prob[observed] / sum(d$prob[observed])
      size <- map_dbl(p[, 1], \(alpha) sum(chance[p[, 1] <= alpha + 1e-9]))
      expect_true(all(size <= p[, 1] + 1e-9), label = paste(name, "size"))
    }
  }
})

test_that("a balanced declaration is refused, and its assignments work as a matrix", {
  for (name in c("balanced", "balanced_clustered")) {
    d <- designs[[name]]
    y <- y0[1:6]
    expect_error(p_from_ri2(d, 1, y, declaration = d$declaration), "not implemented.*ra_balanced")
    for (i in seq_along(d$prob)) {
      expect_equal(
        p_from_ri2(d, i, y, permutation_matrix = d$Z), p_by_hand(d, i, y),
        label = paste(name, i)
      )
    }
  }
})
