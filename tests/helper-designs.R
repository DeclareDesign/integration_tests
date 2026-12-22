library(DeclareDesign)
library(dplyr)
library(purrr)
library(tibble)

# Designs with every assignment listed by hand ----
#
# Each entry holds a declaration, every assignment it can make (one per column
# of Z), and the probability of each. Nothing here calls randomizr to list an
# assignment or find a probability, so an error randomizr shares with a package
# that reads its declarations still shows.

every_assignment <- function(n, arms = 0:1) {
  unname(t(as.matrix(expand.grid(rep(list(arms), n), stringsAsFactors = FALSE))))
}

# Keep the assignments that can happen
design <- function(declaration, Z, prob) {
  stopifnot(isTRUE(all.equal(sum(prob), 1)))
  list(declaration = declaration, Z = Z[, prob > 0, drop = FALSE], prob = prob[prob > 0])
}

equally_likely <- function(possible) possible / sum(possible)
independent <- function(z, p) apply(z, 2, \(a) prod(ifelse(a == 1, p, 1 - p)))
treated_in <- function(z, rows) colSums(z[rows, , drop = FALSE])

z6 <- every_assignment(6)
z4 <- every_assignment(4)
three_arms <- every_assignment(6, c("T1", "T2", "T3"))
four_arms <- every_assignment(5, LETTERS[1:4])
clusters <- c(1, 2, 3, 3, 4, 4)
unit_prob <- c(0.2, 0.5, 0.8, 0.35, 0.6, 0.3)

# Five units in four arms: each count is the floor of 5 * p or one more, and
# exactly one arm misses its extra unit
four_prob <- c(0.13, 0.14, 0.35, 0.38)
four_count <- map(LETTERS[1:4], \(arm) colSums(four_arms == arm)) |> do.call(what = rbind)
four_extra <- four_count - floor(5 * four_prob)
one_misses <- colSums(four_extra == 1) == 3 & colSums(four_extra == 0) == 1
misses <- max.col(t(four_extra == 0), ties.method = "first")
four_chance <- ifelse(one_misses, 1 - (5 * four_prob - floor(5 * four_prob))[misses], 0) /
  tabulate(misses[one_misses], 4)[misses]

designs <- list(
  complete = design(declare_ra(N = 6, m = 3), z6, equally_likely(colSums(z6) == 3)),
  complete_leftover = design(
    declare_ra(N = 6, prob = 2.01 / 6),
    z6,
    0.99 * equally_likely(colSums(z6) == 2) + 0.01 * equally_likely(colSums(z6) == 3)
  ),
  simple = design(declare_ra(N = 6, prob = 0.3, simple = TRUE), z6, independent(z6, 0.3)),
  simple_unequal = design(
    declare_ra(N = 6, prob_unit = unit_prob, simple = TRUE),
    z6,
    independent(z6, unit_prob)
  ),
  blocked = design(
    declare_ra(blocks = rep(1:2, each = 3), block_m = c(1, 2)),
    z6,
    equally_likely(treated_in(z6, 1:3) == 1 & treated_in(z6, 4:6) == 2)
  ),
  clustered = design(
    declare_ra(clusters = clusters, m = 2),
    z4[clusters, ],
    equally_likely(colSums(z4) == 2)
  ),
  simple_clustered = design(
    declare_ra(clusters = clusters, prob = 0.4, simple = TRUE),
    z4[clusters, ],
    independent(z4, 0.4)
  ),
  blocked_and_clustered = design(
    declare_ra(blocks = rep(1:2, each = 4), clusters = rep(1:4, each = 2), block_m = c(1, 1)),
    z4[rep(1:4, each = 2), ],
    equally_likely(treated_in(z4, 1:2) == 1 & treated_in(z4, 3:4) == 1)
  ),
  # Balanced assignment also holds the count over the blocks together
  balanced = design(
    declare_ra(blocks = rep(1:2, each = 3), prob = 0.5, ra_type = "balanced"),
    z6,
    equally_likely(colSums(z6) == 3 & treated_in(z6, 1:3) %in% 1:2)
  ),
  balanced_clustered = design(
    declare_ra(clusters = clusters, prob = 0.5, ra_type = "balanced"),
    z4[clusters, ],
    equally_likely(colSums(z4) == 2)
  ),
  custom = design(
    declare_ra(permutation_matrix = z6[, colSums(z6) == 3]),
    z6,
    equally_likely(colSums(z6) == 3)
  ),
  three_arms = design(
    declare_ra(N = 6, num_arms = 3),
    three_arms,
    equally_likely(colSums(three_arms == "T1") == 2 & colSums(three_arms == "T2") == 2)
  ),
  four_arms_leftover = design(
    declare_ra(N = 5, conditions = LETTERS[1:4], prob_each = four_prob),
    four_arms,
    four_chance
  )
)

arms_of <- function(d) sort(unique(c(d$Z)))
is_balanced <- function(d) inherits(d$declaration, "ra_balanced")
label_assignments <- function(Z) apply(Z, 2, paste, collapse = " ")

# Outcomes away from zero, with effects that differ across units
y0 <- c(3, 4, 7, 5, 10, 6, 8, 5)
y1 <- y0 + c(1, 3, -2, 0, 2, 5, 1, 4)

# The HC0 or CR0 variance from its formula. `z` holds the instruments, projected
# on by `x`, and is `x` itself for least squares.
sandwich_by_hand <- function(x, y, z = x, w = rep(1, length(y)), clusters = seq_along(y)) {
  first_stage <- z %*% solve(crossprod(z, w * z), crossprod(z, w * x))
  bread <- solve(crossprod(first_stage, w * first_stage))
  estimate <- drop(bread %*% crossprod(first_stage, w * y))
  scores <- rowsum(first_stage * w * drop(y - x %*% estimate), clusters)
  list(estimate = estimate, vcov = bread %*% crossprod(scores) %*% bread)
}
