context("Units left over when N * prob_each is not whole")

columns <- function(perms) apply(perms, 2, paste, collapse = " ")

# Every distinct assignment, listed without using the package.
brute_force <- function(N, conditions, keep) {
  all_rows <- as.matrix(expand.grid(rep(list(conditions), N), stringsAsFactors = FALSE))
  counts <- t(apply(all_rows, 1, function(z) table(factor(z, conditions))))
  sort(apply(all_rows[apply(counts, 1, keep), , drop = FALSE], 1, paste, collapse = " "))
}

expect_coherent <- function(declaration) {
  perms <- obtain_permutation_matrix(declaration)
  probs <- obtain_permutation_probabilities(declaration)
  expect_equal(anyDuplicated(columns(perms)), 0)
  expect_equal(ncol(perms), obtain_num_permutations(declaration))
  expect_equal(length(probs), ncol(perms))
  expect_true(all(probs > 1e-12))
  expect_equal(sum(probs), 1)
  for (condition in declaration$conditions) {
    expect_equal(drop((perms == condition) %*% probs),
                 unname(declaration$probabilities_matrix[, paste0("prob_", condition)]))
  }
  draws <- columns(replicate(200, as.character(conduct_ra(declaration))))
  expect_true(all(draws %in% columns(perms)))
}

test_that("two leftover units go to different arms", {
  arms <- c("T1", "T2", "T3")
  declaration <- declare_ra(N = 5, num_arms = 3)
  expect_equal(obtain_num_permutations(declaration), 90)
  expect_equal(sort(columns(obtain_permutation_matrix(declaration))),
               brute_force(5, arms, function(m) identical(sort(as.vector(m)), c(1L, 2L, 2L))))
  expect_coherent(declaration)
})

test_that("rounding in N * prob does not add an impossible assignment", {
  declaration <- declare_ra(N = 6, m = 5)
  expect_equal(obtain_num_permutations(declaration), 6)
  expect_coherent(declaration)
})

test_that("an arm with no remainder never gets a leftover unit", {
  declaration <- declare_ra(N = 2, prob_each = c(0.5, 0.25, 0.25))
  expect_equal(obtain_num_permutations(declaration), 4)
  expect_coherent(declaration)
})

test_that("listed assignments average to the stated probabilities", {
  expect_coherent(declare_ra(N = 3, prob_each = c(0.5, 0.3, 0.2)))
  expect_coherent(declare_ra(N = 6, prob_each = c(0.4, 0.3, 0.2, 0.1)))
  expect_coherent(declare_ra(blocks = rep(1:2, c(3, 4)), prob_each = c(0.5, 0.3, 0.2)))
  expect_coherent(declare_ra(clusters = rep(1:5, 1:5), num_arms = 3))
  expect_coherent(declare_ra(clusters = rep(1:6, each = 2), blocks = rep(1:2, each = 6),
                             prob_each = c(0.5, 0.3, 0.2)))
})

test_that("draws meet unequal prob_each with two or more units left over", {
  sims <- 20000
  expect_met <- function(draw, target) {
    set.seed(343)
    realized <- rowMeans(replicate(sims, tabulate(draw(), length(target)))) / sum(tabulate(draw()))
    expect_true(all(abs(realized - target) < 5 * sqrt(0.25 / sims) / 3))
  }
  p3 <- c(0.5, 0.3, 0.2)
  p4 <- c(0.4, 0.3, 0.2, 0.1)
  expect_met(function() complete_ra(3, prob_each = p3), p3)
  expect_met(function() complete_ra(6, prob_each = p4), p4)
  expect_met(function() block_ra(blocks = rep(1:4, each = 3), prob_each = p3), p3)
  expect_met(function() cluster_ra(clusters = 1:3, prob_each = p3), p3)
})

test_that("the weights give each arm its remainder as inclusion probability", {
  inclusion <- function(r) {
    left <- round(sum(r))
    w <- leftover_weights_cpp(r, left)
    sets <- combn(length(r), left)
    probs <- apply(sets, 2, function(set) prod(w[set]))
    vapply(seq_along(r), function(i) sum(probs[colSums(sets == i) > 0]), numeric(1)) / sum(probs)
  }
  for (r in list(c(0.5, 0.9, 0.6), c(0.999999, 0.5, 0.500001), c(0.1, 0.2, 0.3, 0.6, 0.8),
                 c(0.001, 0.999, 0.4, 0.6), c(0.3, 0.7, 0.9, 0.95, 0.15))) {
    expect_equal(inclusion(r), r, tolerance = 1e-9)
  }
})

test_that("an arm whose remainder is whole up to rounding is settled first", {
  for (i in 1:50) {
    chosen <- draw_leftover_cpp(c(1 - 1e-12, 0.3, 0.7, 1e-12), 2)
    expect_true(1 %in% chosen && !(4 %in% chosen))
  }
})

test_that("draws match the listed assignments when marginals do not pin the joint", {
  # Two units left over among four arms: the arm-size patterns are not fixed by
  # each arm's inclusion probability, so this checks the leftover weights.
  sims <- 20000
  p <- c(0.1, 0.25, 0.3, 0.35)
  sizes <- complete_ra_arm_sizes(6, p)
  patterns <- vapply(sizes$m_eaches, paste, character(1), collapse = " ")
  set.seed(343)
  draws <- replicate(sims, paste(tabulate(complete_ra(6, prob_each = p), 4), collapse = " "))
  realized <- vapply(patterns, function(x) mean(draws == x), numeric(1))
  expect_true(all(draws %in% patterns))
  expect_true(all(abs(realized - sizes$probs) < 5 * sqrt(0.25 / sims)))
})

test_that("a probability too small to change a count is reported as zero", {
  declaration <- declare_ra(N = 5, conditions = c("A", "B", "C"),
                            prob_each = c(1e-10, 0.4, 0.6 - 1e-10))
  expect_equal(unname(declaration$probabilities_matrix[1, ]), c(0, 0.4, 0.6), tolerance = 0)
  expect_false("A" %in% obtain_permutation_matrix(declaration))
  expect_coherent(declaration)
  expect_coherent(declare_ra(blocks = rep(1:2, c(5, 5)), conditions = c("A", "B", "C"),
                             block_prob_each = rbind(c(1e-10, 0.4, 0.6 - 1e-10),
                                                     c(0.2, 0.4, 0.4))))
  expect_identical(unname(complete_ra_probabilities(N = 5, prob_each = c(0.2, 0.5, 0.3))[1, ]),
                   c(0.2, 0.5, 0.3))
})

test_that("a small but genuine probability keeps its arm", {
  declaration <- declare_ra(N = 5, conditions = c("A", "B", "C"),
                            prob_each = c(1e-6, 0.4, 0.6 - 1e-6))
  expect_true("A" %in% obtain_permutation_matrix(declaration))
  expect_coherent(declaration)
})

test_that("roundoff cannot restore a zero-count arm", {
  for (t in c(1e-16, 1e-10, 1e-6)) {
    d <- declare_ra(N = 5, conditions = LETTERS[1:3],
                    prob_each = c(t, .4, .6 - t))
    supported <- d$probabilities_matrix[1, 1] > 0
    expect_identical(unname(supported), t == 1e-6)
    expect_identical(unname(supported), "A" %in% obtain_permutation_matrix(d))
  }
})
