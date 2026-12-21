context("Enumerating simple designs")

columns <- function(perms) apply(perms, 2, paste, collapse = " ")

# Lists every assignment and its probability without using the package.
# prob_mat has one row per unit (or cluster) and one column per condition.
brute_force <- function(prob_mat, conditions) {
  arms <- expand.grid(rep(list(seq_along(conditions)), nrow(prob_mat)))
  probs <- apply(arms, 1, function(a) prod(prob_mat[cbind(seq_along(a), a)]))
  names(probs) <- apply(arms, 1, function(a) paste(conditions[a], collapse = " "))
  probs <- probs[probs > 0]
  probs[order(names(probs))]
}

listed <- function(declaration, units = TRUE) {
  probs <- obtain_permutation_probabilities(declaration)
  names(probs) <- columns(obtain_permutation_matrix(declaration)[units, , drop = FALSE])
  probs[order(names(probs))]
}

expect_enumerated <- function(declaration, prob_mat, units = TRUE) {
  truth <- brute_force(prob_mat, declaration$conditions)
  expect_equal(listed(declaration, units), truth)
  expect_equal(obtain_num_permutations(declaration), length(truth))
}

two_arm <- function(p) cbind(1 - p, p)

test_that("simple designs are enumerated unit by unit", {
  expect_enumerated(declare_ra(N = 4, simple = TRUE), two_arm(rep(.5, 4)))
  expect_enumerated(declare_ra(N = 4, prob = .2, simple = TRUE), two_arm(rep(.2, 4)))
  expect_enumerated(declare_ra(N = 3, prob_each = c(.5, .3, .2), simple = TRUE),
                    matrix(c(.5, .3, .2), 3, 3, byrow = TRUE))
  expect_enumerated(declare_ra(N = 1, prob = .3, simple = TRUE), two_arm(.3))
})

test_that("each unit keeps its own probability", {
  p <- c(.2, .5, .9)
  declaration <- declare_ra(N = 3, prob_unit = p, simple = TRUE)
  expect_enumerated(declaration, two_arm(p))
  expect_equal(drop(obtain_permutation_matrix(declaration) %*%
                      obtain_permutation_probabilities(declaration)), p)

  prob_each <- rbind(c(.2, .3, .5), c(.1, .1, .8), c(0, .5, .5))
  expect_enumerated(declare_ra(N = 3, prob_each = prob_each, simple = TRUE), prob_each)
})

test_that("assignments that cannot occur are not listed", {
  expect_enumerated(declare_ra(N = 3, prob_unit = c(.4, 1, .5), simple = TRUE),
                    two_arm(c(.4, 1, .5)))
  expect_enumerated(declare_ra(N = 3, prob_each = c(0, .5, .5), simple = TRUE),
                    matrix(c(0, .5, .5), 3, 3, byrow = TRUE))
  certain <- declare_ra(N = 3, prob_unit = c(1, 1, 0), simple = TRUE)
  expect_equal(obtain_permutation_matrix(certain), matrix(c(1, 1, 0)))
})

test_that("simple clustered designs are enumerated cluster by cluster", {
  # Cluster labels out of order and interleaved, so that a misplaced row shows.
  clusters <- c("b", "a", "b", "c", "a", "c")
  first_of <- match(c("a", "b", "c"), clusters)

  expect_enumerated(declare_ra(clusters = clusters, simple = TRUE),
                    two_arm(rep(.5, 3)), first_of)
  declaration <- declare_ra(clusters = clusters, prob = .3, simple = TRUE)
  expect_enumerated(declaration, two_arm(rep(.3, 3)), first_of)
  expect_enumerated(declare_ra(clusters = clusters, prob_each = c(.5, .3, .2), simple = TRUE),
                    matrix(c(.5, .3, .2), 3, 3, byrow = TRUE), first_of)

  perms <- obtain_permutation_matrix(declaration)
  expect_true(all(perms[clusters == "a", ][1, ] == perms[clusters == "a", ][2, ]))
  expect_true(all(columns(replicate(200, conduct_ra(declaration))) %in% columns(perms)))
})

test_that("complete clustered designs still treat a fixed number of clusters", {
  declaration <- declare_ra(clusters = rep(1:4, each = 2))
  expect_equal(obtain_num_permutations(declaration), 6)
  expect_true(all(colSums(obtain_permutation_matrix(declaration)) == 4))
})

test_that("simple sampling designs are enumerated the same way", {
  sampled <- function(declaration, units = TRUE) {
    sort(columns(obtain_permutation_matrix(declaration)[units, , drop = FALSE]))
  }
  unequal <- declare_rs(N = 3, prob_unit = c(.4, 1, .5), simple = TRUE)
  expect_equal(sampled(unequal), names(brute_force(two_arm(c(.4, 1, .5)), 0:1)))
  expect_equal(obtain_num_permutations(unequal), 4)

  clustered <- declare_rs(clusters = c(2, 1, 2, 1), simple = TRUE)
  expect_equal(sampled(clustered, 2:1), names(brute_force(two_arm(c(.5, .5)), 0:1)))
  expect_equal(obtain_num_permutations(clustered), 4)
})
