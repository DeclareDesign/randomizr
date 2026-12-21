
context("Cluster Random Assignments")
clusters <- rep(letters[1:15], times=1:15)

expect_only_one_per_cluster <- function(Z, w=1){
  expect_true(all(colSums(table(Z, clusters) != 0) == w))
}

test_that("Two Group Designs",{
  
  expect_only_one_per_cluster( cluster_ra(clusters=clusters))
  
  
  expect_only_one_per_cluster( cluster_ra(clusters=clusters, m=13) )

  
  expect_only_one_per_cluster( 
    cluster_ra(clusters=clusters, m_each = c(10, 5), 
                  conditions = c("control", "treatment"))
  )

  expect_only_one_per_cluster( cluster_ra(clusters=clusters, prob = .5) )
  expect_true(  all( cluster_ra(clusters=clusters, prob = 0) == 0 ))
  expect_only_one_per_cluster( 
    cluster_ra(clusters=clusters, prob = 1)
  )
})
test_that("Multi-arm Designs",{
  
# 
  expect_only_one_per_cluster( 
    cluster_ra(clusters=clusters, num_arms=3) 
  )

  expect_only_one_per_cluster( 
    cluster_ra(clusters=clusters, m_each=c(3, 5, 7))
  )

  expect_only_one_per_cluster( 
    cluster_ra(clusters=clusters, m_each=c(4, 4, 7), 
                conditions=c("control", "placebo", "treatment"))
  )

  expect_only_one_per_cluster( 
    cluster_ra(clusters=clusters, 
                conditions=c("control", "placebo", "treatment"))
  )

  expect_only_one_per_cluster( 
    cluster_ra(clusters=clusters, prob_each = c(.1, .2, .7))
  )
})


test_that("Two Group Designs",{
  expect_error(cluster_ra(clusters=gl(10,2), m=3, simple=TRUE))
  expect_error(cluster_ra(clusters=gl(10,2), m_each=c(3,7), simple=TRUE))
})


test_that("simple assignment",{
  clusters <- gl(100, 2)
  expect_equal(sum(cluster_ra(clusters, prob = 1, simple=TRUE)), 200)
})


test_that("_unit",{
  clusters <- rep(c("A", "B", "C"), c(2, 2, 2))
  cluster_ra(clusters = clusters, m_unit = rep(1, 6))
  expect_error(cluster_ra(clusters = clusters, m_unit = 1:6))
  cluster_ra(clusters = clusters, prob_unit = rep(0.5, 6))
  expect_error(cluster_ra(clusters = clusters, prob_unit = seq(0.1, 0.6, by = 0.1)))
})


test_that("simple clustered designs use each cluster's own prob_unit", {
  # Labels out of order and interleaved, with a value shared by two clusters, so
  # that neither the order of appearance nor the distinct values line up.
  clusters <- c("b", "a", "b", "c", "a", "c", "d")
  p <- c(.1, .5, .1, .1, .5, .1, .9)

  declaration <- declare_ra(clusters = clusters, prob_unit = p, simple = TRUE)
  expect_equal(unname(declaration$probabilities_matrix[, 2]), p)
  expect_equal(unname(cluster_ra_probabilities(clusters, prob_unit = p, simple = TRUE)[, 2]), p)
  expect_equal(cluster_rs_probabilities(clusters, prob_unit = p, simple = TRUE), p)

  set.seed(343)
  draws <- replicate(5000, conduct_ra(declaration))
  expect_true(all(abs(rowMeans(draws) - p) < .03))
  expect_true(all(draws[1, ] == draws[3, ] & draws[2, ] == draws[5, ] & draws[4, ] == draws[6, ]))
  set.seed(343)
  expect_identical(replicate(5000, cluster_ra(clusters, prob_unit = p, simple = TRUE)), draws)

  expect_equal(drop(obtain_permutation_matrix(declaration) %*%
                      obtain_permutation_probabilities(declaration)), p)
})

test_that("clusters with probability 0 or 1 are never misassigned", {
  clusters <- rep(1:4, each = 2)
  p <- rep(c(0, 1, 1, 0), each = 2)
  declaration <- declare_ra(clusters = clusters, prob_unit = p, simple = TRUE)
  expect_true(all(replicate(50, conduct_ra(declaration)) == p))
})

test_that("prob_unit may not vary within a cluster", {
  clusters <- c(1, 1, 2, 2)
  p <- c(.1, .2, .3, .3)
  message <- "`prob_unit` must be the same for all units within the same cluster"
  expect_error(declare_ra(clusters = clusters, prob_unit = p, simple = TRUE), message)
  expect_error(cluster_ra(clusters, prob_unit = p, simple = TRUE), message)
  expect_error(cluster_ra_probabilities(clusters, prob_unit = p, simple = TRUE), message)
  expect_error(declare_rs(clusters = clusters, prob_unit = p, simple = TRUE), message)
  expect_error(cluster_rs(clusters, prob_unit = p, simple = TRUE), message)
})
