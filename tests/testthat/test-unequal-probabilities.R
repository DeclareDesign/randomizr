context("Unequal probabilities in every design")

# Crosses each design with probabilities that differ by unit, block, cluster, or
# arm. The expected probabilities are written out here, not read from the package.
# Three things must agree with them: the reported probabilities, the draws, and
# the enumerated assignments.

two <- function(p) cbind(1 - p, p)
same <- function(p, n) matrix(p, n, length(p), byrow = TRUE)
# Labels interleaved and out of order; blocks and clusters of unequal size.
bl <- c("b","a","b","c","a","c","b","a","c","b","a","c","b","a")
cl <- c("d","b","d","a","c","b","e","a","d")
clu <- match(cl, letters[1:5])
bcl <- c(3,1,4,3,2,5,1,6,4,2,5,6,7)
bcb <- c("y","x","x","y","y","x","z")[bcl]
byb <- function(v, b) unname(v[b])
P3 <- rbind(c(.2,.3,.5), c(.1,.1,.8), c(0,.5,.5), c(.6,.3,.1))
bp <- c(a = .3, b = .65, c = .1)
bpe <- rbind(a = c(.5,.3,.2), b = c(.15,.25,.6), c = c(.1,.45,.45))
xp <- c(x = .2, y = .55, z = .7)
xpe <- rbind(x = c(.5,.3,.2), y = c(.1,.2,.7), z = c(.25,.35,.4))

assignment_designs <- list(
  simple_prob = list(quote(declare_ra(N = 4, prob = .2, simple = TRUE)), two(rep(.2,4))),
  simple_unit = list(quote(declare_ra(N = 4, prob_unit = c(.2,.5,.9,.35), simple = TRUE)), two(c(.2,.5,.9,.35))),
  simple_unit01 = list(quote(declare_ra(N = 4, prob_unit = c(0,.5,1,.35), simple = TRUE)), two(c(0,.5,1,.35))),
  simple_each = list(quote(declare_ra(N = 4, prob_each = c(.5,.3,.2), simple = TRUE)), same(c(.5,.3,.2),4)),
  simple_matrix = list(quote(declare_ra(N = 4, prob_each = P3, simple = TRUE)), P3),
  complete_prob = list(quote(declare_ra(N = 7, prob = .33)), two(rep(.33,7))),
  complete_unit = list(quote(declare_ra(N = 7, prob_unit = rep(.33,7))), two(rep(.33,7))),
  complete_high = list(quote(declare_ra(N = 5, prob = .95)), two(rep(.8, 5))),
  complete_m = list(quote(declare_ra(N = 7, m = 2)), two(rep(2/7,7))),
  complete_m_each = list(quote(declare_ra(N = 7, m_each = c(1,2,4))), same(c(1,2,4)/7,7)),
  complete_each = list(quote(declare_ra(N = 7, prob_each = c(.5,.3,.2))), same(c(.5,.3,.2),7)),
  complete_each4 = list(quote(declare_ra(N = 6, prob_each = c(.1,.25,.3,.35))), same(c(.1,.25,.3,.35),6)),
  complete_each0 = list(quote(declare_ra(N = 5, prob_each = c(0,.35,.65))), same(c(0,.35,.65),5)),
  block_prob1 = list(quote(declare_ra(blocks = bl, prob = .3)), two(rep(.3,14))),
  block_unit = list(quote(declare_ra(blocks = bl, prob_unit = byb(bp, bl))), two(byb(bp, bl))),
  block_prob = list(quote(declare_ra(blocks = bl, block_prob = unname(bp))), two(byb(bp, bl))),
  block_each = list(quote(declare_ra(blocks = bl, prob_each = c(.5,.3,.2))), same(c(.5,.3,.2),14)),
  block_prob_each = list(quote(declare_ra(blocks = bl, block_prob_each = unname(bpe))), unname(bpe[bl,])),
  block_m = list(quote(declare_ra(blocks = bl, block_m = c(1,3,2))), two(byb(c(a=1/5,b=3/5,c=2/4), bl))),
  block_m_each = list(quote(declare_ra(blocks = bl, block_m_each = rbind(c(1,2,2),c(3,1,1),c(1,1,2)))),
    unname(rbind(a=c(1,2,2)/5,b=c(3,1,1)/5,c=c(1,1,2)/4)[bl,])),
  cluster_prob = list(quote(declare_ra(clusters = cl, prob = .3)), two(rep(.3,9))),
  cluster_unit = list(quote(declare_ra(clusters = cl, prob_unit = rep(.3,9))), two(rep(.3,9))),
  cluster_each = list(quote(declare_ra(clusters = cl, prob_each = c(.5,.3,.2))), same(c(.5,.3,.2),9)),
  cluster_m_each = list(quote(declare_ra(clusters = cl, m_each = c(1,1,3))), same(c(1,1,3)/5,9)),
  cluster_simple_prob = list(quote(declare_ra(clusters = cl, prob = .3, simple = TRUE)), two(rep(.3,9))),
  cluster_simple_unit = list(quote(declare_ra(clusters = cl, prob_unit = c(.1,.5,.1,.9,.35)[clu], simple = TRUE)), two(c(.1,.5,.1,.9,.35)[clu])),
  cluster_simple_each = list(quote(declare_ra(clusters = cl, prob_each = c(.5,.3,.2), simple = TRUE)), same(c(.5,.3,.2),9)),
  bc_unit = list(quote(declare_ra(blocks = bcb, clusters = bcl, prob_unit = byb(xp, bcb))), two(byb(xp, bcb))),
  bc_block_prob = list(quote(declare_ra(blocks = bcb, clusters = bcl, block_prob = unname(xp))), two(byb(xp, bcb))),
  bc_prob_each = list(quote(declare_ra(blocks = bcb, clusters = bcl, prob_each = c(.5,.3,.2))), same(c(.5,.3,.2),13)),
  bc_block_prob_each = list(quote(declare_ra(blocks = bcb, clusters = bcl, block_prob_each = unname(xpe))), unname(xpe[bcb,])),
  bal_unit = list(quote(declare_ra(prob_unit = c(.2,.5,.9,.35,.6), ra_type = "balanced")), two(c(.2,.5,.9,.35,.6))),
  bal_matrix = list(quote(declare_ra(prob_unit_each = P3)), P3),
  bal_block = list(quote(declare_ra(blocks = bl, prob_unit = seq(.1,.75,by=.05), ra_type = "balanced")), two(seq(.1,.75,by=.05))),
  bal_cluster = list(quote(declare_ra(clusters = cl, prob_unit = c(.1,.5,.1,.9,.35)[clu], ra_type = "balanced")), two(c(.1,.5,.1,.9,.35)[clu]))
)
sampling_designs <- list(
  rs_simple_unit = list(quote(declare_rs(N = 4, prob_unit = c(.2,.5,1,.35), simple = TRUE)), c(.2,.5,1,.35)),
  rs_complete = list(quote(declare_rs(N = 7, prob = .33)), rep(.33,7)),
  rs_complete_high = list(quote(declare_rs(N = 5, prob = .95)), rep(.95,5)),
  rs_strata_unit = list(quote(declare_rs(strata = bl, prob_unit = byb(bp, bl))), byb(bp, bl)),
  rs_strata_prob = list(quote(declare_rs(strata = bl, strata_prob = c(.3,.65,.9))), byb(c(a=.3,b=.65,c=.9), bl)),
  rs_strata_n = list(quote(declare_rs(strata = bl, strata_n = c(1,3,2))), byb(c(a=1/5,b=3/5,c=2/4), bl)),
  rs_cluster = list(quote(declare_rs(clusters = cl, prob = .3)), rep(.3,9)),
  rs_cluster_simple_unit = list(quote(declare_rs(clusters = cl, prob_unit = c(.1,.5,.1,.9,.35)[clu], simple = TRUE)), c(.1,.5,.1,.9,.35)[clu]),
  rs_sc_unit = list(quote(declare_rs(strata = bcb, clusters = bcl, prob_unit = byb(xp, bcb))), byb(xp, bcb)),
  rs_sc_prob = list(quote(declare_rs(strata = bcb, clusters = bcl, strata_prob = unname(xp))), byb(xp, bcb))
)

sims <- 4000

columns <- function(x) apply(x, 2, paste, collapse = " ")

expect_draws <- function(Z, conditions, truth, name) {
  frequency <- sapply(conditions, function(k) rowMeans(Z == as.character(k)))
  expect_true(all(abs(frequency - truth) <= 5 * sqrt(truth * (1 - truth) / sims) + 1e-12),
              label = paste(name, "draws match the stated probabilities"))
}

# Balanced designs have too many assignments to list; NA skips enumeration.
count_permutations <- function(declaration, name) {
  if (startsWith(name, "bal_")) NA else obtain_num_permutations(declaration)
}

for (name in names(assignment_designs)) {
  test_that(paste("assignment design:", name), {
    declaration <- eval(assignment_designs[[name]][[1]])
    truth <- assignment_designs[[name]][[2]]
    conditions <- declaration$conditions
    expect_equal(unname(declaration$probabilities_matrix), unname(truth))

    n <- count_permutations(declaration, name)
    listed <- !is.na(n) && n <= 5000
    if (listed) {
      perms <- obtain_permutation_matrix(declaration)
      weights <- obtain_permutation_probabilities(declaration)
      expect_equal(ncol(perms), n)
      expect_equal(anyDuplicated(columns(perms)), 0)
      expect_equal(sum(weights), 1)
      enumerated <- sapply(conditions, function(k) drop((perms == k) %*% weights))
      expect_equal(unname(enumerated), unname(truth))
    }

    skip_on_cran()
    set.seed(343)
    Z <- replicate(sims, as.character(conduct_ra(declaration)))
    expect_draws(Z, conditions, truth, name)
    if (listed) {
      drawn <- table(factor(columns(Z), columns(perms)))
      expect_equal(sum(drawn), sims)
      expected <- weights * sims
      common <- expected >= 5
      if (sum(common) > 1) {
        x2 <- sum((drawn[common] - expected[common])^2 / expected[common])
        expect_gt(pchisq(x2, sum(common) - 1, lower.tail = FALSE), 1e-6)
      }
    }
  })
}

for (name in names(sampling_designs)) {
  test_that(paste("sampling design:", name), {
    declaration <- eval(sampling_designs[[name]][[1]])
    truth <- sampling_designs[[name]][[2]]
    expect_equal(unname(declaration$probabilities_vector), unname(truth))
    perms <- obtain_permutation_matrix(declaration)
    expect_equal(ncol(perms), obtain_num_permutations(declaration))
    expect_equal(anyDuplicated(columns(perms)), 0)

    skip_on_cran()
    set.seed(343)
    S <- replicate(sims, as.character(draw_rs(declaration)))
    expect_draws(S, 0:1, two(truth), name)
    expect_true(all(columns(S) %in% columns(perms)))
  })
}
