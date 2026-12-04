test_that("Poisson-binomial agrees with exhaustive enumeration", {
  p <- c(.1, .4, .9, .3)
  outcomes <- as.matrix(expand.grid(rep(list(0:1), length(p))))
  w <- apply(outcomes, 1, function(y) prod(ifelse(y == 1, p, 1-p)))
  expected <- vapply(0:length(p), function(t) sum(w[rowSums(outcomes) == t]), numeric(1))
  f <- bruno:::poisson_binomial(p)
  expect_equal(f, expected, tolerance = 1e-14)
  expect_equal(f, bruno:::poisson_binomial(rev(p)))
  expect_equal(sum(f), 1)
  expect_equal(sum((0:length(p))*f), sum(p))
  expect_equal(bruno:::poisson_binomial(rep(.3, 10)), stats::dbinom(0:10, 10, .3))
  expect_equal(bruno:::poisson_binomial(c(0, 1, 1)), c(0, 0, 1, 0))
  expect_error(bruno:::poisson_binomial(c(.1, NA)), "probabilities")
})

test_that("posterior integration retains shared parameter uncertainty", {
  p <- rbind(c(.1, .1), c(.9, .9))
  d <- bruno:::poisson_binomial_mixture(p)
  expected <- (stats::dbinom(0:2, 2, .1) + stats::dbinom(0:2, 2, .9))/2
  expect_equal(d$probability, expected)
  expect_equal(sum(d$t*d$probability), sum(colMeans(p)))
  expect_gt(sum((d$t-1)^2*d$probability), .5)
  expect_equal(d, bruno:::poisson_binomial_mixture(p[, 2:1, drop = FALSE]))
  one <- bruno:::poisson_binomial_mixture(p[, 1, drop = FALSE])
  expect_equal(one$probability, c(.5, .5))
})

test_that("mixture variance follows the total variance identity", {
  p <- rbind(c(.1, .7, .4), c(.8, .2, .9), c(.4, .5, .6))
  d <- bruno:::poisson_binomial_mixture(p)
  means <- rowSums(p)
  expected <- mean(rowSums(p*(1-p))) + mean((means-mean(means))^2)
  expect_equal(sum((d$t-mean(means))^2*d$probability), expected)
})
