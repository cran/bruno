# Published sufficient statistics only; no empirical records are included.
test_that("published analytical example is reproducible", {
  fit <- bruno(event = c(rep(1, 854), rep(0, 141)),
               mu0 = .5, tau = 2, future_n = 20)
  r <- summary(fit)$results[[1L]]
  expect_equal(r$conditional_alpha, 855)
  expect_equal(r$conditional_beta, 142)
  expect_equal(round(r$next_probability, 4), .8576)
  expect_equal(round(unname(r$conditional_interval), 4), c(.8352, .8786))
  expect_equal(unname(r$predictive_interval), c(14, 20))
})
