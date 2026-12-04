test_that("small positive beta parameters survive conditioning", {
  pars <- bruno:::beta_parameters(.5, 1e-20, 10, 10)
  expect_identical(pars$conditional_beta, 5e-21)
  fit <- bruno(event = rep(1, 10), mu0 = .5, tau = 1e-20, future_n = 10)
  expect_equal(sum(predict(fit)$probability), 1)
  expect_error(bruno(event = 1, mu0 = .5, tau = .Machine$double.xmin * .Machine$double.eps), "representable")
})

test_that("beta-binomial ratios are stable with very large concentration", {
  d <- bruno:::beta_binomial(20, 4e100, 6e100)
  expect_equal(d$probability, stats::dbinom(0:20, 20, .4), tolerance = 1e-12)
  d <- bruno:::beta_binomial(10, 1e-20, 1e-20)
  expect_equal(d$probability[c(1, 11)], c(.5, .5), tolerance = 1e-12)
  expect_true(all(d$probability >= 0))
})

test_that("invalid numeric shapes and duplicate column names are rejected", {
  expect_error(bruno(event = c(1, 0), mu0 = matrix(.5), tau = 2), "mu0")
  expect_error(bruno(event = 1+0i, mu0 = .5, tau = 2), "event")
  expect_error(bruno(event = 1, mu0 = .5, tau = 2, future_n = 1000001), "future_n")
  d <- data.frame(x = 1, y = 0)
  names(d) <- c("x", "x")
  expect_error(bruno(data = d, event = x, mu0 = .5, tau = 2), "unique")
})

test_that("summary records exclusions without changing original list fields", {
  fit <- bruno(event = c(1, NA, 0), mu0 = .5, tau = 2)
  expect_equal(attr(summary(fit), "case_counts"), c(total = 3, analysed = 2, excluded = 1))
  expect_output(print(summary(fit)), "excluded = 1")
})
