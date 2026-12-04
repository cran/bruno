test_that("comparison moments agree with analytical identities", {
  fit <- bruno(event = c(rep(1, 70), rep(0, 30)), mu0 = .5, tau = 2, future_n = 100)
  a <- 71; b <- 31; k <- a+b; q <- a/k; m <- 100
  cmp <- bruno_compare(fit)
  expect_s3_class(cmp, "bruno_comparison")
  expect_equal(sum(cmp$distribution$beta_binomial), 1)
  expect_equal(sum(cmp$distribution$binomial), 1)
  expect_equal(cmp$statistics$mean, c(m*q, 70))
  expect_equal(cmp$statistics$variance, c(m*q*(1-q)*(k+m)/(k+1), 21))
  matched <- bruno_compare(fit, plug_in = "conditional", observed_count = 73)
  expect_equal(matched$statistics$mean, rep(m*q, 2))
  expect_equal(diff(rev(matched$statistics$variance)), m*(m-1)*q*(1-q)/(k+1))
  expect_equal(matched$statistics$observed_probability,
               unname(unlist(matched$distribution[74, -1])))
  one <- bruno_compare(fit, future_n = 1, plug_in = "conditional")
  expect_equal(one$distribution$binomial, one$distribution$beta_binomial)
  expect_equal(summary(cmp), cmp$statistics)
  expect_error(bruno_compare(fit, observed_count = 101), "observed_count")
  expect_error(bruno_compare(fit, level = 1), "level")
})

test_that("comparison handles zero and one observed proportions", {
  for (p in 0:1) {
    fit <- bruno(event = rep(p, 5), mu0 = .5, tau = 2, future_n = 5)
    cmp <- bruno_compare(fit, observed_count = 5*(1-p))
    expect_equal(cmp$statistics$variance[2], 0)
    expect_equal(cmp$statistics$observed_probability[2], 0)
    expect_equal(cmp$statistics$lower[2], 5*p)
    expect_equal(cmp$statistics$upper[2], 5*p)
  }
})

test_that("grouped comparisons select an explicit predictive class", {
  fit <- bruno(event = c(0, 1, 1, 1), group = c("a", "a", "b", "b"),
               mu0 = .5, tau = 2, future_n = 5)
  expect_error(bruno_compare(fit), "group")
  cmp <- bruno_compare(fit, group = "b")
  expect_equal(cmp$plug_in_probability, 1)
  expect_equal(cmp$distribution$beta_binomial, fit$results$b$predictive$probability)
})
