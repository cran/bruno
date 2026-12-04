test_that("logistic input validation is independent of sampling", {
  skip_if_not_installed("rstanarm")
  d <- data.frame(event = c(0, 1, 0, 1), x = 1:4)
  expect_error(bruno_logistic(event ~ log(x), d), "transformations")
  expect_error(bruno_logistic(event ~ x, transform(d, event = 2)), "event")
  expect_error(bruno_logistic(event ~ x, transform(d, x = Inf)), "finite")
  expect_error(bruno_logistic(event ~ x, d, prior_scale = 0), "scales")
})

test_that("Stan draws are integrated into a predictive count distribution", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  d <- data.frame(event = rep(c(0, 1, 1, 0, 1, 0), 12),
                  x = rep(c(-1, -1, 0, 0, 1, 1), 12),
                  group = factor(rep(c("a", "b"), 36)))
  d$x[1] <- NA_real_
  # The mathematical tests above are deterministic; this is a backend smoke test.
  fit <- bruno_logistic(event ~ x + group, d, chains = 4, iter = 1000, seed = 164)
  expect_s3_class(fit, "bruno_logistic_fit")
  expect_equal(fit$n_excluded, 1)
  expect_true(all(c("Rhat", "n_eff") %in% colnames(summary(fit))))
  nd <- data.frame(x = c(-1, 0, 1), group = c("a", "b", "a"))
  out <- predict(fit, newdata = nd)
  expect_s3_class(out, "bruno_logistic_prediction")
  expect_equal(sum(out$distribution$probability), 1)
  expect_equal(sum(out$individual$probability), out$statistics$mean, tolerance = 1e-12)
  expect_equal(out$distribution$probability,
               predict(fit, newdata = nd[3:1, ])$distribution$probability)
  expect_equal(predict(fit, newdata = nd[1, ])$distribution$probability[2],
               out$individual$probability[1])
  expect_error(predict(fit, newdata = data.frame(x = NA, group = "a")), "non-missing")
  expect_error(predict(fit, newdata = data.frame(x = 0, group = "new")), "level")
})
