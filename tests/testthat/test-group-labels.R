test_that("empty character class labels are rejected", {
  expect_error(
    bruno(
      event = c(1, 0, 1, 0),
      group = c("", "", "B", "B"),
      mu0 = .5, tau = 2
    ),
    "empty predictive-class labels"
  )
})


test_that("empty factor class labels are rejected", {
  expect_error(
    bruno(
      event = c(1, 0, 1, 0),
      group = factor(c("", "", "B", "B")),
      mu0 = .5, tau = 2
    ),
    "empty predictive-class labels"
  )
})


test_that("empty class labels in data frames are rejected", {
  d <- data.frame(
    event = c(1, 0, 1, 0),
    group = c("", "", "B", "B")
  )

  expect_error(
    bruno(
      data = d, event = event, group = group,
      mu0 = .5, tau = 2
    ),
    "empty predictive-class labels"
  )
})


test_that("missing class labels retain their existing behaviour", {
  fit <- bruno(
    event = c(1, 0, 1, 1),
    group = c("A", NA, "B", "B"),
    mu0 = .5, tau = 2, future_n = 10
  )

  expect_equal(fit$n_total, 4)
  expect_equal(fit$n_analyzed, 3)
  expect_equal(fit$n_excluded, 1)
  expect_named(fit$results, c("A", "B"))
  expect_equal(
    fit$events$included,
    c(TRUE, FALSE, TRUE, TRUE)
  )

  cmp <- bruno_compare(fit, group = "B")
  expect_s3_class(cmp, "bruno_comparison")
  expect_equal(cmp$plug_in_probability, 1)
  expect_equal(
    sum(cmp$distribution$beta_binomial), 1
  )
})


test_that("unused empty factor levels do not invalidate classes", {
  fit <- bruno(
    event = c(1, 0, 1, 0),
    group = factor(
      c("A", "A", "B", "B"),
      levels = c("", "A", "B")
    ),
    mu0 = .5, tau = 2
  )

  expect_named(fit$results, c("A", "B"))
  expect_equal(fit$n_analyzed, 4)
})


test_that("numeric class labels remain supported", {
  fit <- bruno(
    event = c(1, 0, 1, 1),
    group = c(1, 1, 2, 2),
    mu0 = .5, tau = 2, future_n = 10
  )

  expect_named(fit$results, c("1", "2"))
  expect_s3_class(
    bruno_compare(fit, group = "2"),
    "bruno_comparison"
  )
})
