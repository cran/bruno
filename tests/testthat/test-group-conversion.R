test_that("numeric NA and NaN class labels remain missing", {
  fit <- bruno(event = c(1, 0, 1, 0, 1),
               group = c(1, NaN, 2, NA_real_, 2), mu0 = .5, tau = 2)
  expect_named(fit$results, c("1", "2"))
  expect_equal(fit$n_total, 5)
  expect_equal(fit$n_analyzed, 3)
  expect_equal(fit$n_excluded, 2)
  expect_identical(fit$events$group, c("1", NA_character_, "2", NA_character_, "2"))
  expect_identical(fit$events$included, c(TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_s3_class(bruno_compare(fit, group = "2"), "bruno_comparison")
})

test_that("NaN class labels remain missing in data frames", {
  d <- data.frame(e = c(1, 0, 1, 0), g = c(1, NaN, 2, 2))
  fit <- bruno(data = d, event = e, group = g, mu0 = .5, tau = 2)
  expect_named(fit$results, c("1", "2"))
  expect_equal(fit$n_analyzed, 3)
  expect_true(is.na(fit$events$group[2]))
  expect_identical(fit$events$included, c(TRUE, FALSE, TRUE, TRUE))
})

test_that("literal NaN character labels remain valid", {
  fit <- bruno(event = c(1, 0, 1), group = c("NaN", NA, "A"),
               mu0 = .5, tau = 2)
  expect_named(fit$results, c("NaN", "A"))
  expect_equal(fit$n_analyzed, 2)
  expect_s3_class(bruno_compare(fit, group = "NaN"), "bruno_comparison")
})

test_that("all missing numeric class labels are rejected", {
  expect_error(bruno(event = c(1, 0), group = c(NA_real_, NaN),
                     mu0 = .5, tau = 2), "non-missing predictive class")
})

test_that("distinct numeric class labels cannot silently merge", {
  g <- c(1, 1 + .Machine$double.eps)
  expect_length(unique(g), 2)
  if (anyDuplicated(as.character(g))) {
    expect_error(bruno(event = c(1, 0), group = g, mu0 = .5, tau = 2),
                 "identical after character conversion")
  } else {
    fit <- bruno(event = c(1, 0), group = g, mu0 = .5, tau = 2)
    expect_named(fit$results, as.character(g))
  }
})

test_that("distinct numeric data-frame labels cannot silently merge", {
  d <- data.frame(e = c(1, 0), g = c(1, 1 + .Machine$double.eps))
  expect_length(unique(d$g), 2)
  if (anyDuplicated(as.character(d$g))) {
    expect_error(bruno(data = d, event = e, group = g, mu0 = .5, tau = 2),
                 "identical after character conversion")
  } else {
    fit <- bruno(data = d, event = e, group = g, mu0 = .5, tau = 2)
    expect_named(fit$results, as.character(d$g))
  }
})
