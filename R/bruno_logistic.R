#' Predict Event Recurrence Conditional on Covariates
#'
#' Fit a Bayesian Bernoulli logistic regression using the optional package
#' `rstanarm`. The response is a prespecified binary event. Given each joint
#' posterior coefficient draw, future events are independent Bernoulli
#' variables and their sum has a Poisson-binomial distribution. Predictions
#' integrate these conditional count distributions over the posterior draws.
#'
#' @param formula A two-sided formula with a binary response column and
#'   at least one predictor specified as a data column, with an intercept.
#'   Main effects, interactions and
#'   factor predictors are supported. Construct transformed variables before
#'   fitting; offsets, weights and multilevel models are not supported.
#' @param data Data frame containing the event and predictors. Rows with
#'   missing values in the model variables are excluded without imputation.
#' @param prior_scale Positive standard deviation of independent zero-centred
#'   normal priors for slopes, on the supplied predictor scale (default 2.5).
#' @param intercept_scale Positive standard deviation of the zero-centred
#'   normal prior on the internally centred intercept (default 2.5).
#' @param chains Number of MCMC chains (at least two; default four).
#' @param iter Total iterations per chain, including warmup (default 2000).
#' @param seed Optional integer seed for the Stan sampler.
#' @return A `bruno_logistic_fit` object containing the underlying `stanreg`
#'   fit (`model`), the case inclusion indicator and counts, and the formula.
#'   `predict()` returns a `bruno_logistic_prediction` containing case-level
#'   posterior mean probabilities (`individual`), the integrated count PMF
#'   (`distribution`), moments and interval (`statistics`), interval level
#'   and posterior draw count. `summary()` on the fit returns the backend
#'   parameter summary, including Rhat and effective sample size; on a
#'   prediction it returns count statistics. Print and plot return their
#'   input invisibly.
#' @details Priors are not automatically rescaled; consider the substantive
#'   predictor units and standardise continuous covariates if appropriate.
#'   The intercept prior applies to the internally centred predictors in
#'   rstanarm. Predictions concern the supplied future covariate profiles;
#'   the analyst must justify their predictive relevance. Inspect the model
#'   sampling warnings and `summary(fit)` before interpreting predictions.
#'   The method is Monte Carlo integration, not an analytical marginal PMF.
#' @examples
#' \dontrun{
#' # Requires the optional Stan backend and runs MCMC.
#' dat <- data.frame(event = rep(c(0, 1, 1, 0), 10), x = rep(0:3, 10))
#' fit <- bruno_logistic(event ~ x, data = dat, seed = 12)
#' summary(fit)
#' pred <- predict(fit, newdata = data.frame(x = c(1, 2, 2)))
#' summary(pred)
#' plot(pred)
#' }
#' @export
bruno_logistic <- function(formula, data, prior_scale = 2.5,
                           intercept_scale = 2.5, chains = 4L,
                           iter = 2000L, seed = NULL) {
  if (!requireNamespace("rstanarm", quietly = TRUE)) {
    stop("Install the optional package 'rstanarm' for logistic prediction.", call. = FALSE)
  }
  if (!inherits(formula, "formula") || length(formula) != 3L ||
      !is.symbol(formula[[2L]])) {
    stop("`formula` must have a binary response column on the left.", call. = FALSE)
  }
  if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data))) {
    stop("`data` must be a non-empty data frame with unique column names.", call. = FALSE)
  }
  tt <- stats::terms(formula, data = data)
  variables <- as.list(attr(tt, "variables"))[-1L]
  if (!all(vapply(variables, is.symbol, logical(1))) ||
      length(attr(tt, "offset")) || attr(tt, "intercept") != 1L) {
    stop("Use data columns, an intercept, and no offsets or inline transformations.", call. = FALSE)
  }
  vars <- vapply(variables, as.character, character(1))
  response <- as.character(formula[[2L]])
  if (!all(vars %in% names(data))) stop("All model variables must be columns in data.", call. = FALSE)
  predictors <- setdiff(vars, response)
  if (!length(predictors)) stop("Supply at least one predictor column.", call. = FALSE)
  data <- as.data.frame(data)[, vars, drop = FALSE]
  validate_event_vector(data[[response]])
  data[[response]] <- as.integer(data[[response]])
  for (nm in predictors) {
    v <- data[[nm]]
    if (!is.null(dim(v)) || !(is_real_vector(v) || is.factor(v) ||
                               is.character(v) || is.logical(v))) {
      stop("Predictors must be numeric, logical, character or factor vectors.", call. = FALSE)
    }
    if (is_real_vector(v) && any(!is.finite(v[!is.na(v)]))) {
      stop("Numeric predictors must be finite apart from missing values.", call. = FALSE)
    }
    if (is.character(v)) data[[nm]] <- factor(v)
  }
  included <- stats::complete.cases(data)
  if (!any(included)) stop("No complete model cases.", call. = FALSE)
  used <- droplevels(data[included, , drop = FALSE])
  for (scale in list(prior_scale, intercept_scale)) {
    if (!is_real_vector(scale) || length(scale) != 1L || !is.finite(scale) || scale <= 0) {
      stop("Prior scales must be finite positive numbers.", call. = FALSE)
    }
  }
  for (v in list(chains, iter)) {
    if (!is_real_vector(v) || length(v) != 1L || !is.finite(v) ||
        v != floor(v) || v > .Machine$integer.max) {
      stop("`chains` and `iter` must be finite integers.", call. = FALSE)
    }
  }
  if (chains < 2 || iter < 20) stop("Use at least two chains and 20 iterations.", call. = FALSE)
  if (is.null(seed)) seed <- sample.int(.Machine$integer.max, 1L)
  if (!is_real_vector(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed < 1 || seed > .Machine$integer.max || seed != floor(seed)) {
    stop("`seed` must be a positive integer.", call. = FALSE)
  }
  model <- rstanarm::stan_glm(formula = formula, data = used,
            family = stats::binomial(link = "logit"),
            prior = rstanarm::normal(0, prior_scale, autoscale = FALSE),
            prior_intercept = rstanarm::normal(0, intercept_scale, autoscale = FALSE),
            algorithm = "sampling", chains = chains, iter = iter,
            seed = seed, cores = 1L, refresh = 0, na.action = stats::na.fail)
  structure(list(model = model, formula = formula, predictors = predictors,
                 predictor_spec = lapply(used[predictors], function(v) v[0]),
                 included = included, n_total = length(included),
                 n_analyzed = sum(included), n_excluded = sum(!included),
                 seed = seed), class = "bruno_logistic_fit")
}

#' @rdname bruno_logistic
#' @param object A `bruno_logistic_fit` object.
#' @param newdata Data frame with one row per future case, containing all
#'   model predictors. Missing or non-finite predictor values are not allowed.
#'   At most 1000 future cases are supported (quadratic convolution cost).
#' @param level Central equal-tail predictive interval level.
#' @param ... Unused by prediction; passed to the underlying model summary
#'   or plotting/printing methods where applicable.
#' @importFrom stats predict
#' @export
predict.bruno_logistic_fit <- function(object, newdata, level = 0.95, ...) {
  if (length(list(...))) stop("Additional prediction arguments are not used.", call. = FALSE)
  validate_probability_level(level)
  if (!is.data.frame(newdata) || !nrow(newdata) || anyDuplicated(names(newdata))) {
    stop("`newdata` must be a non-empty data frame with unique column names.", call. = FALSE)
  }
  if (nrow(newdata) > 1000L) stop("At most 1000 future cases are supported.", call. = FALSE)
  if (!all(object$predictors %in% names(newdata))) stop("Missing predictor columns in newdata.", call. = FALSE)
  newdata <- as.data.frame(newdata)
  for (nm in object$predictors) {
    v <- newdata[[nm]]
    prototype <- object$predictor_spec[[nm]]
    if (anyNA(v) || !is.null(dim(v)) || (is_real_vector(v) && any(!is.finite(v)))) {
      stop("Future predictors must have one finite, non-missing value per case.", call. = FALSE)
    }
    if (is.factor(prototype)) {
      if (!(is.factor(v) || is.character(v)) || !all(as.character(v) %in% levels(prototype))) {
        stop("Future factor predictor has an invalid or unseen level: ", nm, call. = FALSE)
      }
      newdata[[nm]] <- factor(as.character(v), levels = levels(prototype),
                              ordered = is.ordered(prototype))
    } else if (is.logical(prototype)) {
      if (!is.logical(v)) stop("Future predictor must be logical: ", nm, call. = FALSE)
    } else if (!is_real_vector(v)) {
      stop("Future predictor must be numeric: ", nm, call. = FALSE)
    }
  }
  if (!requireNamespace("rstanarm", quietly = TRUE)) stop("Install 'rstanarm' to predict.", call. = FALSE)
  p <- rstanarm::posterior_epred(object$model, newdata = as.data.frame(newdata))
  if (!is.matrix(p) || ncol(p) != nrow(newdata)) {
    stop("Posterior prediction did not return one column per future case.", call. = FALSE)
  }
  distribution <- poisson_binomial_mixture(p)
  structure(list(individual = data.frame(case = seq_len(ncol(p)),
                    probability = colMeans(p)), distribution = distribution,
                 statistics = count_statistics(distribution, level),
                 level = level, draws = nrow(p), future_n = ncol(p)),
            class = "bruno_logistic_prediction")
}

#' @rdname bruno_logistic
#' @param x A `bruno_logistic_fit` or `bruno_logistic_prediction` object.
#' @export
print.bruno_logistic_fit <- function(x, ...) {
  cat("Bayesian logistic recurrence model\n")
  cat("Cases: total =", x$n_total, "; analysed =", x$n_analyzed,
      "; excluded =", x$n_excluded, "\n")
  print(x$model, ...)
  invisible(x)
}

#' @rdname bruno_logistic
#' @export
summary.bruno_logistic_fit <- function(object, ...) summary(object$model, ...)

#' @rdname bruno_logistic
#' @export
print.bruno_logistic_prediction <- function(x, ...) {
  cat("Logistic recurrence prediction: posterior mixture of Poisson-binomial distributions\n")
  cat("Future cases:", x$future_n, "| posterior draws:", x$draws,
      "| interval level:", x$level, "\n")
  print(x$statistics, row.names = FALSE, ...)
  invisible(x)
}

#' @rdname bruno_logistic
#' @export
summary.bruno_logistic_prediction <- function(object, ...) object$statistics

#' @rdname bruno_logistic
#' @param y Unused; included for compatibility with the generic `plot()`.
#' @param xlab,ylab Axis labels.
#' @param main Plot title.
#' @export
plot.bruno_logistic_prediction <- function(x, y = NULL, xlab = "Future event count",
                                           ylab = "Predictive probability",
                                           main = "Posterior predictive count", ...) {
  graphics::plot(x$distribution$t, x$distribution$probability, type = "h",
                 xlab = xlab, ylab = ylab, main = main, ...)
  invisible(x)
}
