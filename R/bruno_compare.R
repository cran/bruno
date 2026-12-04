#' Compare Beta-Binomial and Plug-in Binomial Predictions
#'
#' Compare two predictive count distributions for the same predictive class.
#' The plug-in probability is either the observed event proportion or the
#' conditional beta mean. The latter isolates the contribution of parameter
#' uncertainty at a common predictive mean.
#'
#' @param object A fit returned by [bruno()].
#' @param future_n Number of future cases; defaults to the fitted value.
#' @param plug_in Either `"observed"` (default) or `"conditional"`.
#' @param observed_count Optional subsequently observed count, between zero
#'   and `future_n`. Its predictive mass is reported under each distribution;
#'   a single realised count does not establish predictive superiority.
#' @param level Central equal-tail predictive interval level.
#' @param group Predictive class label, required for grouped fits.
#' @return An object of class `bruno_comparison` containing the count
#'   distribution (`distribution`), a table of moments, intervals and optional
#'   observed-count masses (`statistics`), and the comparison settings.
#'   `summary()` returns the statistics table; print and plot return their
#'   input invisibly.
#' @examples
#' fit <- bruno(event = c(1, 0, 1, 1), mu0 = .5, tau = 2, future_n = 10)
#' cmp <- bruno_compare(fit)
#' summary(cmp)
#' plot(cmp)
#' @export
bruno_compare <- function(object, future_n = object$future_n,
                          plug_in = c("observed", "conditional"),
                          observed_count = NULL, level = 0.95, group = NULL) {
  if (!inherits(object, "bruno_fit")) {
    stop("`object` must be a bruno_fit.", call. = FALSE)
  }
  validate_future_n(future_n)
  validate_probability_level(level)
  plug_in <- match.arg(plug_in)
  if (object$grouped) {
    if (!is.character(group) || length(group) != 1L || is.na(group) ||
        !group %in% names(object$results)) {
      stop("Supply one valid predictive-class label in `group`.", call. = FALSE)
    }
    result <- object$results[[group]]
  } else {
    if (!is.null(group)) stop("`group` is only used for grouped fits.", call. = FALSE)
    result <- object$results[[1L]]
  }
  if (!is.null(observed_count) &&
      (!is_real_vector(observed_count) || length(observed_count) != 1L ||
       !is.finite(observed_count) || observed_count != floor(observed_count) ||
       observed_count < 0 || observed_count > future_n)) {
    stop("`observed_count` must be an integer between zero and future_n.", call. = FALSE)
  }
  bb <- beta_binomial(future_n, result$conditional_alpha, result$conditional_beta)
  p <- if (plug_in == "observed") result$observed_rate else result$next_probability
  bin <- data.frame(t = bb$t, probability = stats::dbinom(bb$t, future_n, p))
  stats <- rbind(count_statistics(bb, level), count_statistics(bin, level))
  stats <- data.frame(model = c("Beta-binomial", "Binomial"), stats,
                      row.names = NULL, check.names = FALSE)
  if (!is.null(observed_count)) {
    stats$observed_probability <- c(bb$probability[observed_count + 1],
                                    bin$probability[observed_count + 1])
  }
  structure(list(distribution = data.frame(t = bb$t,
                  beta_binomial = bb$probability, binomial = bin$probability),
                 statistics = stats, future_n = future_n, plug_in = plug_in,
                 level = level, group = group, observed_count = observed_count,
                 plug_in_probability = p), class = "bruno_comparison")
}

# Shared count-distribution summaries (central moments evaluated from the PMF).
count_statistics <- function(distribution, level) {
  t <- distribution$t
  p <- distribution$probability
  mu <- sum(t * p)
  v <- sum((t - mu)^2 * p)
  interval <- beta_binomial_interval(distribution, level)
  data.frame(mean = mu, variance = v, sd = sqrt(v),
             lower = unname(interval[1L]), upper = unname(interval[2L]))
}

#' @rdname bruno_compare
#' @param x A `bruno_comparison` object.
#' @param ... Additional arguments passed to the plotting method or print method.
#' @export
print.bruno_comparison <- function(x, ...) {
  cat("Predictive count comparison\n")
  if (!is.null(x$group)) cat("Predictive class:", x$group, "\n")
  cat("Future cases:", x$future_n, "| plug-in:", x$plug_in,
      "| interval level:", x$level, "\n")
  if (!is.null(x$observed_count)) cat("Observed future count:", x$observed_count, "\n")
  print(x$statistics, row.names = FALSE, ...)
  invisible(x)
}

#' @rdname bruno_compare
#' @export
summary.bruno_comparison <- function(object, ...) {
  object$statistics
}

#' @rdname bruno_compare
#' @param y Unused; included for compatibility with the generic `plot()`.
#' @param xlab,ylab Axis labels.
#' @param main Plot title.
#' @importFrom graphics plot
#' @export
plot.bruno_comparison <- function(x, y = NULL,
                                  xlab = "Future event count",
                                  ylab = "Predictive probability",
                                  main = "Predictive count distributions",
                                  ...) {

  d <- x$distribution

  # Preserve graphical margins
  old_mar <- graphics::par("mar")
  on.exit(graphics::par(mar = old_mar), add = TRUE)

  # Reserve space below the horizontal axis
  graphics::par(
    mar = old_mar + c(2.5, 0, 0, 0)
  )

  # Predictive distributions
  graphics::matplot(
    d$t,
    cbind(d$beta_binomial, d$binomial),
    type = "l",
    lty = c(1, 2),
    col = c("black", "steelblue"),
    xlab = xlab,
    ylab = ylab,
    main = main,
    ...
  )

  # Observed future count, when supplied
  if (!is.null(x$observed_count)) {
    graphics::abline(
      v = x$observed_count,
      lty = 3
    )
  }

  # Position the legend in the bottom figure margin
  line_height <- graphics::par("csi") *
    graphics::par("mex")

  legend_offset <- (
    graphics::par("mai")[1L] - 0.4 * line_height
  ) / graphics::par("pin")[2L]

  graphics::legend(
    "bottom",
    inset = c(0, -legend_offset),
    legend = c("Beta-binomial", "Binomial"),
    lty = c(1, 2),
    col = c("black", "steelblue"),
    horiz = TRUE,
    bty = "n",
    xpd = TRUE
  )

  invisible(x)
}
