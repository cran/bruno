# Conditional count distribution by successive Bernoulli convolutions.
poisson_binomial <- function(p) {
  if (!is_real_vector(p) || !length(p) || any(!is.finite(p)) ||
      any(p < 0 | p > 1)) {
    stop("`p` must be a non-empty vector of finite probabilities.", call. = FALSE)
  }
  m <- length(p)
  if (all(p == p[1L])) return(stats::dbinom(0:m, m, p[1L]))
  f <- 1
  for (pj in p) f <- c(f * (1 - pj), 0) + c(0, f * pj)
  f / sum(f)
}

# Each row represents one joint draw of the regression coefficients.
# Never replace the joint draws with column means before convolution.
poisson_binomial_mixture <- function(p) {
  if (!is.matrix(p) || !is.numeric(p) || is.complex(p) ||
      !nrow(p) || !ncol(p) || any(!is.finite(p)) || any(p < 0 | p > 1)) {
    stop("Invalid posterior probability matrix.", call. = FALSE)
  }
  mass <- numeric(ncol(p) + 1L)
  for (i in seq_len(nrow(p))) mass <- mass + poisson_binomial(p[i, ])
  mass <- mass / sum(mass)
  data.frame(t = 0:ncol(p), probability = mass)
}
