## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", error = FALSE)
library(bruno)

## ----apm-data-----------------------------------------------------------------
n <- 995L
s <- 854L
event_status <- rep(c(1L, 0L), times = c(s, n - s))
fit <- bruno(event = event_status, mu0 = 0.50, tau = 2,
             future_n = 20)
summary(fit)

## ----verify-apm, include=FALSE------------------------------------------------
r <- summary(fit)$results[[1L]]
stopifnot(r$conditional_alpha == 855, r$conditional_beta == 142,
          round(r$next_probability, 4) == 0.8576,
          all(round(r$conditional_interval, 4) == c(0.8352, 0.8786)),
          all(r$predictive_interval == c(14, 20)))

## ----apm-predict--------------------------------------------------------------
pred <- predict(fit)
sum(pred$probability[pred$t >= 14 & pred$t <= 20])
plot(pred$t, pred$probability, type = "h", lwd = 2,
     xlab = "Number of event-positive cases among 20",
     ylab = "Predictive probability")

## ----sensitivity--------------------------------------------------------------
settings <- data.frame(mu0 = c(0.3, 0.5, 0.7, 0.3, 0.5, 0.7),
                       tau = rep(c(2, 20), each = 3))
results <- lapply(seq_len(nrow(settings)), function(i) {
  f <- bruno(event = event_status, mu0 = settings$mu0[i],
             tau = settings$tau[i], future_n = 20)
  r <- summary(f)$results[[1L]]
  data.frame(settings[i, ], next_probability = r$next_probability,
             lower = unname(r$predictive_interval[1L]),
             upper = unname(r$predictive_interval[2L]))
})
knitr::kable(do.call(rbind, results), digits = 4)

## ----planning-----------------------------------------------------------------
planning <- data.frame(future_n = c(20, 25, 30))
planning$probability_at_least_16 <- vapply(planning$future_n,
  function(m) {
    d <- predict(fit, future_n = m)
    sum(d$probability[d$t >= 16])
  }, numeric(1))
knitr::kable(planning, digits = 4)

