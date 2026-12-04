## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", error = FALSE)
library(bruno)
has_stan <- requireNamespace("rstanarm", quietly = TRUE) &&
  requireNamespace("rstan", quietly = TRUE)

## ----split--------------------------------------------------------------------
n_train <- 100L
s_train <- 87L
m <- 895L
s_remaining <- 767L
c(training_n = n_train, training_events = s_train,
  comparison_n = m, comparison_events = s_remaining)

training_event <- rep(c(1L, 0L), times = c(s_train, n_train - s_train))
fit <- bruno(event = training_event, mu0 = 0.5, tau = 2,
             future_n = m)
cmp <- bruno_compare(fit, observed_count = s_remaining)
summary(cmp)

## ----comparison-plot----------------------------------------------------------
plot(cmp)

## ----matched-mean-------------------------------------------------------------
cmp_matched <- bruno_compare(fit, plug_in = "conditional",
                             observed_count = s_remaining)
summary(cmp_matched)
plot(cmp_matched)

## ----variance-check-----------------------------------------------------------
r <- fit$results[[1L]]
kappa <- r$conditional_alpha + r$conditional_beta
q <- r$next_probability
expected_difference <- m * (m - 1) * q * (1 - q) / (kappa + 1)
st <- summary(cmp_matched)
c(analytical = expected_difference,
  from_distributions = st$variance[1] - st$variance[2])

## ----logistic-data------------------------------------------------------------
freq <- data.frame(
  score_sum = c(13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28,
    29, 30, 31, 32, 33, 34, 35, 36, 37, 38, 39, 40, 41, 42, 43, 44,
    45, 46, 47, 48, 51, 52, 53, 62),
  non_event = c(0, 1, 3, 1, 1, 0, 2, 4, 5, 6, 10, 9, 7, 9, 9, 10,
    10, 5, 9, 4, 2, 3, 3, 3, 5, 6, 3, 1, 0, 2, 0, 1,
    1, 2, 2, 0, 0, 2, 0, 0),
  event = c(16, 11, 27, 30, 42, 43, 49, 41, 57, 39, 57, 44, 43, 36, 41, 38,
    33, 26, 22, 23, 24, 15, 18, 10, 14, 13, 5, 8, 7, 2, 3, 3,
    6, 0, 2, 2, 1, 1, 1, 1)
)
dat_goal <- data.frame(
  goal_free = rep(freq$score_sum / 13, freq$non_event + freq$event),
  event = unlist(Map(function(a, b) rep(c(0L, 1L), c(a, b)),
                     freq$non_event, freq$event), use.names = FALSE)
)
stopifnot(nrow(dat_goal) == 995L, sum(dat_goal$event) == 854L)
c(n = nrow(dat_goal), mean = mean(dat_goal$goal_free),
  sd = sd(dat_goal$goal_free))

## ----logistic-fit, eval=has_stan----------------------------------------------
fit_log <- bruno_logistic(event ~ goal_free, data = dat_goal,
                          prior_scale = 1.5, intercept_scale = 2.5,
                          chains = 4, iter = 2000, seed = 2026)
summary(fit_log, probs = c(0.025, 0.50, 0.975), digits = 3)

## ----sampling-diagnostics, eval=has_stan--------------------------------------
coefficients <- c("(Intercept)", "goal_free")
draws <- as.array(fit_log$model, pars = coefficients)
draws <- draws[, , coefficients, drop = FALSE]
mcmc_diagnostics <- t(vapply(seq_along(coefficients), function(j) {
  z <- draws[, , j]
  c(Rhat = rstan::Rhat(z),
    bulk_ESS = rstan::ess_bulk(z),
    tail_ESS = rstan::ess_tail(z))
}, numeric(3)))
rownames(mcmc_diagnostics) <- coefficients
round(mcmc_diagnostics, 3)

stan_fit <- fit_log$model$stanfit
hmc_diagnostics <- c(divergences = rstan::get_num_divergent(stan_fit),
                     max_treedepth = rstan::get_num_max_treedepth(stan_fit))
hmc_diagnostics
energy_bfmi <- rstan::get_bfmi(stan_fit)
round(energy_bfmi, 3)

## ----one-case, eval=has_stan--------------------------------------------------
profile <- data.frame(goal_free = 20 / 13)
one <- predict(fit_log, newdata = profile)
one$individual
one$distribution

## ----common-profile, eval=has_stan--------------------------------------------
common <- data.frame(goal_free = rep(20 / 13, 100))
pred_common <- predict(fit_log, newdata = common)
summary(pred_common)
plot(pred_common)

## ----subgroup, eval=has_stan--------------------------------------------------
subgroup <- subset(freq, score_sum < 26)
weights <- subgroup$non_event + subgroup$event
by_score <- predict(fit_log,
                    newdata = data.frame(goal_free = subgroup$score_sum / 13))
weighted.mean(by_score$individual$probability, weights)

## ----different-profiles, eval=has_stan----------------------------------------
subgroup_scores <- rep(subgroup$score_sum / 13, weights)
future <- data.frame(goal_free = as.numeric(
  quantile(subgroup_scores, probs = (seq_len(100) - 0.5) / 100,
           type = 1, names = FALSE)))
table(future$goal_free)
pred_het <- predict(fit_log, newdata = future)
summary(pred_het)
plot(pred_het)

## ----count-check, eval=has_stan-----------------------------------------------
c(sum_individual = sum(pred_het$individual$probability),
  count_mean = pred_het$statistics$mean)
stopifnot(isTRUE(all.equal(sum(pred_het$individual$probability),
                          pred_het$statistics$mean)))
sum(pred_het$distribution$probability[pred_het$distribution$t >= 90])

