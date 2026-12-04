## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", error = FALSE)
library(bruno)

## ----direct-event-------------------------------------------------------------
event_status <- c(1, 0, 1, 1, 0, 1, 1, 0, 1, 1)
fit <- bruno(event = event_status, mu0 = 0.5, tau = 2,
             future_n = 10)
fit
summary(fit)

## ----count-distribution-------------------------------------------------------
pred <- predict(fit)
pred
plot(pred$t, pred$probability, type = "h", lwd = 2,
     xlab = "Future event count", ylab = "Predictive probability")

## ----threshold----------------------------------------------------------------
sum(pred$probability[pred$t >= 6])

## ----new-horizon--------------------------------------------------------------
predict(fit, future_n = 5)
summary(fit, level = 0.90)

## ----paired-------------------------------------------------------------------
data(bruno_example)
fit_paired <- bruno(data = bruno_example, id = id, pre = pre,
                    post = post, event = post <= pre,
                    mu0 = 0.5, tau = 2, future_n = 10)
summary(fit_paired)
fit_paired$events

## ----classes------------------------------------------------------------------
fit_grouped <- bruno(data = bruno_example, id = id, pre = pre,
                     post = post, event = post <= pre, group = group,
                     mu0 = c(A = 0.5, B = 0.5),
                     tau = c(A = 2, B = 2), future_n = 5)
summary(fit_grouped)
predict(fit_grouped)
fit_grouped$events

