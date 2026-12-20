## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(bssd)

## -----------------------------------------------------------------------------
set.seed(2024)
prob_arm1 <- 1 / 3
N <- 100
time <- 0.5 + cumsum(rexp(N, 100))
arm <- sample(1:2, size = N, replace = TRUE, prob = c(prob_arm1, 1 - prob_arm1))
hazard1 <- 0.1
hazard2 <- 0.2
prob <- numeric(length = N)
prob[arm == 1] <- 1 - exp(- hazard1 * time[arm == 1])
prob[arm == 2] <- 1 - exp(- hazard2 * time[arm == 2])
y <- rbinom(N, size = 1, prob = prob)

## -----------------------------------------------------------------------------
w1 <- c(0.556, 0.444)
pi1_alpha <- c(6.673, 4.614)
pi1_beta <- c(27.393, 25.853)

## -----------------------------------------------------------------------------
w2 <- 1
pi2_alpha <- 1 / 3
pi2_beta <- 1 / 3

## ----cache=TRUE---------------------------------------------------------------
fit_u <- stan_bssd(y = y, time = time, tmt = arm,
                   w1 = w1, pi1_alpha = pi1_alpha, pi1_beta = pi1_beta,
                   w2 = w2, pi2_alpha = pi2_alpha, pi2_beta = pi2_beta,
                   refresh = 0, seed = 2024)

## -----------------------------------------------------------------------------
plot(fit_u)

## -----------------------------------------------------------------------------
fit_u

