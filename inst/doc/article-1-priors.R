## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  message = FALSE,
  warning = FALSE
)

## ----setup--------------------------------------------------------------------
library(bssd)

## -----------------------------------------------------------------------------
set.seed(2024)
N <- 100
trial <- sample(1:5, size = N, replace = TRUE)
time <- 0.4 * trial + rexp(N, 20) # Later studies were longer
hazard <- 0.15
prob <- 1 - exp(- hazard * time)
y <- rbinom(N, size = 1, prob = prob)

## -----------------------------------------------------------------------------
library(dplyr)

hist_df <- tibble(trial, y, time, prob)
hist_df %>%
  group_by(trial) %>%
  summarise(
    mean_prob = mean(prob),
    events = sum(y),
    n = n(),
    event_rate = mean(y),
    mean_tar = mean(time),
    .groups = "drop"
  )

## -----------------------------------------------------------------------------
1 - exp(-hazard)

## ----pl_map, cache=TRUE-------------------------------------------------------
x <- stan_map_patient_data(y = y, trial = trial, time = time,
  a_alpha = 1 / 3, a_beta = 1 / 3, b_alpha = 5, b_beta = 5,
  refresh = 0, seed = 2024)

## -----------------------------------------------------------------------------
print(x$fit)

## -----------------------------------------------------------------------------
forest_plot(x)

## -----------------------------------------------------------------------------
rstan::traceplot(x$fit, pars = c("avg", "ess"))

## -----------------------------------------------------------------------------
mix <- fit_mixture(x)

## -----------------------------------------------------------------------------
mix_p <- plot(mix)
mix_p$mix

## -----------------------------------------------------------------------------
mix

## -----------------------------------------------------------------------------
sum(mix[1, ] * mix[2, ] / (mix[2, ] + mix[3, ]))

## -----------------------------------------------------------------------------
fit_mixture(x, Nc = 1)

## -----------------------------------------------------------------------------
summ_df <- hist_df %>%
  group_by(trial) %>%
  summarise(
    y = sum(y),
    n = n(),
    time = mean(time),
    .groups = "drop"
  )

## ----cache=TRUE---------------------------------------------------------------
x2 <- stan_map_summary_data(y = summ_df$y, n = summ_df$n, time = summ_df$time,
  a_alpha = 1 / 3, a_beta = 1 / 3, b_alpha = 5, b_beta = 5, refresh = 0)
forest_plot(x2)

## -----------------------------------------------------------------------------
mix2 <- fit_mixture(x2)
mix2

## -----------------------------------------------------------------------------
sum(mix2[1, ] * mix2[2, ] / (mix2[2, ] + mix2[3, ]))

## -----------------------------------------------------------------------------
fit_mixture(x2, Nc = 1)

## -----------------------------------------------------------------------------
target_time <- 0.4 * trial + 1 / 20
summ_df <-  tibble(trial, y, time, target_time, prob) %>%
  mutate(t_prop = ifelse(time / target_time > 1, 1, time / target_time)) %>% 
  group_by(trial, time = target_time) %>%
  summarise(
    y = sum(y),
    n = sum(t_prop),
    n_unadj = n(),
    .groups = "drop"
  )

summ_df

## -----------------------------------------------------------------------------
sc_prior <- chi_squ_prior(
  y = summ_df$y,
  n  = summ_df$n,
  time = summ_df$time,
  time_std = 1,
  verbose = TRUE
)

sc_prior

## -----------------------------------------------------------------------------
with(sc_prior, alpha / (alpha + beta))

## -----------------------------------------------------------------------------
with(sc_prior, alpha + beta)

## -----------------------------------------------------------------------------
summ_df <- hist_df %>%
  group_by(trial) %>%
  summarise(
    y = sum(y),
    n = n(),
    time = mean(time),
    .groups = "drop"
  )

summ_df

## -----------------------------------------------------------------------------
mt_prior <- chi_squ_prior(
  y = summ_df$y,
  n  = summ_df$n,
  time = summ_df$time,
  time_std = 1,
  verbose = TRUE
)

mt_prior

## -----------------------------------------------------------------------------
with(mt_prior, alpha / (alpha + beta))

## -----------------------------------------------------------------------------
with(mt_prior, alpha + beta)

