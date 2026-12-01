devtools::load_all()
library(tidyverse)

df_female <- datadaphnia |>
  as_tibble() |>
  rename(mortality_start = death_start, mortality_end = death_end) |>
  mutate(
    par = as.factor(par),
    geno = as.factor(geno),
    spore = as.factor(spore)
  )

df_male <- df_female |>
  mutate(
    sex = 1,
    across(starts_with("clutch"), ~NA_real_),
    mortality_end = mortality_end * 10,
    mortality_start = mortality_start * 10
  )
df <- rbind(df_female, df_male) |>
  mutate(block = c(rep(1, nrow(df_female)), rep(2, nrow(df_male))))

visits <- data.frame(
  block = rep(1:2, each = 12),
  visit = c(
    0,
    sort(sample(1:max(df_female$mortality_end), 10)),
    10000,
    0,
    sort(sample(1:max(df_male$mortality_end), 10)),
    10000
  )
)


clutchs <- generate_clutch_vector(28)

lifelihoodData <- as_lifelihoodData(
  df = df,
  matclutch = FALSE,
  sex = "sex",
  sex_start = "sex_start",
  sex_end = "sex_end",
  maturity_start = "mat_start",
  maturity_end = "mat_end",
  block = "block",
  clutchs = clutchs,
  mortality_start = "mortality_start",
  mortality_end = "mortality_end",
  covariates = c("par", "spore"),
  dist = data.frame(mortality = "wei", maturity = "gam", reproduction = "lgn")
)

results <- lifelihood(
  lifelihoodData = lifelihoodData,
  config = list(
    mortality = list(
      expt_death = "par",
      survival_param2 = 1,
      ratio_expt_death = 1
    ),
    maturity = list(expt_maturity = 1, maturity_param2 = 1),
    reproduction = list(
      expt_reproduction = 1,
      reproduction_param2 = 1,
      n_offspring = 1
    )
  ),
  #se.fit = TRUE,
  #MCMC = 20,
  seeds = c(3699, 783, 5401, 6502),
  delete_temp_files = FALSE
)
summary(results)

gof <- goodness_of_fit(results, nsim = 5)
plot(gof)

prediction(
  object = results,
  parameter_name = "ratio_expt_death",
  keep_mcmc_samples = TRUE,
  type = "response"
)
prediction(
  results,
  "ratio_expt_death",
  type = "response",
  #mcmc.fit = TRUE,
  se.fit = TRUE
)
prediction(
  results,
  "expt_death",
  type = "response",
  mcmc.fit = TRUE,
  keep_mcmc_samples = TRUE
)
prediction(results, "expt_death", type = "response", se.fit = TRUE)

prediction(results, "survival_param2", type = "response", mcmc.fit = TRUE)
prediction(results, "expt_death", mcmc.fit = TRUE, se.fit = TRUE) |> head()
prediction(
  results,
  "expt_death",
  se.fit = TRUE,
  type = "response"
) |>
  head()
prediction(results, "expt_death", type = "response") |> head()

coef(results)
coeff(results, "expt_death")
coeff(results, "survival_param2")
coeff(results, "n_offspring")
AIC(results)
BIC(results)
logLik(results)

prediction(
  results,
  parameter_name = "n_offspring",
  mcmc.fit = TRUE,
  type = "response"
) |>
  head()
prediction(results, parameter_name = "expt_death", type = "response") |> head()
prediction(results, parameter_name = "expt_reproduction", type = "response") |>
  head()
prediction(
  results,
  parameter_name = "reproduction_param2",
  type = "response"
) |>
  tail()

simulate_life_history(
  results,
  use_censoring = TRUE,
  visits = get_visits(lifelihoodData)
) |>
  head()

z <- simulate_life_history(
  results,
  event = c("mortality", "maturity"),
  use_censoring = TRUE,
  seed = 1
)
simulate_life_history(results, event = "mortality") |> head()
simulate_life_history(results, event = "maturity") |> head()
simulate_life_history(results, event = "reproduction") |> head()

interval_width <- 15
newdata <- expand.grid(
  par = c(0, 1, 2),
  time = seq(
    from = 0,
    to = (10 - 1) * interval_width,
    by = interval_width
  )
) |>
  mutate(
    Interval_start = time,
    Interval_end = time + interval_width,
    Mean_Interval = time + interval_width / 2
  )

rate_df <- compute_fitted_event_rate(
  lifelihoodResults = results,
  interval_width = 15,
  mcmc.ci.fit = TRUE,
  event = "mortality",
  groupby = "par"
)

rate_df <- compute_observed_event_rate(
  lifelihoodData = lifelihoodData,
  interval_width = 15,
  event = "reproduction"
)


plot_observed_event_rate(
  lifelihoodData,
  interval_width = 2,
  groupby = "par",
  event = "reproduction",
  use_facet = TRUE,
  xlab = "Time since last reproduction (days)",
  ylab = "Observed Reproduction Rate"
)

plot_fitted_event_rate(
  results,
  interval_width = 2,
  event = "mortality",
  use_facet = TRUE,
  groupby = "par",
  xlab = "Age (days)",
  ylab = "Fitted Mortality Rate"
)
