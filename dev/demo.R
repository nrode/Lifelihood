devtools::load_all()
library(tidyverse)

df <- datapierrick |>
  as_tibble() |>
  mutate(
    par = as.factor(par),
    geno = as.factor(geno),
    spore = as.factor(spore)
  ) |>
  sample_n(100)

clutchs <- generate_clutch_vector(28)

lifelihoodData <- as_lifelihoodData(
  df = df,
  sex = "sex",
  sex_start = "sex_start",
  sex_end = "sex_end",
  maturity_start = "maturity_start",
  maturity_end = "maturity_end",
  clutchs = clutchs,
  mortality_start = "mortality_start",
  mortality_end = "mortality_end",
  matclutch = FALSE,
  covariates = c("par", "geno"),
  dist = data.frame(
    mortality = c("wei", "exp"),
    maturity = c("wei", "exp"),
    reproduction = c("wei", "exp")
  )
)

results <- lifelihood(
  lifelihoodData = lifelihoodData,
  config = list(
    mortality = list(expt_death = "par", survival_param2 = 1),
    maturity = list(expt_maturity = 1, maturity_param2 = 1),
    reproduction = list(expt_reproduction = 1, reproduction_param2 = 1)
  ),
  raise_estimation_warning = FALSE,
  delete_temp_files = FALSE,
  n_fit = 3
)
summary(results$all_models) |> View()
summary(results$all_models)

gof <- goodness_of_fit(results, nsim = 5)
plot(gof)

prediction(results, "ratio_expt_death", type = "response", mcmc.fit = TRUE)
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
prediction(results, parameter_name = "ratio_expt_death", type = "response") |>
  head()
prediction(results, parameter_name = "expt_reproduction", type = "response") |>
  head()
prediction(
  results,
  parameter_name = "reproduction_param2",
  type = "response"
) |>
  tail()

simul <- simulate_life_history(results) |> head()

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
