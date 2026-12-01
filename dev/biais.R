devtools::load_all()
library(dplyr)

set.seed(1)
df <- datapierrick |>
  mutate(par = as.factor(par), block = 1L) |>
  slice_sample(n = 100)

data <- as_lifelihoodData(
  df = df,
  sex = "sex",
  sex_start = "sex_start",
  sex_end = "sex_end",
  mortality_start = "mortality_start",
  mortality_end = "mortality_end",
  covariates = "par",
  dist = data.frame(mortality = "wei"),
  block = "block"
)

results <- lifelihood(
  data,
  config = list(mortality = list(expt_death = "par", survival_param2 = 1)),
  seeds = 1:4,
  raise_estimation_warning = FALSE,
  MCMC = 200
)

visits <- data.frame(block = 1L, visit = seq(0, 1000, by = 0.1))
parallel_simulation(
  results,
  parallel_seeds = 1:50,
  visits = visits,
  estimator_properties = TRUE
)
