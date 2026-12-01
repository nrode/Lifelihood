devtools::load_all()
library(tidyverse)


clutchs <- generate_clutch_vector(3)


df <- data_lin_decrease_hazard |> as_tibble() |> mutate(block = 1)

lifelihoodData <- as_lifelihoodData(
  df = df,
  sex = "sex",
  sex_start = "sex_start",
  sex_end = "sex_end",
  block = "block",
  maturity_start = "mat_start",
  maturity_end = "mat_end",
  matclutch = TRUE,
  matclutch_size = "mat",
  clutchs = clutchs,
  mortality_start = "death_start",
  mortality_end = "death_end",
  covariates = c("Temp", "Bip"),
  dist = data.frame(mortality = "wei", maturity = "wei", reproduction = "wei")
)

results_with_tradeoff <- lifelihood(
  lifelihoodData = lifelihoodData,
  config = use_test_config("config_with_tradeoff"),
  delete_temp_files = FALSE,
  n_fit = 1
)

results_without_tradeoff <- lifelihood(
  lifelihoodData = lifelihoodData,
  config = use_test_config("config_without_tradeoff"),
  delete_temp_files = FALSE,
  n_fit = 1
)


simulate_life_history(results_without_tradeoff)
simulate_life_history(results_with_tradeoff)
