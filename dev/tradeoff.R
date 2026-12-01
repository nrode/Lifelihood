devtools::load_all()
library(tidyverse)

df <- datadaphnia |>
  as_tibble() |>
  mutate(
    par = as.factor(par),
    geno = as.factor(geno),
    spore = as.factor(spore)
  ) |>
  filter(par == 0, !is.na(clutch_start_2)) |>
  select(
    geno,
    spore,
    par,
    sex_start,
    sex_end,
    sex,
    mat_start,
    mat_end,
    mat,
    clutch_start_1,
    clutch_end_1,
    clutch_size_1,
    clutch_start_2,
    clutch_start_3,
    clutch_end_2,
    clutch_end_3,
    clutch_size_2
  ) |>
  mutate(
    mortality_start = clutch_start_2,
    mortality_end = clutch_end_2,
    clutch_start_2 = if_else(clutch_start_1 < 16, NA, clutch_start_2),
    clutch_end_2 = if_else(clutch_start_1 < 16, NA, clutch_end_2),
    clutch_size_2 = if_else(clutch_start_1 < 16, NA, clutch_size_2),
  )

lifelihoodData <- as_lifelihoodData(
  df = df,
  matclutch = FALSE,
  sex = "sex",
  sex_start = "sex_start",
  sex_end = "sex_end",
  maturity_start = "mat_start",
  maturity_end = "mat_end",
  clutchs = c(
    "clutch_start_1",
    "clutch_end_1",
    "clutch_size_1",
    "clutch_start_2",
    "clutch_end_2",
    "clutch_size_2"
  ),
  mortality_start = "mortality_start",
  mortality_end = "mortality_end",
  covariates = c("par", "geno"),
  dist = data.frame(mortality = "wei", maturity = "gam", reproduction = "lgn")
)

results_sans_tradeoff <- lifelihood(
  lifelihoodData = lifelihoodData,
  config = use_test_config("config_tradeoff"),
  delete_temp_files = FALSE
)

#######################

results_avec_tradeoff <- lifelihood(
  lifelihoodData = lifelihoodData,
  config = use_test_config("config_tradeoff"),
  delete_temp_files = FALSE
)

AIC(results_sans_tradeoff)
AIC(results_avec_tradeoff)
