path_config <- "tests/testthat/config_tradeoff.yaml"

df <- datapierrick |>
  as_tibble() |>
  mutate(
    par = as.factor(par),
    geno = as.factor(geno),
    spore = as.factor(spore)
  )

clutchs <- generate_clutch_vector(28)

lifelihoodData <- as_lifelihoodData(
  df = df,
  matclutch = FALSE,
  sex = "sex",
  sex_start = "sex_start",
  sex_end = "sex_end",
  maturity_start = "maturity_start",
  maturity_end = "maturity_end",
  clutchs = clutchs,
  mortality_start = "mortality_start",
  mortality_end = "mortality_end",
  covariates = c("par", "geno"),
  dist = data.frame(mortality = "wei", maturity = "gam", reproduction = "lgn")
)

results <- lifelihood(
  lifelihoodData,
  config = path_config,
  raise_estimation_warning = FALSE
)

sim_reproduction <- simulate_life_history(
  results,
  event = "reproduction",
  seed = 1
)

sim_mortality <- simulate_life_history(results, event = "mortality", seed = 1)
