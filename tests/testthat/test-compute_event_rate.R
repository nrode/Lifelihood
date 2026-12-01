test_that("Overall demo works", {
  path_config <- list(
    mortality = list(expt_death = "par + spore", survival_param2 = 1),
    maturity = list(expt_maturity = "par", maturity_param2 = 1),
    reproduction = list(
      expt_reproduction = "par",
      reproduction_param2 = 1,
      n_offspring = 1
    )
  )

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
    covariates = c("par", "spore"),
    dist = data.frame(mortality = "wei", maturity = "gam", reproduction = "lgn")
  )

  results <- lifelihood(
    lifelihoodData,
    config = path_config,
    raise_estimation_warning = FALSE
  )

  check_compute_event_rate <- function(event, interval_width) {
    df_rate <- compute_fitted_event_rate(
      results,
      interval_width = interval_width,
      event = event
    )
    expect_s3_class(df_rate, "data.frame")
    expect_type(df_rate$time, "double")
    expect_type(df_rate$par, "integer")
    expect_type(df_rate$Interval_start, "double")
    expect_type(df_rate$Interval_end, "double")
    expect_type(df_rate$Mean_Interval, "double")
    expect_type(df_rate$Event_Rate, "double")
    expect_type(df_rate$group, "integer")
    expect_true(all(df_rate$group == "Overall"))
  }

  check_compute_event_rate("maturity", 5)
  check_compute_event_rate("maturity", 15)

  check_compute_event_rate("mortality", 5)
  check_compute_event_rate("mortality", 15)

  check_compute_event_rate("reproduction", 5)
  check_compute_event_rate("reproduction", 15)
})

test_that("an omitted event is reported before missing event data", {
  results <- structure(
    list(
      dist = data.frame(mortality = "wei"),
      lifelihoodData = list()
    ),
    class = "lifelihoodResults"
  )

  expect_error(
    compute_fitted_event_rate(results, interval_width = 1, event = "maturity"),
    "The `maturity` event was not fitted in these results."
  )
})
