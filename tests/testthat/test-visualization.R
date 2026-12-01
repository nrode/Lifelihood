test_that("visualization works", {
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

  for (event in c("maturity", "mortality", "reproduction")) {
    p <- plot_fitted_event_rate(
      results,
      interval_width = 10,
      event = event,
      xlab = "Age (days)",
      ylab = "Fitted Maturity Rate"
    )
    expect_true(
      all(
        class(p) ==
          c("ggplot2::ggplot", "ggplot", "ggplot2::gg", "S7_object", "gg")
      )
    )
  }

  for (event in c("maturity", "mortality", "reproduction")) {
    p <- plot_observed_event_rate(
      lifelihoodData,
      interval_width = 10,
      groupby = "par",
      event = "reproduction",
      use_facet = TRUE,
      xlab = "Age (days)",
      ylab = "Observed Mortality Rate"
    )
    expect_true(
      all(
        class(p) ==
          c("ggplot2::ggplot", "ggplot", "ggplot2::gg", "S7_object", "gg")
      )
    )
  }
})
