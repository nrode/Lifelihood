test_that("simulations work", {
  expect_false("use_censoring" %in% names(formals(simulate_life_history)))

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

  mortality_only_results <- results
  mortality_only_results$dist <- results$dist["mortality"]
  mortality_only_results$lifelihoodData$dist <- results$dist["mortality"]
  mortality_only_simulation <- suppressWarnings(
    simulate_life_history(mortality_only_results)
  )
  expect_true("mortality_start" %in% names(mortality_only_simulation))
  expect_false("maturity_start" %in% names(mortality_only_simulation))
  expect_false("clutch_start_1" %in% names(mortality_only_simulation))
  expect_error(
    simulate_life_history(mortality_only_results, event = "maturity"),
    "The `maturity` event was not fitted in these results."
  )

  reproduction_only_results <- results
  reproduction_only_results$dist <- results$dist["reproduction"]
  reproduction_only_results$lifelihoodData$dist <- results$dist["reproduction"]
  expect_error(
    simulate_life_history(reproduction_only_results, event = "reproduction"),
    "must include fitted reproduction, maturity, and mortality models"
  )

  suppressWarnings({
    simul <- simulate_life_history(results)
    expect_true(ncol(simul) >= 100)
    expect_identical(simul$sex, df$sex)
    expect_type(simul$mortality_start, "double")
    expect_type(simul$mortality_end, "double")
    expect_type(simul$maturity_start, "double")
    expect_type(simul$maturity_end, "double")
    expect_type(simul$clutch_start_1, "double")
    expect_type(simul$clutch_end_1, "double")
    expect_type(simul$clutch_size_1, "integer")
    clutch_columns <- grep(
      "^clutch_(start|end|size)_[0-9]+$",
      names(simul),
      value = TRUE
    )
    clutch_ids <- unique(sub("^clutch_(start|end|size)_", "", clutch_columns))
    expected_clutch_order <- unlist(lapply(clutch_ids, function(i) {
      paste0("clutch_", c("start_", "end_", "size_"), i)
    }))
    expect_identical(clutch_columns, expected_clutch_order)

    simul <- simulate_life_history(results, event = "mortality")
    expect_type(simul$mortality_start, "double")
    expect_type(simul$mortality_end, "double")
    expect_true(nrow(simul) == 550)

    simul <- simulate_life_history(results, event = "maturity")
    expect_type(simul$maturity_start, "double")
    expect_type(simul$maturity_end, "double")
    expect_true(nrow(simul) == 550)
  })
})

test_that("censoring works for reproduction and validates block in newdata", {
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
    sex = "sex",
    sex_start = "sex_start",
    sex_end = "sex_end",
    maturity_start = "maturity_start",
    maturity_end = "maturity_end",
    clutchs = clutchs,
    mortality_start = "mortality_start",
    mortality_end = "mortality_end",
    covariates = c("par", "spore"),
    dist = data.frame(
      mortality = "wei",
      maturity = "gam",
      reproduction = "lgn"
    ),
    block = "geno",
    matclutch = FALSE
  )

  results <- lifelihood(
    lifelihoodData,
    config = path_config,
    raise_estimation_warning = FALSE
  )

  visits <- get_visits(lifelihoodData)
  expect_true(all(c("geno", "visit") %in% names(visits)))
  expect_error(
    simulate_life_history(
      results,
      event = "maturity",
      visits = visits,
      seed = 1
    ),
    "Event ages for `maturity`"
  )
  simulation_visits <- tidyr::expand_grid(
    geno = unique(df$geno),
    visit = seq(0, lifelihoodData$right_censoring_date)
  )

  sim_uncensored <- simulate_life_history(
    results,
    event = "maturity",
    seed = 1
  )
  expect_true(all(
    c("maturity_start", "maturity_end") %in% names(sim_uncensored)
  ))

  sim <- simulate_life_history(
    results,
    event = "reproduction",
    visits = simulation_visits,
    seed = 1
  )
  expect_identical(sim$geno, df$geno)
  expect_true(all(
    c(
      "maturity_start",
      "maturity_end",
      "mortality_start",
      "mortality_end",
      "clutch_start_1",
      "clutch_end_1",
      "clutch_size_1"
    ) %in%
      names(sim)
  ))
  expect_false(any(grepl("^clutch_[0-9]+$", names(sim))))
  size_cols <- grep("^clutch_size_[0-9]+$", names(sim), value = TRUE)
  no_repro_data <- rowSums(!is.na(sim[size_cols])) == 0
  # Individuals with no clutch-size data at all (e.g. males) must stay NA so
  # "no reproduction data" is distinct from a genuine zero-offspring female.
  expect_true(all(is.na(sim$total_n_offspring[no_repro_data])))
  expect_equal(
    sim$total_n_offspring[!no_repro_data],
    rowSums(sim[size_cols], na.rm = TRUE)[!no_repro_data]
  )

  sim_with_exact_dates <- simulate_life_history(
    results,
    event = "reproduction",
    remove_exact_clutch_dates = FALSE,
    visits = simulation_visits,
    seed = 1
  )
  expect_true(any(grepl(
    "^exact_clutch_date_[0-9]+$",
    names(sim_with_exact_dates)
  )))
  expect_false(any(grepl(
    "^clutch_[0-9]+$",
    names(sim_with_exact_dates)
  )))
  expect_equal(
    sim_with_exact_dates$total_n_offspring,
    sim$total_n_offspring
  )

  newdata_without_block <- df[1:5, c("par", "spore", "sex")]
  expect_error(
    simulate_life_history(
      results,
      event = "mortality",
      newdata = newdata_without_block,
      visits = visits
    ),
    "requires a `geno` column"
  )
})

test_that("truncated Poisson simulation handles invalid means", {
  expect_true(is.na(simulate_truncPois_single(0)))
  expect_true(is.na(simulate_truncPois_single(NA_real_)))

  draws <- simulate_truncPois(c(0, 0.5, NA_real_), n = 5)
  expect_true(all(is.na(draws[, 1])))
  expect_true(all(draws[, 2] >= 1L))
  expect_true(all(is.na(draws[, 3])))
})
