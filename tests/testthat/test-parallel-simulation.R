test_that("bootstrap diagnostics align estimates and intervals by effect name", {
  results <- structure(
    list(
      effects = data.frame(name = c("a", "b"), estimation = c(2, 5)),
      MCMC = 100,
      se.fit = TRUE
    ),
    class = "lifelihoodResults"
  )

  local_mocked_bindings(
    compare_simulation_with_model = function(
      results,
      seed,
      visits,
      n_fit,
      MCMC,
      se.fit
    ) {
      expect_equal(n_fit, 2)
      expect_equal(MCMC, 100)
      expect_true(se.fit)
      structure(
        list(
          effects = data.frame(
            name = c("b", "a"),
            estimation = c(6, seed * 2 + 1)
          ),
          mcmc_ci = data.frame(
            name = c("b", "a"),
            mcmc_lower = c(NA_real_, seed),
            mcmc_upper = c(NA_real_, seed + 2)
          ),
          se = c(b = 0.1, a = 1)
        ),
        class = "lifelihoodResults"
      )
    }
  )
  output <- parallel_simulation(
    results,
    c(1, 3),
    estimator_properties = TRUE,
    n_fit = 2
  )

  expect_equal(
    output$estimated_effects,
    data.frame(sim_1 = c(3, 6), sim_2 = c(7, 6), row.names = c("a", "b"))
  )
  expect_equal(output$bias, c(a = 3, b = 1))
  expect_equal(output$mse, c(a = 13, b = 1))
  expect_equal(output$variance, c(a = 4, b = 0))
  expect_equal(output$mcmc_ci_coverage, c(a = 0.5, b = NA_real_))
  expect_equal(output$se_ci_coverage, c(a = 0.5, b = 0))
  expect_error(parallel_simulation(results, integer()), "non-empty vector")
  expect_error(parallel_simulation(results, 1, n_fit = 0), "positive integer")
})

test_that("mortality bootstrap refits with reproducible seeds and custom columns", {
  data <- as_lifelihoodData(
    df = data.frame(
      sex = rep(0, 60),
      sex_start = 0,
      sex_end = 1,
      last_alive = 20:79,
      first_dead = 21:80,
      block = 1
    ),
    sex = "sex",
    sex_start = "sex_start",
    sex_end = "sex_end",
    mortality_start = "last_alive",
    mortality_end = "first_dead",
    dist = data.frame(mortality = "exp"),
    covariates = character(),
    block = "block"
  )
  results <- lifelihood(
    data,
    config = list(mortality = list(expt_death = 1)),
    seeds = 1:4,
    raise_estimation_warning = FALSE
  )
  visits <- data.frame(block = 1, visit = 0:2000)
  first <- parallel_simulation(results, c(101, 102), visits, n_fit = 1)
  second <- parallel_simulation(results, c(101, 102), visits, n_fit = 1)
  expect_identical(first, second)
  expect_equal(dim(first), c(1, 2))
  expect_identical(rownames(first), names(coef(results)))
  expect_false(identical(first$sim_1, first$sim_2))

  output <- parallel_simulation(
    results,
    101,
    estimator_properties = TRUE,
    n_fit = 1
  )
  expect_named(output, c("estimated_effects", "bias", "mse", "variance"))
  expect_true(all(is.finite(output$bias)))
  expect_equal(unname(output$variance), 0)

  results <- lifelihood(
    data,
    config = list(mortality = list(expt_death = 1)),
    seeds = 1:4,
    raise_estimation_warning = FALSE,
    MCMC = 100,
    prob = c(0.1, 0.9),
    se.fit = TRUE
  )
  expect_equal(results$mcmc_prob, c(0.1, 0.9))
  expect_identical(mcmc(results), results$mcmc_sample)
  expect_equal(
    c(results$mcmc_ci$mcmc_lower, results$mcmc_ci$mcmc_upper),
    as.numeric(stats::quantile(mcmc(results)[[1]], c(0.1, 0.9)))
  )
  expect_named(results$se, names(coef(results)))
  output <- parallel_simulation(
    results,
    101,
    visits,
    estimator_properties = TRUE,
    n_fit = 1
  )
  expect_true(all(output$mcmc_ci_coverage %in% c(0, 1)))
  expect_true(all(output$se_ci_coverage %in% c(0, 1)))
})
