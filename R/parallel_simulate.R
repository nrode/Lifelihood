#' @title Simulate from a fitted model and refit it on the simulated data
#'
#' @param results A fitted `lifelihoodResults` object.
#' @param seed Integer seed for simulation and refitting.
#' @param visits Optional visit schedule used to censor the simulated events.
#' @param n_fit Number of optimization runs per simulated dataset.
#' @param MCMC,se.fit Settings passed to [lifelihood()] to obtain intervals.
#'
#' @return A fitted `lifelihoodResults` object for the simulated dataset.
#' @keywords internal
compare_simulation_with_model <- function(
  results,
  seed,
  visits,
  n_fit,
  MCMC,
  se.fit
) {
  withr::with_seed(seed, {
    events <- unique(results$effects$event)
    simulation <- simulate_life_history(
      results,
      event = events,
      visits = visits
    )

    simulated_data <- results$lifelihoodData
    censoring_date <- simulated_data$right_censoring_date
    for (event in intersect(events, c("maturity", "mortality"))) {
      columns <- paste0(event, c("_start", "_end"))
      if (is.null(visits)) {
        intervals <- to_integer_intervals(
          simulation[[columns[1]]],
          censoring_date
        )
        simulation[columns] <- intervals
      } else {
        simulation[[columns[2]]][is.na(simulation[[columns[
          2
        ]]])] <- censoring_date
      }
      simulated_data[columns] <- as.list(columns)
    }

    if ("reproduction" %in% events) {
      clutch_starts <- grep(
        "^clutch_start_[0-9]+$",
        names(simulation),
        value = TRUE
      )
      slots <- sub("^clutch_start_", "", clutch_starts)
      simulated_data$clutchs <- unlist(lapply(slots, function(slot) {
        paste0(c("clutch_start_", "clutch_end_", "clutch_size_"), slot)
      }))
      if (is.null(visits)) {
        for (start in clutch_starts) {
          end <- sub("start", "end", start)
          intervals <- to_integer_intervals(
            simulation[[start]],
            censoring_date,
            keep_na = TRUE
          )
          simulation[c(start, end)] <- intervals
        }
      }
    }

    simulated_data$df[names(simulation)] <- simulation
    lifelihood(
      lifelihoodData = simulated_data,
      config = results$config,
      param_bounds_df = results$param_bounds_df,
      n_fit = n_fit,
      MCMC = MCMC,
      prob = if (is.null(results$mcmc_prob)) {
        c(0.025, 0.975)
      } else {
        results$mcmc_prob
      },
      se.fit = se.fit,
      raise_estimation_warning = FALSE
    )
  })
}

#' @title Assess estimation quality by simulation
#'
#' @description
#' Runs a parametric bootstrap. For each seed, [simulate_life_history()] simulates
#' a dataset from the fitted model and [lifelihood()] refits the same model.
#' Each original coefficient serves as the reference value for that effect.
#'
#' @param results A fitted `lifelihoodResults` object from [lifelihood()].
#'   Group-by-group fits and fits with `matclutch = TRUE` are unsupported.
#' @param parallel_seeds A non-empty vector of integers. Each seed controls
#'   both simulation and refitting for one replicate.
#' @param visits Optional visit schedule, as documented in
#'   [simulate_life_history()]. With `NULL` (the default), simulated event ages
#'   are rounded outward to integer bounds for fitting.
#' @param estimator_properties Logical. Whether to compute estimator properties
#'   in addition to the simulated estimates.
#' @param n_fit Number of optimization runs per simulated dataset. Defaults to 3.
#'
#' @return
#' With `estimator_properties = FALSE`, a data frame with one row per effect
#' and one column per seed. With `TRUE`, a list containing this data frame as
#' `estimated_effects` and named vectors for `bias` (mean estimate minus
#' original estimate), `mse` (mean squared error), and `variance` (mean
#' squared deviation from the mean simulated estimate).
#'
#' If the original fit requested MCMC or standard errors, the list also
#' contains `mcmc_ci_coverage` or `se_ci_coverage`, respectively. Coverage is
#' the proportion of available refit intervals that contain the original
#' estimate, or `NA` when no interval is available for that effect. MCMC
#' coverage uses the original fit's quantile probabilities. Standard-error
#' coverage uses 95% normal intervals.
#' @export
parallel_simulation <- function(
  results,
  parallel_seeds,
  visits = NULL,
  estimator_properties = FALSE,
  n_fit = 3
) {
  check_lifelihoodResults(results)
  if (
    isTRUE(results$group_by_group) || isTRUE(results$lifelihoodData$matclutch)
  ) {
    stop(
      "Group-by-group fits and fits with `matclutch = TRUE` are unsupported.",
      call. = FALSE
    )
  }
  if (
    !is.numeric(parallel_seeds) ||
      !is.null(dim(parallel_seeds)) ||
      length(parallel_seeds) == 0L ||
      anyNA(parallel_seeds) ||
      any(abs(parallel_seeds) > .Machine$integer.max) ||
      any(parallel_seeds != trunc(parallel_seeds))
  ) {
    stop(
      "`parallel_seeds` must be a non-empty vector of integers.",
      call. = FALSE
    )
  }
  if (
    !is.numeric(n_fit) ||
      length(n_fit) != 1L ||
      is.na(n_fit) ||
      n_fit < 1L ||
      n_fit > .Machine$integer.max ||
      n_fit != trunc(n_fit)
  ) {
    stop("`n_fit` must be a positive integer.", call. = FALSE)
  }
  if (
    !is.logical(estimator_properties) ||
      length(estimator_properties) != 1L ||
      is.na(estimator_properties)
  ) {
    stop("`estimator_properties` must be TRUE or FALSE.", call. = FALSE)
  }

  expected <- coef(results)
  effect_names <- names(expected)
  MCMC <- if (estimator_properties && isTRUE(results$MCMC > 0)) {
    results$MCMC
  } else {
    0
  }
  se.fit <- estimator_properties && isTRUE(results$se.fit)
  simulations <- lapply(parallel_seeds, function(seed) {
    fit <- compare_simulation_with_model(
      results,
      seed,
      visits,
      n_fit,
      MCMC,
      se.fit
    )
    fit_effects <- coef(fit)
    if (
      anyDuplicated(names(fit_effects)) ||
        !setequal(effect_names, names(fit_effects))
    ) {
      stop(
        "Refit for seed ",
        seed,
        " returned a different set of coefficients.",
        call. = FALSE
      )
    }
    estimate <- fit_effects[effect_names]
    output <- list(estimate = estimate)
    if (MCMC > 0) {
      ci <- fit$mcmc_ci
      if (is.null(ci)) {
        output$mcmc_covered <- rep(NA, length(expected))
      } else {
        index <- match(effect_names, ci$name)
        output$mcmc_covered <- ci$mcmc_lower[index] <= expected &
          expected <= ci$mcmc_upper[index]
      }
    }
    if (se.fit) {
      margin <- if (is.null(fit$se)) {
        NA_real_
      } else {
        stats::qnorm(0.975) * fit$se[effect_names]
      }
      output$se_covered <- abs(estimate - expected) <= margin
    }
    output
  })

  estimates <- do.call(cbind, lapply(simulations, "[[", "estimate"))
  colnames(estimates) <- paste0("sim_", seq_along(simulations))
  estimated_effects <- as.data.frame(estimates)
  if (!estimator_properties) {
    return(estimated_effects)
  }

  errors <- estimates - expected
  bias <- rowMeans(errors)
  output <- list(
    estimated_effects = estimated_effects,
    bias = bias,
    mse = rowMeans(errors^2),
    variance = rowMeans((errors - bias)^2)
  )
  coverage <- function(field) {
    intervals <- do.call(cbind, lapply(simulations, "[[", field))
    proportion <- rowMeans(intervals, na.rm = TRUE)
    proportion[is.nan(proportion)] <- NA_real_
    stats::setNames(proportion, effect_names)
  }
  if (MCMC > 0) {
    output$mcmc_ci_coverage <- coverage("mcmc_covered")
  }
  if (se.fit) {
    output$se_ci_coverage <- coverage("se_covered")
  }
  output
}
