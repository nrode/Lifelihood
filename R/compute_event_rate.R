#' @title Compute fitted mortality rate
#'
#' @description
#' Calculate the empirical mortality rate over a given interval
#' on some new data.
#'
#' @param lifelihoodResults output of [lifelihood()].
#' @param interval_width The interval width used to calculate the
#' event rate. For instance, if the time unit for deaths in
#' the original dataset is days and `interval_width` is set to 10,
#' the event rate will be calculated every 10 days for each group.
#' @param event Which event to compute? Must be one of "mortality", "maturity", "reproduction".
#' @param newdata Optional `data.frame` providing covariate values for prediction.
#' If `NULL`, the original model data are used.
#' @param max_time The maximum time for calculating the event
#' rate. If set to NULL, the time of the last observed death is used.
#' @param groupby One or multiple covariates used to group the computation.
#' @param mcmc.ci.fit Whether or not to retrieve MCMC CI estimations.
#'
#' @return A data frame with three columns: `Interval` (time interval, based
#' on `interval_width` value), group (identifier of a given subgroup,
#' or "Overall" if groupby = NULL), and Event_rate (event rate
#' over the interval).
#' Note that for reproduction event, the first reproduction event of
#' each individual cannot be computed if maturity was not observed (i.e. mat_clutch is true)
#' When the interval between the last reproduction event of an individual
#' and their death is greater than `interval_width` the individuals are
#' included in the computation of reproduction rate
#'
#' @import dplyr
#' @examples
#' df <- datapierrick |>
#'tibble::as_tibble() |>
#'  dplyr::mutate(par = as.factor(par))
#'
#' # name of the columns of the clutchs into a single vector
#'clutchs <- generate_clutch_vector(28)
#'dataLFH <- as_lifelihoodData(
#'  df = df,
#'  sex = "sex",
#'  sex_start = "sex_start",
#'  sex_end = "sex_end",
#'  maturity_start = "maturity_start",
#'  maturity_end = "maturity_end",
#'  clutchs = clutchs,
#'  mortality_start = "mortality_start",
#'  mortality_end = "mortality_end",
#'  matclutch = FALSE,
#'  covariates = c("par", "geno"),
#'  dist = data.frame(mortality = "wei", maturity = "gam", reproduction = "lgn")
#')
#' results <- lifelihood(
#'lifelihoodData = dataLFH,
#'config = list(
#'  mortality = list(expt_death = "par", survival_param2 = 1),
#'  maturity = list(expt_maturity = 1, maturity_param2 = 1),
#'  reproduction = list(
#'    expt_reproduction = 1,
#'    reproduction_param2 = 1,
#'    n_offspring = 1
#'  )
#'),
#'seeds = c(1, 2, 3, 4)
#')
#' fitted_emergence_rate <- compute_fitted_event_rate(
#'  lifelihoodResults = results,
#'  interval_width = 5,
#'  event = c("mortality"),
#'  max_time=150,
#'  groupby=c("par"))|>
#'  dplyr::mutate(sex = "sex=all")
#'
#' p <- fitted_emergence_rate |>
#'  ggplot2::ggplot(
#'    ggplot2::aes(
#'      x = Mean_Interval,
#'      y = Event_Rate,
#'      color = par,
#'      shape = par
#'    )
#'  )+
#'  ggplot2::geom_point()+
#'  ggplot2::geom_line(linewidth=0.5)+
#'  ggplot2::xlab("Time (days)")+
#'  ggplot2::ylab("Fitted mortality rate over 5 day-periods")+
#'  ggplot2::facet_wrap(ggplot2::vars(sex, par), labeller = "label_both")
#' p
#'
#' @export
compute_fitted_event_rate <- function(
  lifelihoodResults,
  interval_width,
  event = c("mortality", "maturity", "reproduction"),
  newdata = NULL,
  max_time = NULL,
  groupby = NULL,
  mcmc.ci.fit = FALSE
) {
  event <- match.arg(event)
  check_lifelihoodResults(lifelihoodResults)
  if (!event %in% names(lifelihoodResults$dist)) {
    stop(
      "The `",
      event,
      "` event was not fitted in these results.",
      call. = FALSE
    )
  }
  require_event_data(lifelihoodResults$lifelihoodData, event)
  if (
    !is.null(newdata) &&
      !lifelihoodResults$lifelihoodData$sex %in% colnames(newdata)
  ) {
    stop(
      paste(
        "Dataframe provided as argument `newdata` should include a column for the sex of individuals with the following name :",
        lifelihoodResults$lifelihoodData$sex
      )
    )
  }
  if (isTRUE(lifelihoodResults$group_by_group)) {
    stop(
      "compute_fitted_event_rate() is not supported for group_by_group results. ",
      "Use coef() to access per-group estimates."
    )
  }

  lifelihoodData <- lifelihoodResults$lifelihoodData
  fitted_params <- names(lifelihoodResults$formula)

  if (event == "mortality") {
    end_col <- lifelihoodData$mortality_end
    family <- lifelihoodData$dist[["mortality"]]
    covar <- c(
      lifelihoodResults$formula$expt_death,
      lifelihoodResults$formula$survival_param2
    ) |>
      unique() |>
      setdiff("intercept")

    if ("ratio_expt_death" %in% fitted_params) {
      covar_sex <- c(lifelihoodData$sex, covar)
      if (!(lifelihoodData$sex %in% groupby)) {
        warning(
          "Sex covariate fitted for ratio_expt_death but ",
          "not included in `groupby` argument. Include '",
          lifelihoodData$sex,
          "' if you want separate plots for males and females."
        )
      }
    } else {
      covar_sex <- covar
    }
  } else if (event == "maturity") {
    end_col <- lifelihoodData$maturity_end
    family <- lifelihoodData$dist[["maturity"]]
    covar <- c(
      lifelihoodResults$formula$expt_maturity,
      lifelihoodResults$formula$maturity_param2
    ) |>
      unique() |>
      setdiff("intercept")

    if ("ratio_expt_maturity" %in% fitted_params) {
      if (!(lifelihoodData$sex %in% groupby)) {
        warning(
          "Sex covariate fitted for ratio_expt_maturity but ",
          "not included in `groupby` argument. Include '",
          lifelihoodData$sex,
          "' if you want separate plots for males and females."
        )
      }
      covar_sex <- c(lifelihoodData$sex, covar)
    } else {
      covar_sex <- covar
    }
  } else if (event == "reproduction") {
    family <- lifelihoodData$dist[["reproduction"]]
    covar_sex <- c(
      lifelihoodResults$formula$expt_reproduction,
      lifelihoodResults$formula$reproduction_param2
    ) |>
      unique() |>
      setdiff("intercept")
  }

  if (!all(groupby %in% covar_sex)) {
    missing_vars <- groupby[!groupby %in% covar_sex]
    stop(
      "`groupby` argument contains invalid values. ",
      paste0(
        "Covariate(s) `",
        paste0(missing_vars, collapse = ", "),
        "` not fitted for event `",
        event,
        "` in the `lifelihoodResults` object provided"
      ),
      ".\n",
      paste0(
        "Fitted covariate(s) for` ",
        event,
        "` event: ",
        paste0(covar, collapse = ", ")
      )
    )
  }

  if (is.null(max_time)) {
    if (event == "reproduction") {
      reproduction_intervals <- compute_reproduction_intervals(
        lifelihoodData,
        verbose = FALSE
      )
      sorted_values <- sort(
        unique(reproduction_intervals[["clutch_end"]]),
        decreasing = TRUE,
        na.last = NA
      )
    } else {
      sorted_values <- sort(
        unique(lifelihoodData$df[[end_col]]),
        decreasing = TRUE,
        na.last = NA
      )
    }

    if (sorted_values[1] == lifelihoodData$right_censoring_date) {
      max_time <- sorted_values[2]
    } else {
      max_time <- sorted_values[1]
    }
  }

  n_intervals <- ceiling(max_time / interval_width) - 1

  if (is.null(newdata)) {
    params <- setNames(
      lapply(covar_sex, function(x) levels(as.factor(lifelihoodData$df[[x]]))),
      covar_sex
    )

    params$time <- seq(
      from = 0,
      to = (n_intervals - 1) * interval_width,
      by = interval_width
    )

    newdata <- expand.grid(params) |>
      relocate(time)

    if (lifelihoodData$sex %in% covar_sex) {
      newdata[[lifelihoodData$sex]] <- as.numeric(as.character(
        newdata[[lifelihoodData$sex]]
      ))
    }

    newdata <- newdata |>
      dplyr::mutate(
        Interval_start = time,
        Interval_end = time + interval_width,
        Mean_Interval = time + interval_width / 2
      )
  }

  if (!is.null(groupby)) {
    ## Remove interactions not present in original dataset
    newdata <- newdata |>
      dplyr::mutate(Group_tmp = interaction(newdata[groupby])) |>
      dplyr::filter(
        Group_tmp %in% unique(interaction(lifelihoodData$df[groupby]))
      ) |>
      dplyr::select(-Group_tmp)

    newdata <- newdata |>
      dplyr::arrange(across(all_of(groupby))) |>
      dplyr::mutate(across(
        all_of(groupby),
        ~ paste0(cur_column(), "=", .),
        .names = "{.col}_tmp"
      )) |>
      tidyr::unite("group", all_of(paste0(groupby, "_tmp")), sep = ".")
  } else {
    newdata$group <- "Overall"
  }

  newdata$group <- as.factor(newdata$group)

  if (event == "mortality") {
    parameter_name1 <- "expt_death"
    parameter_name2 <- "survival_param2"
  } else if (event == "maturity") {
    parameter_name1 <- "expt_maturity"
    parameter_name2 <- "maturity_param2"
  } else if (event == "reproduction") {
    parameter_name1 <- "expt_reproduction"
    parameter_name2 <- "reproduction_param2"
  }

  param1 <- prediction(
    object = lifelihoodResults,
    parameter_name = parameter_name1,
    newdata = newdata,
    mcmc.fit = mcmc.ci.fit,
    type = "response"
  )

  if (family == "exp") {
    # Exponential event rates use only param1. Match the MCMC sample dimensions
    # so the same sample-wise calculation can be used for every family.
    param2 <- if (mcmc.ci.fit) {
      matrix(NA_real_, nrow = nrow(param1), ncol = ncol(param1))
    } else {
      NULL
    }
  } else {
    param2 <- prediction(
      object = lifelihoodResults,
      parameter_name = parameter_name2,
      newdata = newdata,
      mcmc.fit = mcmc.ci.fit,
      type = "response"
    )
  }

  if (mcmc.ci.fit) {
    # param1 and param2 are data.frames with MCMC samples in columns
    # We need to compute event rate for each MCMC sample
    n_samples <- ncol(param1)
    n_obs <- nrow(param1)

    # Initialize matrix to store event rates for all MCMC samples
    Event_Rate <- matrix(NA, nrow = n_obs, ncol = n_samples)

    # Compute event rate for each MCMC sample
    for (i in 1:n_samples) {
      Event_Rate[, i] <- prob_event_interval_dt(
        t = newdata$time,
        dt = interval_width,
        param1 = param1[, i],
        param2 = param2[, i],
        family = family
      )
    }

    mcmc.ci <- t(apply(
      Event_Rate,
      MARGIN = 1,
      FUN = quantile,
      probs = c(0.025, 0.975),
      na.rm = TRUE
    ))
    colnames(mcmc.ci) <- c("CI_2.5%", "CI_97.5%")

    newdata <- newdata |>
      mutate(
        mcmc_sample_size = rowSums(!is.na(Event_Rate)),
        Event_Rate = rowMeans(Event_Rate, na.rm = TRUE)
      ) |>
      bind_cols(mcmc.ci)
  } else {
    newdata$Event_Rate <- prob_event_interval_dt(
      t = newdata$time,
      dt = interval_width,
      param1 = param1,
      param2 = param2,
      family = family
    )
  }

  if (event == "reproduction") {
    newdata$n_offspring <- prediction(
      lifelihoodResults,
      parameter_name = "n_offspring",
      newdata = newdata,
      type = "response"
    )
  }

  if (lifelihoodData$sex %in% covar_sex) {
    newdata[[lifelihoodData$sex]] <- as.factor(
      newdata[[lifelihoodData$sex]]
    )
  }

  return(newdata)
}

#' @title Compute empirical event rate
#'
#' @description
#' Calculate the empirical event rate over a given interval.
#'
#' @param lifelihoodData `lifelihoodData` object created with
#' [as_lifelihoodData()].
#' @param interval_width The interval width used to calculate the
#' event rate. For instance, if the time unit for deaths in
#' the original dataset is days and `interval_width` is set to 10,
#' the event rate will be calculated every 10 days for each group.
#' @param event Which event to compute? Must be one of "mortality",
#' "maturity", "reproduction".
#' @param max_time The maximum time for calculating the event rate.
#' If set to NULL, the time of the last observed death is used.
#' @param min_sample_size The minimum number of individuals alive
#' at the beggining of a time interval for computing the observed
#' event rate.
#' @param groupby One or multiple factors used to define a group
#' for which the event rate will be computed.
#' If NULL, calculates a single overall rate. If `"all"`,
#' calculates rate over each combination of all factors
#' Otherwise must be a character or character vector with factors
#' names.
#'
#' @return A data frame with three columns: `Interval` (time interval, based
#' on `interval_width` value), group (identifier of a given subgroup,
#' or "Overall" if groupby = NULL), and Event_rate (event rate
#' at this time).
#'
#' @importFrom dplyr mutate if_else select
#' @examples
#' df <- datapierrick |>
#'tibble::as_tibble() |>
#'  dplyr::mutate(par = as.factor(par))
#'
#' # name of the columns of the clutchs into a single vector
#'clutchs <- generate_clutch_vector(28)
#'dataLFH <- as_lifelihoodData(
#'  df = df,
#'  sex = "sex",
#'  sex_start = "sex_start",
#'  sex_end = "sex_end",
#'  maturity_start = "maturity_start",
#'  maturity_end = "maturity_end",
#'  clutchs = clutchs,
#'  mortality_start = "mortality_start",
#'  mortality_end = "mortality_end",
#'  matclutch = FALSE,
#'  covariates = c("par", "geno"),
#'  dist = data.frame(mortality = "wei", maturity = "gam", reproduction = "lgn")
#')
#' observed_emergence_rate <- compute_observed_event_rate(
#'  lifelihoodData = dataLFH,
#'  interval_width = 5,
#'  event = c("mortality"),
#'  min_sample_size = 1,
#'  max_time=150,
#'  groupby=c("par"))
#' p <- observed_emergence_rate |>
#'  ggplot2::ggplot(
#'    ggplot2::aes(
#'      x = Mean_Interval,
#'      y = Event_Rate,
#'      color = par,
#'      shape = par
#'    )
#'  )+
#'  ggplot2::geom_point()+
#'  ggplot2::geom_line(linewidth=0.5)+
#'  ggplot2::xlab("Time (days)")+
#'  ggplot2::ylab("Observed mortality rate over 5 day-periods")+
#'  ggplot2::facet_wrap(ggplot2::vars(par), labeller = "label_both")
#' p
#'
#' @export
compute_observed_event_rate <- function(
  lifelihoodData,
  interval_width,
  event = c("mortality", "maturity", "reproduction"),
  max_time = NULL,
  min_sample_size = 1,
  groupby = NULL
) {
  event <- match.arg(event)
  check_lifelihoodData(lifelihoodData)
  require_event_data(lifelihoodData, event)
  groupby <- validate_groupby_arg(lifelihoodData, groupby)

  # Select event-specific columns
  if (event == "reproduction") {
    # Extract clutch column names - pattern is start, end, size repeated
    clutch_cols <- lifelihoodData$clutchs
    n_clutches <- length(clutch_cols) / 3
    start_cols <- clutch_cols[seq(1, length(clutch_cols), by = 3)]
    end_cols <- clutch_cols[seq(2, length(clutch_cols), by = 3)]
    size_cols <- clutch_cols[seq(3, length(clutch_cols), by = 3)]

    # Use death columns for determining alive status.
    # Start_col and death_col are defined after for
    # reproduction event.
    mortality_start_col <- lifelihoodData$mortality_start
    mortality_end_col <- lifelihoodData$mortality_end
    maturity_start_col <- lifelihoodData$maturity_start
    maturity_end_col <- lifelihoodData$maturity_end
    start_col <- "clutch_start"
    end_col <- "clutch_end"
  } else if (event == "mortality") {
    start_col <- lifelihoodData$mortality_start
    end_col <- lifelihoodData$mortality_end
  } else if (event == "maturity") {
    start_col <- lifelihoodData$maturity_start
    end_col <- lifelihoodData$maturity_end
  }

  newdata <- lifelihoodData$df
  right_censoring_date <- lifelihoodData$right_censoring_date

  if (event == "reproduction") {
    # since reproduction can occur multiple times for each individual,
    # we handle them as one reproduction = one event.
    # Each event is the difference between 2 reproduction events OR
    # between the death and the last reproduction (right censoring of
    # unobserved reproductions that could have occurred after death).
    newdata <- compute_reproduction_intervals(lifelihoodData)
  }

  if (is.null(max_time)) {
    sorted_values <- sort(
      unique(newdata[[end_col]]),
      decreasing = TRUE,
      na.last = NA
    )

    if (sorted_values[1] == right_censoring_date) {
      max_time <- sorted_values[2]
    } else {
      max_time <- sorted_values[1]
    }
  }

  n_intervals <- ceiling(max_time / interval_width)

  if (!is.null(groupby)) {
    ## Add group column to newdata
    newdata <- newdata |>
      dplyr::arrange(across(all_of(groupby))) |>
      dplyr::mutate(across(
        all_of(groupby),
        ~ paste0(cur_column(), "=", .),
        .names = "{.col}_tmp"
      )) |> ## Add the name of the columns to the group
      tidyr::unite(
        "group",
        all_of(paste0(groupby, "_tmp")),
        sep = ".",
        remove = FALSE
      ) |>
      dplyr::mutate(group = as.factor(group))

    groups <- levels(newdata$group)
    # creates a empty dataframe where the estimated event rates will be stored
    params <- setNames(
      lapply(groupby, function(x) levels(as.factor(lifelihoodData$df[[x]]))),
      groupby
    )
    params$time <- seq(
      from = 0,
      to = (n_intervals - 1) * interval_width,
      by = interval_width
    )

    event_rate <- expand.grid(params) |> dplyr::relocate(time)

    event_rate <- event_rate |>
      dplyr::mutate(across(
        all_of(groupby),
        ~ paste0(cur_column(), "=", .),
        .names = "{.col}_tmp"
      )) |>
      tidyr::unite("group", all_of(paste0(groupby, "_tmp")), sep = ".") |>
      dplyr::filter(group %in% groups) |>
      dplyr::mutate(group = as.factor(group))
  } else {
    newdata$group <- "Overall"
    groups <- "Overall"
    event_rate <- expand.grid(
      time = seq(
        from = 0,
        to = n_intervals * interval_width,
        by = interval_width
      ),
      group = "Overall"
    )
  }

  event_rate <- event_rate |>
    dplyr::mutate(
      Interval_start = time,
      Interval_end = time + interval_width,
      Mean_Interval = time + interval_width / 2
    )

  event_rate$Event_Rate <- 0

  # Main counting loop
  for (grp in groups) {
    group_data <- newdata[newdata$group == grp, ]

    for (i in 1:n_intervals) {
      interval_start <- (i - 1) * interval_width
      interval_end <- i * interval_width

      # Number of individuals alive/immature/non-reproducing at the beggining of the time interval
      num_start <- sum(
        group_data[[start_col]] >= interval_start &
          (group_data[[end_col]] != right_censoring_date |
            (group_data[[end_col]] == right_censoring_date &
              group_data[[start_col]] >= interval_end))
      )
      # Number of individuals dead/mature/that reproduced at the end of the time interval
      num_failures <- sum(
        group_data[[start_col]] >= interval_start &
          group_data[[end_col]] <= interval_end
      )

      event_rate$Event_Rate[
        event_rate$time == interval_start & event_rate$group == grp
      ] <- if (num_start > min_sample_size) num_failures / num_start else NA
    }
  }

  if (is.null(groupby)) {
    event_rate <- dplyr::select(event_rate, -group)
  }

  return(event_rate)
}

#' @title Compute time interval between clutches
#'
#' @description
#' This function computes the time interval between consecutive clutches
#' and add censored unobserved last clutch between the last clutch and time
#' of death unless the time of death is right censored. It also removes
#' individuals that never reproduced.
#'
#' @param lifelihoodData Ouput of [as_lifelihoodData()]
#' @param verbose Boolean whether to print messages during the computation process (default=TRUE)
#'
#' @return A data frame containing the time intervals between consecutive clutches, starting from maturity.
#'
#' @export
compute_reproduction_intervals <- function(lifelihoodData, verbose = TRUE) {
  check_lifelihoodData(lifelihoodData)
  require_event_data(lifelihoodData, "reproduction")

  # Extract clutch column names - pattern is start, end, size repeated
  clutch_cols <- lifelihoodData$clutchs
  n_clutches <- length(clutch_cols) / 3
  start_cols <- clutch_cols[seq(1, length(clutch_cols), by = 3)]
  end_cols <- clutch_cols[seq(2, length(clutch_cols), by = 3)]
  size_cols <- clutch_cols[seq(3, length(clutch_cols), by = 3)]

  right_censoring_date <- lifelihoodData$right_censoring_date
  newdata <- lifelihoodData$df

  # Use death columns for determining alive status.
  # Start_col and death_col are defined after for
  # reproduction event.
  mortality_start_col <- lifelihoodData$mortality_start
  mortality_end_col <- lifelihoodData$mortality_end
  maturity_start_col <- lifelihoodData$maturity_start
  maturity_end_col <- lifelihoodData$maturity_end

  id_removed <- which(
    newdata[, lifelihoodData$maturity_end] == right_censoring_date
  )
  if (length(id_removed) > 0 && verbose) {
    message(glue(
      "Removed individuals {paste0(id_removed, collapse=', ')} with no reproduction events"
    ))
  }

  # Identify individuals whose time of death is right censored
  id_censored <- as.vector(newdata[, mortality_end_col] == right_censoring_date)
  if (length(id_censored) > 0 && verbose) {
    message(glue(
      "The death of individuals {paste0(which(id_censored), collapse=', ')} is right censored. No \"unobserved\" last clutch considered."
    ))
  }
  newdata <- newdata |>
    mutate(
      mortality_end_censored = if_else(
        id_censored,
        NA,
        !!as.symbol(mortality_end_col)
      )
    )
  diff_death <- (newdata[, mortality_start_col] +
    newdata[, "mortality_end_censored"]) /
    2

  ## Add 2 columns for unobserved clutches before death
  diff_death <- diff_death |>
    as_tibble() |>
    mutate(last_clutch_interval = NA, last_clutch_interval2 = NA) |>
    relocate(
      last_clutch_interval,
      last_clutch_interval2,
      .before = everything()
    )

  ## Add maturity (matclutch=false) or first reproduction (matclutch=true) as first event
  clutch_time <- bind_cols(
    (newdata[, maturity_start_col] + newdata[, maturity_end_col]) / 2,
    (newdata[, start_cols] + newdata[, end_cols]) / 2,
    diff_death
  )

  # Add an unobserved clutch after all observed clutches,
  # which is right censored by age at death (i.e. the last column of the dataset).
  clutch_time[] <- t(apply(clutch_time, 1, function(row) {
    i <- which(is.na(row))[1]
    row[i] <- row[length(row)]
    row
  }))
  clutch_time <- clutch_time[, -ncol(clutch_time)]

  # Define newdata using with reproduction data in the same data format as "maturity" and "mortality" data
  newdata <- clutch_time |>
    t() |>
    diff() |> # transpose is required to diff() by columns instead of rows
    t() |>
    bind_cols(newdata |> select(lifelihoodData$covariates)) |>
    mutate(id = seq_len(nrow(clutch_time))) |>
    relocate(id) |>
    # We remove individuals that never reproduced (maturity right censored)
    filter(!(id %in% id_removed)) |>
    pivot_longer(
      cols = all_of(c(
        start_cols,
        "last_clutch_interval",
        "last_clutch_interval2"
      ))
    ) |>
    mutate(
      clutch_end = if_else(
        # Specify the right censoring of the last unobserved clutch
        # of each individual which always followed by a NA reproduction
        # event unless the last clutch is observed (time of death is right censored)
        is.na(lead(value)) & !(id %in% which(id_censored)),
        right_censoring_date,
        value
      )
    ) |>
    filter(!is.na(value)) |>
    filter(value != 0) |> ## Remove data from individual whose last reproduction and death occured over the same time interval
    rename(clutch_start = "value")

  return(newdata)
}

#' @title Check that the `groupby` argument is valid
#'
#' @description
#' Check that `groupby` has an expected value and return it.
#'
#' @inheritParams lifelihood
#' @param groupby vector of covariate(s) over which mortality rate should be
#' computed (default is `NULL`).
#' - If NULL, calculates a single overall mortality rate.
#' - If `"all"`, calculates mortality rate over each combination
#' of covariates including the column for sex listed in the
#' `lifelihoodData` object provided (`lifelihoodData$covariates` and
#' `lifelihoodData$sex`).
#' - Otherwise must be a character (`"covariate1"`) or a
#' character vector (`c("covariate1", "covariate2")`).
#' Note that the function will consider continuous covariates as factors
#'
#' @returns The valid `groupby` value
#'
#' @keywords internal
validate_groupby_arg <- function(lifelihoodData, groupby) {
  if (is.null(groupby)) {
    return(NULL)
  } else if (length(groupby) == 1 && groupby == "all") {
    return(c(lifelihoodData$covariates, lifelihoodData$sex))
  } else {
    covariates_sex <- c(lifelihoodData$covariates, lifelihoodData$sex)

    if (!all(groupby %in% covariates_sex)) {
      missing_vars <- groupby[!groupby %in% covariates_sex]
      stop(
        "`groupby` argument contains invalid values. ",
        "These are not in the covariates of the `lifelihoodData` object: ",
        paste0(missing_vars, collapse = ", "),
        ".\n",
        "Valid covariates are: ",
        paste0(covariates_sex, collapse = ", ")
      )
    } else {
      return(groupby)
    }
  }
}
