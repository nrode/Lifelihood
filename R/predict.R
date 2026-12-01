#' @title Prediction from a lifelihood model at new data values
#'
#' @description
#' S3 method used to make predictions using `lifelihoodResults` objects, i.e. results from [lifelihood()].
#'
#' @param object output of [lifelihood()]
#' @param parameter_name A string, or vector of strings, specifying the name(s)
#'   of the parameter(s) for which to make the prediction. Each name must be
#'   one of `unique(lifelihoodResults$effects$parameter)`.
#' @param newdata Data for prediction. If absent, predictions are for each individual in the original dataset provided by the user.
#' @param mcmc.fit Whether to return predictions based on the fitted MCMC
#'   samples. Requires fitting the model with `MCMC > 0`.
#' @param type The type of the predicted value: if type="response," predictions are on the original data scale; if type="link,"  predictions are on the lifelihood scale.
#' @param se.fit Whether or not to include standard errors in the prediction (computed on the response scale using the delta method).
#' @param keep_mcmc_samples Whether or not to also retrieve MCMC samples in output. If `TRUE`, output is a list with 2 elements: pred and mcmc_samples.
#' @param .warning_ratio_male Whether to warn when male predictions for
#'   `expt_death` are identical to female predictions on the link scale.
#'
#' @return For a single parameter, a vector or list containing the predicted
#'   values for the parameter. For multiple parameters, a data frame with one
#'   column per parameter, or a list containing parameter-prefixed data frames
#'   when MCMC samples are kept.
#'
#' @importFrom stats formula model.frame model.matrix terms
#'
#' @examples
#' df <- datapierrick |>
#'   dplyr::mutate(
#'     par = as.factor(par),
#'     spore = as.factor(spore)
#'   )
#'
#' clutchs <- generate_clutch_vector(28)
#'
#' dataLFH <- as_lifelihoodData(
#'   df = df,
#'   sex = "sex",
#'   sex_start = "sex_start",
#'   sex_end = "sex_end",
#'   maturity_start = "maturity_start",
#'   maturity_end = "maturity_end",
#'   clutchs = clutchs,
#'   mortality_start = "mortality_start",
#'   mortality_end = "mortality_end",
#'   covariates = c("par", "spore"),
#'   matclutch = FALSE,
#'   dist = data.frame(mortality = "wei", maturity = "gam", reproduction = "lgn")
#' )
#'
#' results <- lifelihood(
#'   lifelihoodData = dataLFH,
#'   config = list(
#'     mortality = list(expt_death = "par + spore", survival_param2 = 1)
#'   ),
#'   seeds = c(1, 2, 3, 4),
#'   raise_estimation_warning = FALSE
#' )
#'
#' prediction(results, "expt_death")
#' prediction(results, "expt_death", type = "response")
#'
#' # predict on new data
#' newdata <- data.frame(
#'   par = c(0, 1, 2, 0, 1, 2),
#'   spore = c(0, 1, 0, 1, 0, 1)
#' )
#' newdata$par <- factor(newdata$par)
#' newdata$spore <- factor(newdata$spore)
#' prediction(results, "expt_death", newdata)
#' prediction(results, "expt_death", newdata, type = "response")
#' @export
prediction <- function(
  object,
  parameter_name,
  newdata = NULL,
  mcmc.fit = FALSE,
  keep_mcmc_samples = FALSE,
  type = c("link", "response"),
  se.fit = FALSE,
  .warning_ratio_male = TRUE
) {
  check_lifelihoodResults(object)

  if (isTRUE(object$group_by_group)) {
    stop(
      "prediction() is not supported for group_by_group results. ",
      "Use coef() to access per-group estimates."
    )
  }

  if (length(parameter_name) > 1) {
    if (!isTRUE(mcmc.fit) && isTRUE(keep_mcmc_samples)) {
      warning(
        "`keep_mcmc_samples = TRUE` has no effect when `mcmc.fit = FALSE`. ",
        "MCMC samples are only returned when `mcmc.fit = TRUE`."
      )
    }

    predictions <- lapply(parameter_name, function(parameter) {
      prediction(
        object = object,
        parameter_name = parameter,
        newdata = newdata,
        mcmc.fit = mcmc.fit,
        keep_mcmc_samples = isTRUE(mcmc.fit) && isTRUE(keep_mcmc_samples),
        type = type,
        se.fit = se.fit,
        .warning_ratio_male = .warning_ratio_male
      )
    })

    prefix_columns <- function(data, parameter) {
      names(data) <- paste0(parameter, "_", names(data))
      data
    }

    if (isTRUE(mcmc.fit) && isTRUE(keep_mcmc_samples)) {
      pred <- lapply(seq_along(predictions), function(index) {
        prefix_columns(predictions[[index]]$pred, parameter_name[[index]])
      }) |>
        bind_cols()
      mcmc_samples <- lapply(seq_along(predictions), function(index) {
        prefix_columns(
          predictions[[index]]$mcmc_samples,
          parameter_name[[index]]
        )
      }) |>
        bind_cols()

      return(list(pred = pred, mcmc_samples = mcmc_samples))
    }

    if (isTRUE(se.fit) || isTRUE(mcmc.fit)) {
      return(
        lapply(seq_along(predictions), function(index) {
          prefix_columns(predictions[[index]], parameter_name[[index]])
        }) |>
          bind_cols()
      )
    }

    return(
      setNames(predictions, parameter_name) |>
        bind_cols()
    )
  }

  if (!isTRUE(mcmc.fit) && isTRUE(keep_mcmc_samples)) {
    warning(
      "`keep_mcmc_samples = TRUE` has no effect when `mcmc.fit = FALSE`. ",
      "MCMC samples are only returned when `mcmc.fit = TRUE`."
    )
  }

  if (
    parameter_name %in%
      c("ratio_expt_death", "ratio_expt_maturity") &&
      .warning_ratio_male
  ) {
    message("Parameter '", parameter_name, "' set to NA for females.")
  }

  type <- match.arg(type)

  df <- if (is.null(newdata)) object$lifelihoodData$df else newdata
  original_df <- object$lifelihoodData$df
  sex_values <- df[[object$lifelihoodData$sex]]
  has_male_predictions <- any(sex_values == 1, na.rm = TRUE)

  covariates <- object$formula[[parameter_name]]
  if (is.null(covariates)) {
    stop(paste0(
      "It seems like you're trying to make a prediction with an unfitted parameter (",
      parameter_name,
      "). Make sure it's in your configuration file."
    ))
  }

  if (object$MCMC < 1 && mcmc.fit) {
    stop(
      "You must use MCMC when fitting to be able to predict with MCMC. ",
      "Use the `MCMC` argument with a value different than 0 in `lifelihood::lifelihood().`"
    )
  }

  if (se.fit && !object$se.fit) {
    stop(
      "Can't predict with `se.fit` if didn't fit standard errors. ",
      "Set `se.fit=TRUE` in `lifelihood::lifelihood().`"
    )
  }

  if (se.fit && is.null(object$vcov)) {
    stop(
      "Can't predict with `se.fit` because the variance-covariance matrix ",
      "is unavailable (Hessian computation failed during fit). ",
      "Refit with `MCMC > 0` and call `prediction(..., mcmc.fit = TRUE)` instead."
    )
  }

  if (!has_valid_factor_levels(original_df, df, covariates)) {
    stop(
      "Invalid factor levels in new data.
      This error occurs when the factor levels in the
      covariate columns of the new data differ from
      those in the data used to fit the model."
    )
  }

  effects <- object$effects
  range1 <- effects$parameter == parameter_name

  # Older bundled binaries can label the fitness coefficient as
  # `n_offspring`, even when the configuration fits `fitness`.
  if (
    !any(range1) &&
      parameter_name == "fitness" &&
      read_formula(object$config, "fitness") != "not_fitted" &&
      any(effects$parameter == "n_offspring")
  ) {
    range1 <- effects$parameter == "n_offspring"
  }

  fml <- read_formula(config = object$config, parameter = parameter_name)
  fml <- formula(paste("~ ", fml))
  check_fitted_factor_levels(
    data = df,
    covariates = all.vars(fml),
    parameter_name = parameter_name,
    data_name = if (is.null(newdata)) {
      "the data used to fit the model"
    } else {
      "`newdata`"
    }
  )
  m <- model.frame(fml, data = df)
  Terms <- terms(m)
  x <- model.matrix(Terms, m)

  coef_vector <- effects$estimation[range1]

  # the case where newdata does not contain all
  # possible factors: we add them and put to 0.
  if (ncol(x) != length(coef_vector)) {
    orig_m <- model.frame(fml, data = original_df)
    orig_x <- model.matrix(Terms, orig_m)
    missing_cols <- setdiff(colnames(orig_x), colnames(x))
    for (col in missing_cols) {
      x <- cbind(x, rep(0, nrow(x)))
      colnames(x)[ncol(x)] <- col
    }
    x <- x[, colnames(orig_x), drop = FALSE]
    if (ncol(x) != length(coef_vector)) {
      stop(
        paste0(
          "Dimension mismatch after adding missing factor levels: design matrix has ",
          ncol(x),
          " columns but coefficient vector has ",
          length(coef_vector),
          " elements."
        )
      )
    }
  }

  # predict lifelihood parameters for each individual
  predictions <- x %*% coef_vector

  if (type == "link") {
    pred <- predictions

    if (.warning_ratio_male && has_male_predictions) {
      message(
        "Lifelihood parameter estimate(s) for males are identical to that of females. ",
        "Use type='response', to get the right parameter estimate(s) for males ",
        "on the response scale."
      )
    }
  } else {
    # type == "response"
    bounds_df <- object$param_bounds_df
    parameter_bounds <- subset(bounds_df, param == parameter_name)
    base_pred <- link(
      predictions,
      min = as.numeric(parameter_bounds$min),
      max = as.numeric(parameter_bounds$max)
    )

    # Update prediction for males if ratio parameter is fitted
    if (
      parameter_name %in%
        c("expt_death", "expt_maturity") &&
        is_parameter_fitted(object, paste0("ratio_", parameter_name))
    ) {
      ratio_param <- paste0("ratio_", parameter_name)
      pred_ratio_expt_resp <- prediction(
        object,
        ratio_param,
        newdata = df,
        mcmc.fit = FALSE,
        type = "response",
        se.fit = FALSE,
        .warning_ratio_male = FALSE
      )

      pred <- (1 - df[[object$lifelihoodData$sex]]) *
        base_pred +
        df[[object$lifelihoodData$sex]] * base_pred * pred_ratio_expt_resp
    } else {
      pred <- base_pred
    }
  }

  if (se.fit) {
    var_cov <- object$vcov

    var_parameter <- as.matrix(var_cov[range1, range1])

    # Variance-covariance matrix of fitted predictors
    var_cov_fitted_predictors <- diag(x %*% var_parameter %*% t(x))

    if (type == "link") {
      se <- sqrt(var_cov_fitted_predictors)
    } else {
      # value at the first derivative at the maximum likelihood estimate
      firstderiv <- derivLink(
        predictions,
        min = as.numeric(parameter_bounds$min),
        max = as.numeric(parameter_bounds$max)
      )

      var_fitted_predictors <- var_cov_fitted_predictors * firstderiv^2
      se <- sqrt(var_fitted_predictors)

      # Update se for males if ratio parameter is fitted
      if (
        parameter_name %in%
          c("expt_death", "expt_maturity") &&
          is_parameter_fitted(object, paste0("ratio_", parameter_name))
      ) {
        range2 <- effects$parameter == ratio_param

        # contrast matrix for parameters of interest (e.g. expt_death and ratio_expt_death)
        contrast_males <- as.matrix(rbind(range1, range2))

        # variance-covariance matrix for parameters of interest (e.g. expt_death and ratio_expt_death)
        vcov_males <- contrast_males %*% var_cov %*% t(contrast_males)

        pred_ratio_expt_link <- prediction(
          object,
          ratio_param,
          newdata = df,
          mcmc.fit = FALSE,
          type = "link",
          se.fit = FALSE,
          .warning_ratio_male = FALSE
        )

        pred_ratio_expt_resp <- prediction(
          object,
          ratio_param,
          newdata = df,
          mcmc.fit = FALSE,
          type = "response",
          se.fit = FALSE,
          .warning_ratio_male = FALSE
        )

        parameter_bounds <- subset(bounds_df, param == ratio_param)

        # value at the first derivative at the maximum likelihood estimate
        ratio_firstderiv <- derivLink(
          pred_ratio_expt_link,
          min = as.numeric(parameter_bounds$min),
          max = as.numeric(parameter_bounds$max)
        )

        var_expt_males <- diag(vcov_males)[1] *
          (firstderiv * pred_ratio_expt_resp)^2 +
          diag(vcov_males)[2] * (ratio_firstderiv * base_pred)^2 +
          sum(vcov_males[row(vcov_males) != col(vcov_males)]) *
            firstderiv *
            ratio_firstderiv *
            base_pred *
            pred_ratio_expt_resp

        message(glue::glue(
          "Standard errors for {parameter_name} for males ",
          "were computed with the multivariate delta method approximation. "
        ))

        se <- (1 - df[[object$lifelihoodData$sex]]) *
          se +
          df[[object$lifelihoodData$sex]] * sqrt(var_expt_males)
      }
    }
  }

  if (mcmc.fit) {
    y_matrix <- object$mcmc_sample |>
      select(which(range1)) |>
      as.matrix()

    predictions <- x %*% t(y_matrix)

    colnames(predictions) <- paste0(
      "mcmc_sample_",
      seq_len(nrow(object$mcmc_sample))
    )
    predictions <- as.data.frame(predictions)

    if (type == "link") {
      pred_mcmc <- predictions
      if (.warning_ratio_male && has_male_predictions) {
        message(
          "Lifelihood parameter estimate(s) for males are identical to that of females. ",
          "Use type='response', to get the right parameter estimate(s) for males ",
          "on the response scale."
        )
      }
    } else {
      # type == "response"
      base_pred_mcmc <- link(
        predictions,
        min = as.numeric(parameter_bounds$min),
        max = as.numeric(parameter_bounds$max)
      )

      # Update prediction for males if ratio parameter is fitted
      if (
        parameter_name %in%
          c("expt_death", "expt_maturity") &&
          is_parameter_fitted(object, paste0("ratio_", parameter_name))
      ) {
        ratio_param <- paste0("ratio_", parameter_name)
        pred_ratio_expt_resp <- prediction(
          object,
          ratio_param,
          newdata = df,
          mcmc.fit = mcmc.fit,
          type = "response",
          se.fit = FALSE,
          keep_mcmc_samples = TRUE,
          .warning_ratio_male = FALSE
        )$mcmc_samples

        pred_mcmc <- (1 - df[[object$lifelihoodData$sex]]) *
          base_pred_mcmc +
          df[[object$lifelihoodData$sex]] *
            base_pred_mcmc *
            pred_ratio_expt_resp
      } else {
        pred_mcmc <- base_pred_mcmc
      }
    }
  }

  if (
    .warning_ratio_male &&
      parameter_name %in% c("ratio_expt_death", "ratio_expt_maturity")
  ) {
    pred[df[[object$lifelihoodData$sex]] == 0] <- NA
    if (se.fit) {
      se[df[[object$lifelihoodData$sex]] == 0] <- NA
    }
  }

  if (!se.fit && !mcmc.fit) {
    return(as.vector(pred))
  } else {
    pred_df <- data.frame(fitted = as.vector(pred))

    if (se.fit) {
      pred_df <- pred_df |> mutate(se.fitted = as.vector(se))
    }

    if (mcmc.fit) {
      mcmcse <- lifelihood_mcmcse(t(pred_mcmc))
      pred_df <- pred_df |>
        mutate(mcmc_est = mcmcse$est, mcmc_se = mcmcse$se)

      if (keep_mcmc_samples) {
        return(list(pred = pred_df, mcmc_samples = pred_mcmc))
      }
    }

    return(pred_df)
  }
}

#' @title Check for valid factor levels
#'
#' @description
#' The purpose of this function is to ensure that when a user
#' makes a prediction with [lifelihood::prediction()], the `newdata`
#' contains the same factor levels for its covariates as the
#' training data.
#' If any levels are missing or mismatched, it raises an error
#' and displays a warning.
#'
#' @keywords internal
#'
#' @param original_df Training set passed to [as_lifelihoodData()] (`df` arg).
#' @param newdata New data passed to [lifelihood::prediction()] (`newdata` arg).
#' @param covariates Covariates passed to [as_lifelihoodData()] (`covariates` arg).
#'
#' @return TRUE if all factor levels of each covariate in `newdata` passed to [lifelihood::predict()] are present in the training data, FALSE otherwise.
has_valid_factor_levels <- function(original_df, newdata, covariates) {
  if (length(covariates) == 0) {
    warning("covariates argument is empty")
    return(FALSE)
  }

  for (covariate in covariates) {
    levels_train <- levels(as.factor(original_df[[covariate]]))
    levels_newdata <- levels(newdata[[covariate]])
    if (!all(levels_newdata %in% levels_train)) {
      return(FALSE)
    }
  }

  return(TRUE)
}

#' @keywords internal
check_fitted_factor_levels <- function(
  data,
  covariates,
  parameter_name,
  data_name = "data"
) {
  invalid_covariates <- character()

  for (covariate in covariates) {
    if (!covariate %in% names(data)) {
      next
    }

    covariate_values <- data[[covariate]]
    if (
      !is.numeric(covariate_values) &&
        nlevels(as.factor(covariate_values)) < 2
    ) {
      invalid_covariates <- c(invalid_covariates, covariate)
    }
  }

  if (length(invalid_covariates) > 0) {
    covariate_text <- paste0("`", invalid_covariates, "`", collapse = ", ")
    stop(
      "Cannot build a model matrix for parameter `",
      parameter_name,
      "`: fitted factor covariate",
      if (length(invalid_covariates) == 1) " " else "s ",
      covariate_text,
      if (length(invalid_covariates) == 1) " has " else " have ",
      "fewer than two levels in ",
      data_name,
      ". Each fitted factor covariate must have at least two levels.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}
