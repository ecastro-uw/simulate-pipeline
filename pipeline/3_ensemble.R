# Ensemble
# Ensemble candidate models to generate predictions with uncertainty by location and time step.
# The set of models (and so the weights) can differ by target week: the ensemble for target week t
# includes the models eligible at both t and the calibration week t-1 (see select_models.R).

ensemble <- function(obs_dt, preds_dt, pipeline_inputs, inclusion_dt){

  source(file.path(pipeline_inputs$code_dir, "pipeline/model_performance_measures.R"))

  # Set some values
  configs <- pipeline_inputs$configs
  d <- configs$d
  draw_cols <- paste0("draw_", 1:d)

  # Inner function to run one ensemble iteration:
  #   target_week: the target week the ensemble is built for (determines the set of models)
  #   calib_week:  the week of hold-out predictions used to optimize the weights
  #   apply_weeks: the weeks the weighted ensemble is computed for
  run_one_ensemble <- function(target_week, calib_week, apply_weeks) {

    list_of_models <- ensemble_models(inclusion_dt, target_week)
    n_models <- length(list_of_models)
    if (n_models == 0) stop("No candidate models are eligible for the ensemble at target week ", target_week)
    forecasts_subset <- preds_dt[model %in% list_of_models & time_id == calib_week]
    preds_apply <- preds_dt[model %in% list_of_models & time_id %in% apply_weeks]

    if (n_models > 1){

      perform_func <- ifelse(configs$perform_meas=='MSE', calc_mse, calc_wis)
      vals <- logit(1/(n_models:2))

      if (length(vals)==1){
        fit <- optimize(f = perform_func,
                        interval = c(-9,9),
                        forecasts = forecasts_subset,
                        observations = obs_dt,
                        list_of_models = list_of_models,
                        d = d)
        weights <- create_weights(fit$minimum)
        fit_stats_dt <- data.table(
          convergence    = NA_integer_,
          objective_value = fit$objective,
          n_function_evals = NA_integer_,
          message        = NA_character_
        )
      } else {
        optim_method <- ifelse(configs$perform_meas == 'MSE', 'L-BFGS-B', 'Nelder-Mead')
        maxit <- 5000*(length(vals)+1)
        fit <- optim(par = vals,
                     fn = perform_func,
                     forecasts = forecasts_subset,
                     observations = obs_dt,
                     list_of_models = list_of_models,
                     d=d,
                     method = optim_method,
                     control = list(maxit = maxit))
        
        # If optim fails, re-try with different starting point
        n_restarts <- 3
        restart_attempt <- 0
        while (fit$convergence == 10 && restart_attempt < n_restarts) {
          restart_attempt <- restart_attempt + 1
          new_start_vals <- vals + rnorm(length(vals), sd = 1)
          fit_new <- optim(par = new_start_vals,
                           fn = perform_func,
                           forecasts = forecasts_subset,
                           observations = obs_dt,
                           list_of_models = list_of_models,
                           d=d,
                           method = optim_method,
                           control = list(maxit = maxit))
          if (fit_new$value < fit$value) fit <- fit_new
        }

        weights <- create_weights(fit$par)
        fit_stats_dt <- data.table(
          convergence      = fit$convergence,
          objective_value  = fit$value,
          n_function_evals = fit$counts[['function']],
          message          = ifelse(is.null(fit$message), NA_character_, fit$message)
        )
      }

      # Take a weighted average of model preds to get the ensemble preds.
      weights_dt <- data.table(model = list_of_models, weight = weights)
      preds_merged <- merge(preds_apply, weights_dt, by='model')

      # Calculate weighted average of each draw by location and time
      result <- preds_merged[, lapply(.SD, function(x) sum(x * weight)),
                             .SDcols = draw_cols, by=.(location_id, time_id)]
      result$model <- 'ensemble'
      setcolorder(result, "model")

    } else {
      # use results from the only candidate model
      result <- copy(preds_apply)[, model := 'ensemble'][, .SD, .SDcols = c('model', 'location_id', 'time_id', draw_cols)]
      weights_dt <- data.table(model = list_of_models, weight = 1)
      fit_stats_dt <- data.table(
        convergence      = NA_integer_,
        objective_value  = NA_real_,
        n_function_evals = NA_integer_,
        message          = 'single model, no optimization'
      )
    }

    weights_dt[, target_time_id := target_week]
    fit_stats_dt[, target_time_id := target_week]
    setcolorder(weights_dt, 'target_time_id')
    setcolorder(fit_stats_dt, 'target_time_id')

    return(list(result = result, weights_dt = weights_dt, fit_stats_dt = fit_stats_dt))
  }

  # First ensemble (final forecast, target week 0): optimize weights on preds at time_id -1,
  # apply to time_id -1 and 0
  run1 <- run_one_ensemble(target_week = 0, calib_week = -1, apply_weeks = c(-1, 0))

  # Second ensemble (for WIS, target week -1): optimize weights on preds at time_id -2,
  # apply to time_id -2 and -1
  run2 <- run_one_ensemble(target_week = -1, calib_week = -2, apply_weeks = c(-2, -1))

  return(list(unadj_results  = run1$result,
              weights        = rbind(run1$weights_dt, run2$weights_dt),
              fit_stats      = rbind(run1$fit_stats_dt, run2$fit_stats_dt),
              unadj_results2 = run2$result))
}
