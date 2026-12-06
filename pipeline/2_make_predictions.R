# Make predictions
# Generates predictions with uncertainty by model, location, and time step
# Each model only forecasts the target weeks for which it is eligible (see select_models.R)

make_predictions <- function(data, pipeline_inputs, inclusion_dt){
  
  # Set some values
  configs <- pipeline_inputs$configs
  list_of_models <- configs$models
  w <- configs$w
  d <- configs$d
  use_param_uncertainty <- isTRUE(configs[["use_param_uncertainty"]])
  spread <- 3 # total number of weeks to be forecast (2 weeks pre + 1 week post event)
  
  # Use each model to forecast the desired number of time steps
  pred_all <- function(mod, dt, spread, w, d){
    model <- get(mod)
    
    # For each model, provide n weeks of training data and the model will produce d forecasts for the
    # (n+1)th week. Iteratively hold out the last 3, 2, and 1 weeks of data to make out-of-sample preds.
    # Skip target weeks for which the model is not eligible.
    eligible_weeks <- inclusion_dt[model == mod & eligible == 1, target_time_id]
    hold_out <- seq(spread, w)
    list_of_results <- vector("list", length(hold_out))
    for (i in seq_along(hold_out)){
      drop_n <- hold_out[i]
      if (!((-drop_n + 1) %in% eligible_weeks)) next
      train_dt <- dt[time_id <= (-drop_n)]
      list_of_results[[i]] <- model(dataset=train_dt, w, d, use_param_uncertainty)
    }
    results_one_model <- rbindlist(list_of_results)

    return(results_one_model)
  }
  predictions_dt <- rbindlist(lapply(list_of_models, pred_all, data, spread, w, d))
  
  return(predictions_dt)
}
