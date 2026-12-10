# Select candidate models
# Decide which candidate models are eligible to forecast each target week, based on whether
# each model's covariate(s) meet the inclusion criteria in the training data used for that forecast.
#
# Each target week t is forecast from training data with time_id <= t-1. Because the training
# window grows with t, the set of eligible models can differ by target week.
#
# Inclusion criteria (evaluated on the training rows, i.e. time_id <= t-1 and non-missing y):
#   Mandates: the lagged pct_* covariate must take at least 2 unique values (i.e. the mandate was
#             turned on or off) in at least `mandate_change_threshold` (default 10%) of the
#             locations in the context.
#   Cases/deaths: the 2-week lagged sum must be non-zero in more than 5 location-weeks.
#   Same-type mandates are never used as covariates: dining for restaurant contexts, bar for bar contexts.
#
# Covariates are constructed exactly as in the model files (models/model_*.R).


# Covariate requirements by model. Models not listed here (e.g. simulation models) have no
# covariate requirement and are always eligible.
#   covars: covariate verdicts required by the model
#   logic:  'all' (every covariate must pass) or 'any' (at least one must pass)
model_covariate_rules <- list(
  model_1  = list(covars = character(), logic = 'all'),                  # random walk
  model_2  = list(covars = character(), logic = 'all'),                  # random walk with trend
  model_3  = list(covars = character(), logic = 'all'),                  # OLS: lagged y
  model_4  = list(covars = 'cases', logic = 'all'),                      # OLS: lagged y + cases
  model_5  = list(covars = 'deaths', logic = 'all'),                     # OLS: lagged y + deaths
  model_6  = list(covars = c('cases', 'deaths'), logic = 'all'),         # OLS: lagged y + cases + deaths
  model_7  = list(covars = 'edu', logic = 'all'),                        # OLS: lagged y + schools
  model_8  = list(covars = 'gathering', logic = 'all'),                  # OLS: lagged y + gatherings
  model_9  = list(covars = 'gym', logic = 'all'),                        # OLS: lagged y + gym
  model_10 = list(covars = 'bar', logic = 'all'),                        # OLS: lagged y + bar
  model_11 = list(covars = c('gathering', 'bar', 'edu', 'gym'), logic = 'any'), # OLS: lagged y + sum of mandates
  model_31 = list(covars = character(), logic = 'all')                  # pooled NN AR(2)
)

# Does any model in the list require covariate data?
needs_covariates <- function(models){
  any(vapply(models, function(m) {
    rule <- model_covariate_rules[[m]]
    !is.null(rule) && length(rule$covars) > 0
  }, logical(1)))
}

# Target weeks forecast by make_predictions. Training data ends at time_id -drop_n for
# drop_n in spread..w, and each model forecasts the following week (time_id -drop_n + 1).
get_target_weeks <- function(w, spread = 3){
  -seq(spread, w) + 1
}

# Evaluate the covariate inclusion criteria for one training set
check_covariates <- function(train_dt, mandate_change_threshold = 0.10){

  mandate_cols <- c(edu = 'pct_edu', gathering = 'pct_gathering', gym = 'pct_gym',
                    retail = 'pct_retail', sah = 'pct_sah', dining = 'pct_dining', bar = 'pct_bar')

  # Mandates: share of locations where the lagged covariate takes at least 2 unique values
  mandate_verdicts <- vapply(mandate_cols, function(col) {
    lag_col <- paste0('lagged_', col)
    n_unique <- train_dt[!is.na(get(lag_col)), .(n = uniqueN(get(lag_col))), by = location_id]
    n_locs <- uniqueN(train_dt$location_id)
    share_changed <- if (n_locs == 0) 0 else n_unique[n >= 2, .N] / n_locs
    as.integer(share_changed >= mandate_change_threshold)
  }, integer(1))

  # Cases and deaths: number of location-weeks with a non-zero 2-week lagged sum must exceed 5
  epi_verdicts <- c(
    cases  = as.integer(sum(train_dt$cases_lag2_sum  > 0, na.rm = TRUE) > 5),
    deaths = as.integer(sum(train_dt$deaths_lag2_sum > 0, na.rm = TRUE) > 5)
  )

  c(mandate_verdicts, epi_verdicts)
}

# Main function. Returns a long data.table with one row per target week and candidate model:
#   target_time_id, model, eligible (model may forecast this week),
#   in_ensemble (model is in the ensemble for this target week; NA for weeks with no ensemble of their own),
#   plus the covariate verdicts for that week's training set.
select_models <- function(data, pipeline_inputs){

  configs <- pipeline_inputs$configs
  list_of_models <- configs$models
  target_weeks <- get_target_weeks(configs$w)
  real_data_flag <- 'loc_list' %in% names(pipeline_inputs)
  threshold <- if (is.null(configs$mandate_change_threshold)) 0.10 else configs$mandate_change_threshold

  if (real_data_flag && needs_covariates(list_of_models)){

    # Construct lagged covariates over the full data set (including lag-padding weeks)
    dt <- copy(data)
    setorder(dt, location_id, time_id)
    mandate_cols <- c('pct_edu', 'pct_gathering', 'pct_gym', 'pct_retail', 'pct_sah', 'pct_dining', 'pct_bar')
    dt[, paste0('lagged_', mandate_cols) := lapply(.SD, shift), by = location_id, .SDcols = mandate_cols]
    dt[, cases_lag2_sum  := frollsum(shift(cases_pc, 1),  n = 2, align = 'right'), by = location_id]
    dt[, deaths_lag2_sum := frollsum(shift(deaths_pc, 1), n = 2, align = 'right'), by = location_id]

    verdicts <- rbindlist(lapply(target_weeks, function(t) {
      v <- check_covariates(dt[time_id <= (t - 1) & !is.na(y)], threshold)
      as.data.table(c(list(target_time_id = t), as.list(v)))
    }))

    # Exclude same-type mandate as a covariate (avoid collinearity with the outcome)
    if (configs$mandates == 'restaurant') verdicts[, dining := 0L]
    if (configs$mandates == 'bar')        verdicts[, bar    := 0L]

  } else {
    # No covariate checks needed (e.g. simulations or covariate-free models): all models eligible
    verdicts <- data.table(target_time_id = target_weeks)
  }

  # Resolve eligibility for each model and target week
  inclusion_dt <- rbindlist(lapply(list_of_models, function(m) {
    rule <- model_covariate_rules[[m]]
    if (is.null(rule) || length(rule$covars) == 0) {
      eligible <- rep(1L, nrow(verdicts))
    } else {
      passes <- as.matrix(verdicts[, rule$covars, with = FALSE]) == 1
      eligible <- as.integer(if (rule$logic == 'any') apply(passes, 1, any) else apply(passes, 1, all))
    }
    cbind(data.table(model = m, eligible = eligible), verdicts)
  }))
  setcolorder(inclusion_dt, c('target_time_id', 'model', 'eligible'))

  # A model is in the ensemble for target week t if it is eligible at both t and the
  # calibration week (t-1), where the ensemble weights are estimated
  inclusion_dt <- merge(inclusion_dt,
                        inclusion_dt[, .(target_time_id = target_time_id + 1, model, eligible_prev = eligible)],
                        by = c('target_time_id', 'model'), all.x = TRUE)
  inclusion_dt[, in_ensemble := as.integer(eligible == 1 & eligible_prev == 1)]
  inclusion_dt[, eligible_prev := NULL]
  setcolorder(inclusion_dt, c('target_time_id', 'model', 'eligible', 'in_ensemble'))
  inclusion_dt[, model_order := match(model, list_of_models)]
  setorder(inclusion_dt, target_time_id, model_order)
  inclusion_dt[, model_order := NULL]

  return(inclusion_dt)
}

# Models in the ensemble for a given target week
ensemble_models <- function(inclusion_dt, target_week){
  inclusion_dt[target_time_id == target_week & in_ensemble == 1, model]
}
