# Do the mandate covariate models (models 7-11) matter in the ensemble?
#
# For one pipeline run, this script reports:
#   (1) the ensemble weights given to models 7-11, by context and target week
#   (2) how much they move the week-0 ensemble forecast: the ensemble mean with vs. without models
#       7-11 (remaining weights renormalized), relative to the 95% PI half-width
#   (3) their out-of-sample accuracy at week -1 (the hold-out week used to fit the week-0 weights):
#       WIS ratio vs. model_3 (the same OLS model with lagged y only; ratio < 1 = covariate helps)
#
# Outputs (in {run}/diagnostics/):
#   mandate_model_weights.csv        - weight on each of models 7-11, by context x target week
#   mandate_model_forecast_shift.csv - per context: median |shift| in the week-0 mean, in log units
#                                      and in PI half-widths
#   mandate_model_wis.csv            - week -1 WIS by context x candidate model, with rank and ratio to model_3
#   Console: summaries of the above

library(data.table)

### (1) SETUP ###
# Values can be set before sourcing this script (e.g. for testing); otherwise these defaults are used
if (!exists('version_id')) version_id <- '20261208.01'
if (!exists('out_root'))   out_root   <- '/ihme/scratch/users/ems2285/thesis/outputs/outputs/'
if (!exists('wis')) library(scoringutils, lib.loc = '/ihme/homes/ems2285/lib_for_scoringutils')

run_dir  <- file.path(out_root, version_id)
bo_dir   <- file.path(run_dir, 'batched_output')
diag_dir <- file.path(run_dir, 'diagnostics')
dir.create(diag_dir, showWarnings = FALSE, recursive = TRUE)

context_lookup <- fread(file.path(run_dir, 'inputs/context_lookup_table.csv'))
mandate_models <- paste0('model_', 7:11)
pi_probs <- c(0.01, 0.025, 0.05, 0.10, 0.15, 0.20, 0.25, 0.30, 0.35, 0.40, 0.45,
              0.50, 0.55, 0.60, 0.65, 0.70, 0.75, 0.80, 0.85, 0.90, 0.95, 0.975, 0.99)
pi_names <- paste0('q', pi_probs * 100)

# Read one output type for all contexts, adding context_id
read_all <- function(prefix) {
  files <- list.files(bo_dir, pattern = paste0('^', prefix, '_context_\\d+\\.csv$'), full.names = TRUE)
  rbindlist(lapply(files, function(f) {
    dt <- fread(f)
    dt[, context_id := as.integer(gsub('.*_context_(\\d+)\\.csv$', '\\1', basename(f)))]
    dt
  }), fill = TRUE)
}
weights   <- read_all('ens_weights')
inclusion <- read_all('model_inclusion')
cands     <- read_all('candidate_mods')
pred_pre  <- read_all('pred_pre')
obs       <- read_all('obs')
ctx_info  <- context_lookup[, .(context_id, event = paste(mandate_num, mandate_type), state_abbrev, N)]


### (2) ENSEMBLE WEIGHTS ON MODELS 7-11 ###
w_mand <- weights[model %in% mandate_models]
w_wide <- dcast(w_mand, context_id + target_time_id ~ model, value.var = 'weight', fill = NA)
missing_cols <- setdiff(mandate_models, names(w_wide))
if (length(missing_cols) > 0) w_wide[, (missing_cols) := NA_real_]
w_wide[, total_mandate_weight := rowSums(.SD, na.rm = TRUE), .SDcols = mandate_models]
w_wide <- merge(ctx_info, w_wide, by = 'context_id')
setcolorder(w_wide, c('context_id', 'event', 'state_abbrev', 'N', 'target_time_id', mandate_models))
setorder(w_wide, target_time_id, context_id)
fwrite(w_wide, file.path(diag_dir, 'mandate_model_weights.csv'))

w_summary <- w_mand[, .(n_contexts_in_ensemble = .N,
                        median_weight = round(median(weight), 3),
                        max_weight    = round(max(weight), 3),
                        n_weight_gt_0.05 = sum(weight > 0.05),
                        n_weight_gt_0.20 = sum(weight > 0.20)),
                    by = .(target_time_id, model)]
w_summary[, model := factor(model, levels = mandate_models)]
setorder(w_summary, -target_time_id, model)
message('\n(1) Ensemble weights on models 7-11 (contexts where the model is in the ensemble):')
print(w_summary)
message('\nTotal weight on models 7-11 per context (contexts with any mandate model in the ensemble):')
print(w_wide[, .(n_contexts = .N,
                 median = round(median(total_mandate_weight), 3),
                 q75    = round(quantile(total_mandate_weight, 0.75), 3),
                 max    = round(max(total_mandate_weight), 3)), by = target_time_id])


### (3) EFFECT ON THE WEEK-0 FORECAST ###
# Ensemble draws are weighted sums of the candidate draws, so the ensemble mean is sum(w * mean_m).
# Without models 7-11, the remaining weights are renormalized to sum to 1. (In practice the remaining
# weights would be re-optimized; this gives the order of magnitude.)
ctx_with_mand <- unique(w_mand[target_time_id == 0, context_id])
shift_dt <- rbindlist(lapply(ctx_with_mand, function(ctx) {
  w <- weights[context_id == ctx & target_time_id == 0, .(model, weight)]
  m <- merge(cands[context_id == ctx & time_id == 0, .(model, location_id, mean)], w, by = 'model')
  with_mand <- m[, .(mean_with = sum(weight * mean)), by = location_id]
  without <- m[!model %in% mandate_models, .(mean_without = sum(weight * mean) / sum(weight)), by = location_id]
  out <- merge(with_mand, without, by = 'location_id')
  pi <- pred_pre[context_id == ctx & time_id == 0, .(location_id, half_width = (q97.5 - q2.5) / 2)]
  out <- merge(out, pi, by = 'location_id')
  out[, .(context_id = ctx,
          mandate_weight = w[model %in% mandate_models, sum(weight)],
          n_locs = .N,
          median_abs_shift = median(abs(mean_with - mean_without)),
          max_abs_shift    = max(abs(mean_with - mean_without)),
          median_shift_in_half_widths = median(abs(mean_with - mean_without) / half_width))]
}))
if (nrow(shift_dt) > 0) {
  shift_dt <- merge(ctx_info, shift_dt, by = 'context_id')
  # A shift of s in log units changes the predicted visits (and so the estimated effect) by about 100*(exp(s)-1)%
  shift_dt[, median_abs_shift_pct := round(100 * (exp(median_abs_shift) - 1), 1)]
  fwrite(shift_dt, file.path(diag_dir, 'mandate_model_forecast_shift.csv'))
  message('\n(2) Shift in the week-0 ensemble mean from including models 7-11 (per context, median over locations):')
  print(shift_dt[, .(context_id, event, state_abbrev, mandate_weight = round(mandate_weight, 3),
                     median_abs_shift = round(median_abs_shift, 4), median_abs_shift_pct,
                     median_shift_in_half_widths = round(median_shift_in_half_widths, 3))])
} else {
  message('\n(2) No context has a mandate model in the week-0 ensemble.')
}


### (4) OUT-OF-SAMPLE ACCURACY AT WEEK -1 ###
# Same WIS call as pipeline/model_performance_measures.R, summed over locations
wis_dt <- merge(cands[time_id == -1], obs[time_id == -1, .(context_id, location_id, time_id, y)],
                by = c('context_id', 'location_id', 'time_id'))
wis_dt <- wis_dt[, .(wis = sum(wis(observed = y,
                                   predicted = as.matrix(.SD),
                                   quantile = pi_probs)),
                     n_locs = .N),
                 by = .(context_id, model), .SDcols = pi_names]
wis_dt[, rank := frank(wis, ties.method = 'min'), by = context_id]
wis_dt[, n_models := .N, by = context_id]
wis_dt <- merge(wis_dt, wis_dt[model == 'model_3', .(context_id, wis_model_3 = wis)], by = 'context_id', all.x = TRUE)
wis_dt[, ratio_to_model_3 := wis / wis_model_3]
wis_dt <- merge(ctx_info, wis_dt, by = 'context_id')
setorder(wis_dt, context_id, rank)
fwrite(wis_dt, file.path(diag_dir, 'mandate_model_wis.csv'))

wis_mand <- wis_dt[model %in% mandate_models]
message('\n(3) Week -1 accuracy of models 7-11 where they were fit (ratio < 1: better than model_3, no covariate):')
print(wis_mand[, .(context_id, event, state_abbrev, model, rank = paste0(rank, '/', n_models),
                   ratio_to_model_3 = round(ratio_to_model_3, 3))])
print(wis_mand[, .(n_contexts = .N,
                   n_better_than_model_3 = sum(ratio_to_model_3 < 1),
                   median_ratio = round(median(ratio_to_model_3), 3),
                   n_ranked_first = sum(rank == 1)), by = model][order(match(model, mandate_models))])


### (5) HEADLINE ###
message('\n(4) Headline (week-0 ensemble):')
for (m in mandate_models) {
  wm <- w_mand[model == m & target_time_id == 0]
  if (nrow(wm) == 0) { message(sprintf('  %s: not in any week-0 ensemble', m)); next }
  sh <- shift_dt[context_id %in% wm$context_id]
  message(sprintf('  %s: in %d context(s); weight > 0.20 in %d; median weight %.3f; median |mean shift| from models 7-11 in those contexts = %.3f PI half-widths',
                  m, nrow(wm), sum(wm$weight > 0.20), median(wm$weight), median(sh$median_shift_in_half_widths)))
}
