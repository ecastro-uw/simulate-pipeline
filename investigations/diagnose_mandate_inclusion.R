# Diagnose mandate covariate model inclusion (models 7-11)
#
# Why do so few mandate covariate models enter the ensemble? For one pipeline run, this script
# reconstructs the weekly mandate covariates (pct_*) the same way pipeline/1_prep_data.R does and
# reports WHEN each mandate changes status relative to onset, by context.
#
# How the pipeline decides (pipeline/select_models.R):
#   - Mandate covariates are lagged one week, and the training rows for target week t are
#     time_id -8..t-1. A model is eligible at target t if >= mandate_change_threshold of the
#     counties have >= 2 unique lagged values in those rows, i.e. a status change in raw week k,
#     -8 <= k <= t-2 (change week k means the weekly value differs from week k-1).
#   - A model is in the week-0 ensemble only if eligible at both target -1 and target 0
#     ("wait a week"), so the change must happen in raw weeks -8..-3.
#
# Outputs (in {run}/diagnostics/):
#   mandate_change_timing.csv   - share of counties whose FIRST change is in each week, by context x mandate
#   mandate_change_timing.pdf   - heatmap of the same, with the eligibility cut-offs marked
#   mandate_rule_comparison.csv - per context x mandate: shares changing in each window, the
#                                 pipeline verdicts, and the old rule's verdict
#   model_inclusion_scenarios.csv - number of contexts with each model in the week-0 ensemble under
#                                 the current rule and alternatives (also printed)
#   Console: consistency checks on batched_output/model_inclusion_context_*.csv
#
# Retail closures (non_essential_retail_close) and stay-at-home orders (stay_at_home) have no
# candidate model; they are reported for reference (what a model on that covariate would do).

library(data.table)
library(ggplot2)

### (1) SETUP ###
# Values can be set before sourcing this script (e.g. for testing); otherwise these defaults are used
if (!exists('version_id')) version_id <- '20261208.01'
if (!exists('code_dir'))   code_dir   <- '/ihme/homes/ems2285/repos/simulate-pipeline'
if (!exists('out_root'))   out_root   <- '/ihme/scratch/users/ems2285/thesis/outputs/outputs/'
if (!exists('input_dir'))  input_dir  <- '/ihme/scratch/users/ems2285/thesis/aim_3/processed_data/'
# Optional: a lookup with the old model_* flags to compare against (NULL to skip), e.g. the fixed-ensemble
# run's inputs/context_lookup_table.csv. Context ids must match the run being diagnosed.
if (!exists('old_lookup_path')) old_lookup_path <- file.path(out_root, '20261013.02/inputs/context_lookup_table.csv')
if (!is.null(old_lookup_path) && !file.exists(old_lookup_path)) old_lookup_path <- NULL

source(file.path(code_dir, 'pipeline/select_models.R'))  # check_covariates(), model_covariate_rules

run_dir  <- file.path(out_root, version_id)
diag_dir <- file.path(run_dir, 'diagnostics')
dir.create(diag_dir, showWarnings = FALSE, recursive = TRUE)

configs        <- yaml::read_yaml(file.path(run_dir, 'inputs/config.yaml'))
context_lookup <- fread(file.path(run_dir, 'inputs/context_lookup_table.csv'))
locs_by_ctx    <- fread(file.path(run_dir, 'inputs/locs_by_context.csv'))
threshold      <- if (is.null(configs$mandate_change_threshold)) 0.10 else configs$mandate_change_threshold
shift_wks      <- if (is.null(configs$onset_shift_wks)) 0 else configs$onset_shift_wks

# Mandates used as covariates (models 7-11), plus others for reference
mandate_map <- data.table(
  covar     = c('edu', 'gathering', 'gym', 'bar', 'retail', 'sah', 'dining'),
  raw_col   = c('primary_edu', 'gatherings50i100o', 'gym_pool_leisure_close', 'bar_close',
                'non_essential_retail_close', 'stay_at_home', 'dining_close'),
  model     = c('model_7', 'model_8', 'model_9', 'model_10', NA, NA, NA)
)
mandate_map[, pct_col := paste0('pct_', covar)]

# Mandates shown in the figure and printed tables, with display labels
report_covars <- c(edu = 'edu', gathering = 'gathering', gym = 'gym', bar = 'bar', retail = 'retail', sah = 'SAH')


### (2) BUILD WEEKLY MANDATE COVARIATES BY CONTEXT ###
# Same construction as prep_data: pct_* = days in effect / 7, time_id = weeks since (shifted) onset.
# Counties dropped by the pipeline (logs/dropped_locs_context_*.csv) are excluded.
input_subdir <- paste0(input_dir, 'USA_counties/')
mandate_dt   <- fread(paste0(input_subdir, 'other_mandate_time_series.csv'))

weekly_by_context <- function(ctx) {
  info <- context_lookup[context_id == ctx]
  locs <- locs_by_ctx[context_id == ctx, location_id]
  drop_file <- file.path(run_dir, 'logs', paste0('dropped_locs_context_', ctx, '.csv'))
  if (file.exists(drop_file)) locs <- setdiff(locs, fread(drop_file)$location_id)

  event_dt <- fread(paste0(input_subdir, info$mandate_num, '_', info$mandate_type, '_close.csv'))[
    location_id %in% locs, .(location_id, onset_date)]
  event_dt[, onset_date := as.Date(onset_date) + shift_wks * 7]

  dt <- merge(mandate_dt[location_id %in% locs], event_dt, by = 'location_id')
  dt[, date := as.Date(date)]
  dt[, time_id := as.numeric(floor((date - onset_date) / 7))]
  dt <- dt[time_id >= -10 & time_id <= 1]
  weekly <- dt[, c(list(n_days = .N), lapply(.SD, function(x) sum(x) / 7)),
               by = .(location_id, time_id), .SDcols = mandate_map$raw_col]
  weekly <- weekly[n_days == 7][, n_days := NULL]
  setnames(weekly, mandate_map$raw_col, mandate_map$pct_col)
  weekly[, context_id := ctx]
  weekly
}
weekly_all <- rbindlist(lapply(context_lookup$context_id, weekly_by_context))
setorder(weekly_all, context_id, location_id, time_id)


### (3) WHEN DOES EACH MANDATE CHANGE? ###
long <- melt(weekly_all, id.vars = c('context_id', 'location_id', 'time_id'),
             measure.vars = mandate_map$pct_col, variable.name = 'pct_col', value.name = 'value')
long[, pct_col := as.character(pct_col)]
long <- merge(long, mandate_map[, .(pct_col, covar)], by = 'pct_col')
setorder(long, context_id, covar, location_id, time_id)
# change week k: value in week k differs from week k-1 (consecutive weeks only)
long[, changed := value != shift(value) & time_id == shift(time_id) + 1, by = .(context_id, covar, location_id)]
changes <- long[changed == TRUE, .(context_id, covar, location_id, change_wk = time_id)]

n_locs <- weekly_all[, .(n_locs = uniqueN(location_id)), by = context_id]

# Share of counties with at least one change in weeks [from, to]
share_changing <- function(from, to) {
  out <- changes[change_wk >= from & change_wk <= to, .(n = uniqueN(location_id)), by = .(context_id, covar)]
  out <- merge(CJ(context_id = n_locs$context_id, covar = mandate_map$covar), out,
               by = c('context_id', 'covar'), all.x = TRUE)
  out[is.na(n), n := 0]
  out <- merge(out, n_locs, by = 'context_id')
  out[, .(context_id, covar, share = n / n_locs)]
}

# (a) Timing table: share of counties whose FIRST change falls in each week
first_change <- changes[, .(first_wk = min(change_wk)), by = .(context_id, covar, location_id)]
timing <- first_change[, .N, by = .(context_id, covar, first_wk)]
timing <- merge(timing, n_locs, by = 'context_id')
timing[, share := N / n_locs]
timing <- merge(timing, context_lookup[, .(context_id, mandate_num, mandate_type, state_abbrev)], by = 'context_id')
setorder(timing, context_id, covar, first_wk)
fwrite(timing, file.path(diag_dir, 'mandate_change_timing.csv'))

timing[, label := paste(context_id, mandate_num, mandate_type, state_abbrev)]
timing[, label := factor(label, levels = unique(label[order(-context_id)]))]
plot_dt <- timing[covar %in% names(report_covars)]
plot_dt[, covar_label := factor(report_covars[covar], levels = report_covars)]
p <- ggplot(plot_dt, aes(x = first_wk, y = label, fill = share)) +
  geom_tile() +
  geom_vline(xintercept = -2.5, linetype = 'dashed') +   # changes left of this line count for the week-0 ensemble
  geom_vline(xintercept = -1.5, linetype = 'dotted') +   # changes left of this line make a model eligible at week 0
  facet_wrap(~covar_label, nrow = 1, drop = FALSE) +
  scale_fill_viridis_c(limits = c(0, 1)) +
  scale_x_continuous(breaks = -9:1) +
  labs(x = 'Week of first status change (relative to onset)', y = NULL, fill = 'Share of\ncounties',
       title = 'When do mandate covariates first change?',
       subtitle = 'Dashed: must change left of this line to enter the week-0 ensemble. Dotted: eligible at week 0 only.') +
  theme_bw() + theme(axis.text.y = element_text(size = 5))
ggsave(file.path(diag_dir, 'mandate_change_timing.pdf'), p, width = 20, height = max(6, nrow(context_lookup) * 0.12),
       limitsize = FALSE)


### (4) RULE COMPARISON BY CONTEXT x MANDATE ###
windows <- list(elig_tm2 = c(-8, -4),   # eligible at target -2
                elig_tm1 = c(-8, -3),   # eligible at target -1 (= in week-0 ensemble, given elig_t0)
                elig_t0  = c(-8, -2))   # eligible at target 0
rule_dt <- Reduce(function(a, b) merge(a, b, by = c('context_id', 'covar')),
                  lapply(names(windows), function(w) {
                    out <- share_changing(windows[[w]][1], windows[[w]][2])
                    setnames(out, 'share', paste0('share_', w))
                    out
                  }))
# Share changing at any time in -8..+1, and in the weeks the current rule can't see (-1..+1)
rule_dt <- merge(rule_dt, setnames(share_changing(-8, 1), 'share', 'share_any_wk'), by = c('context_id', 'covar'))
rule_dt <- merge(rule_dt, setnames(share_changing(-1, 1), 'share', 'share_wk_m1_to_1'), by = c('context_id', 'covar'))
rule_dt[, in_week0_ensemble := as.integer(share_elig_tm1 >= threshold)]

# Old rule (define_location_groups.R, before the update): lagged values in rows -8..-4 (raw weeks
# -9..-5), pooled across location-weeks; the second most common value must occur > 5 times.
old_rule <- long[time_id >= -9 & time_id <= -5,
                 .(old_rule = {
                   counts <- sort(table(value), decreasing = TRUE)
                   as.integer(length(counts) >= 2 && counts[2] > 5)
                 }), by = .(context_id, covar)]
rule_dt <- merge(rule_dt, old_rule, by = c('context_id', 'covar'), all.x = TRUE)
rule_dt <- merge(context_lookup[, .(context_id, mandate_num, mandate_type, state_abbrev)], rule_dt, by = 'context_id')
# Same-type mandate is never a covariate
rule_dt[(mandate_type == 'restaurant' & covar == 'dining') | (mandate_type == 'bar' & covar == 'bar'),
        `:=`(in_week0_ensemble = 0L, old_rule = 0L)]
fwrite(rule_dt, file.path(diag_dir, 'mandate_rule_comparison.csv'))


### (5) CROSS-CHECK AGAINST THE PIPELINE ###
# (a) Recompute eligibility with the pipeline's own check_covariates() on the reconstructed data
pipe_check <- rbindlist(lapply(unique(weekly_all$context_id), function(ctx) {
  dt <- copy(weekly_all[context_id == ctx])
  cols <- mandate_map$pct_col
  dt[, paste0('lagged_', cols) := lapply(.SD, shift), by = location_id, .SDcols = cols]
  dt[, `:=`(cases_lag2_sum = 0, deaths_lag2_sum = 0)]  # not used here
  rbindlist(lapply(c(-2, -1, 0), function(t) {
    v <- check_covariates(dt[time_id >= -8 & time_id <= t - 1], threshold)
    data.table(context_id = ctx, target_time_id = t, covar = names(v), verdict = v)
  }))
}))
pipe_check <- dcast(pipe_check[covar %in% mandate_map$covar], context_id + covar ~ paste0('pipe_t', target_time_id),
                    value.var = 'verdict')
cmp <- merge(rule_dt, pipe_check, by = c('context_id', 'covar'))
mismatch <- cmp[as.integer(share_elig_tm1 >= threshold) != `pipe_t-1` |
                  as.integer(share_elig_t0 >= threshold) != pipe_t0]
if (nrow(mismatch) > 0) {
  message('WARNING: change-week windows disagree with check_covariates() for ', nrow(mismatch), ' context-mandates:')
  print(mismatch[, .(context_id, covar, share_elig_tm1, `pipe_t-1`, share_elig_t0, pipe_t0)])
} else {
  message('OK: change-week windows match check_covariates().')
}

# (b) Consistency of the pipeline's model_inclusion outputs
inc_files <- list.files(file.path(run_dir, 'batched_output'), pattern = '^model_inclusion_context_', full.names = TRUE)
if (length(inc_files) > 0) {
  inc <- rbindlist(lapply(inc_files, function(f) {
    dt <- fread(f)
    dt[, context_id := as.integer(gsub('.*_context_(\\d+)\\.csv$', '\\1', basename(f)))]
    dt
  }))
  # model_11 must be eligible whenever any of models 7-10 is
  any_7_10 <- inc[model %in% paste0('model_', 7:10), .(any_7_10 = max(eligible)), by = .(context_id, target_time_id)]
  m11 <- merge(any_7_10, inc[model == 'model_11', .(context_id, target_time_id, m11 = eligible)],
               by = c('context_id', 'target_time_id'))
  bad11 <- m11[any_7_10 == 1 & m11 == 0]
  # in_ensemble must equal eligible[t] & eligible[t-1]
  prev <- inc[, .(context_id, model, target_time_id = target_time_id + 1, eligible_prev = eligible)]
  chk <- merge(inc, prev, by = c('context_id', 'model', 'target_time_id'))
  bad_ens <- chk[in_ensemble != as.integer(eligible == 1 & eligible_prev == 1)]
  # the pipeline's own verdicts vs the reconstruction here (differences can come from counties
  # dropped inside prep_data for reasons not in the drop log)
  pipe_v <- melt(unique(inc[, c('context_id', 'target_time_id', intersect(mandate_map$covar, names(inc))), with = FALSE]),
                 id.vars = c('context_id', 'target_time_id'), variable.name = 'covar', value.name = 'pipeline_verdict',
                 variable.factor = FALSE)
  pipe_v <- merge(pipe_v, melt(pipe_check, id.vars = c('context_id', 'covar'), variable.name = 'target_time_id',
                               value.name = 'reconstructed', variable.factor = FALSE)[, target_time_id := as.numeric(sub('pipe_t', '', target_time_id))],
                  by = c('context_id', 'target_time_id', 'covar'))
  # (same-type mandates are set to 0 by the pipeline, so skip them)
  pipe_v <- merge(pipe_v, context_lookup[, .(context_id, mandate_type)], by = 'context_id')
  bad_v <- pipe_v[pipeline_verdict != reconstructed &
                    !((mandate_type == 'restaurant' & covar == 'dining') | (mandate_type == 'bar' & covar == 'bar'))]
  message(nrow(bad11), ' context-week(s) where models 7-10 are eligible but model_11 is not.')
  message(nrow(bad_ens), ' row(s) where in_ensemble != eligible[t] & eligible[t-1].')
  message(nrow(bad_v), ' context-week-mandate verdict(s) differ between the pipeline and this reconstruction.')
  if (nrow(bad11) > 0) print(bad11)
  if (nrow(bad_ens) > 0) print(bad_ens)
  if (nrow(bad_v) > 0) print(bad_v)
} else {
  message('No model_inclusion_context_*.csv files found in ', file.path(run_dir, 'batched_output'))
}


### (6) SCENARIOS: HOW MANY CONTEXTS WOULD INCLUDE EACH MODEL IN THE WEEK-0 ENSEMBLE? ###
# Each scenario gives, per context x mandate, whether the mandate covariate passes; models are then
# resolved with model_covariate_rules (model_11 = any of edu/gathering/gym/bar).
scenario_verdicts <- function(from, to, thr) {
  v <- share_changing(from, to)
  v[, pass := as.integer(share >= thr)]
  v <- merge(v, context_lookup[, .(context_id, mandate_type)], by = 'context_id')
  v[(mandate_type == 'restaurant' & covar == 'dining') | (mandate_type == 'bar' & covar == 'bar'), pass := 0L]
  v[, .(context_id, covar, pass)]
}
scenarios <- list(
  'current (lagged, wait a week, 10%)'      = scenario_verdicts(-8, -3, threshold),
  'no wait-a-week (eligible at week 0)'     = scenario_verdicts(-8, -2, threshold),
  'no lag on mandates (wait a week)'        = scenario_verdicts(-7, -2, threshold),
  'no lag, no wait-a-week'                  = scenario_verdicts(-7, -1, threshold),
  'threshold 5%'                            = scenario_verdicts(-8, -3, 0.05),
  'threshold 25%'                           = scenario_verdicts(-8, -3, 0.25),
  'old rule (pooled, rows -8..-4)'          = rule_dt[, .(context_id, covar, pass = old_rule)]
)
resolve_models <- function(v) {
  wide <- dcast(v, context_id ~ covar, value.var = 'pass')
  rbindlist(lapply(paste0('model_', 7:11), function(m) {
    rule <- model_covariate_rules[[m]]
    passes <- as.matrix(wide[, rule$covars, with = FALSE]) == 1
    ok <- if (rule$logic == 'any') apply(passes, 1, any) else apply(passes, 1, all)
    data.table(model = m, n_contexts = sum(ok))
  }))
}
scen_dt <- rbindlist(lapply(names(scenarios), function(s) resolve_models(scenarios[[s]])[, scenario := s]))
scen_wide <- dcast(scen_dt, scenario ~ model, value.var = 'n_contexts')
scen_wide <- scen_wide[match(names(scenarios), scenario)]
setcolorder(scen_wide, c('scenario', paste0('model_', 7:11)))

# Retail and SAH have no candidate model: count the contexts where the covariate would pass
count_covar_passes <- function(v, cv) v[covar == cv, sum(pass, na.rm = TRUE)]
for (cv in c('retail', 'sah')) {
  scen_wide[, paste0(report_covars[[cv]], ' (no model)') :=
              vapply(names(scenarios), function(s) count_covar_passes(scenarios[[s]], cv), numeric(1))]
}

# Optional: old lookup flags
if (!is.null(old_lookup_path)) {
  old <- fread(old_lookup_path)
  old_counts <- old[context_id %in% context_lookup$context_id,
                    lapply(.SD, sum), .SDcols = paste0('model_', 7:11)][, scenario := paste('old lookup:', basename(old_lookup_path))]
  scen_wide <- rbind(scen_wide, old_counts, use.names = TRUE, fill = TRUE)  # no retail/SAH flags (NA)
}
fwrite(scen_wide, file.path(diag_dir, 'model_inclusion_scenarios.csv'))
message('\nNumber of contexts (of ', nrow(context_lookup), ') with each model in the week-0 ensemble:')
print(scen_wide)

# Where do the covariate mandates change? Share of context-mandates by week of first change
message('\nWeek of first status change (number of counties, all contexts):')
first_tab <- dcast(first_change[covar %in% names(report_covars), .N, by = .(covar, first_wk)],
                   covar ~ first_wk, value.var = 'N', fill = 0)
first_tab <- first_tab[order(match(covar, names(report_covars)))][, covar := report_covars[covar]]
print(first_tab)
