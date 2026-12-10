# Ensemble membership by context: time-varying ensemble (20261208.01) vs. fixed ensemble (20261013.02)
#
# 20261013.02: the candidate models in the ensemble were fixed per context, read from the
#   model_* columns of that run's inputs/context_lookup_table.csv (1 = included).
# 20261208.01: the models are chosen within the pipeline for each context and prediction
#   (target) week (pipeline/select_models.R), so each context has one ensemble per prediction
#   week (with w = 1: t = -1, used for the WIS/multiplier step, and t = 0, the final forecast).
#   Membership is read from batched_output/ens_weights_context_*.csv (the models actually
#   weighted in each ensemble) and checked against model_inclusion_context_*.csv (in_ensemble).
#
# Outputs (in out_dir):
#   ensemble_membership_by_version.pdf/.png
#     Heatmap: rows = contexts (context_id, state), grouped by mandate event; columns = the 11
#     candidate models; one panel per version. 20261208.01 cells are shaded by the number of
#     prediction weeks whose ensemble included the model; 20261013.02 cells are included/not.
#     Glyphs in the 20261208.01 panel mark differences from 20261013.02:
#       + included in at least one prediction week, but not in the 20261013.02 ensemble
#       - in the 20261013.02 ensemble, but not in every prediction week
#   ensemble_membership_by_pred_week.pdf/.png
#     20261208.01 only. Same rows; columns = prediction week within each candidate model.
#     Glyphs mark differences from 20261013.02 for that week (+ added, - dropped).
#   ensemble_membership_by_version.csv  - the long table behind both figures

### Prep
library(data.table)
library(ggplot2)

# args
new_version <- '20261208.01'   # time-varying ensemble
old_version <- '20261013.02'   # fixed ensemble

# directories
root_dir <- '/ihme/scratch/users/ems2285/thesis/outputs/outputs/'
new_dir  <- paste0(root_dir, new_version, '/')
old_dir  <- paste0(root_dir, old_version, '/')
out_dir  <- paste0(new_dir, 'ensemble_membership/')
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

key_cols   <- c('mandate_type', 'mandate_num', 'state_abbrev')
model_cols <- paste0('model_', 1:11)
model_names <- c(model_1  = 'Random\nwalk',
                 model_2  = 'RW +\ntrend',
                 model_3  = 'Lagged\ny',
                 model_4  = 'Cases',
                 model_5  = 'Deaths',
                 model_6  = 'Cases +\ndeaths',
                 model_7  = 'Schools',
                 model_8  = 'Gatherings',
                 model_9  = 'Gym',
                 model_10 = 'Bar',
                 model_11 = 'Sum of\nmandates')
model_labs <- paste0(sub('model_', 'M', names(model_names)), '\n', model_names)
names(model_labs) <- names(model_names)

event_levels <- c('first_restaurant', 'first_bar', 'second_restaurant', 'second_bar')
event_titles <- c(first_restaurant  = 'First\nrestaurant\nclosures',
                  first_bar         = 'First\nbar\nclosures',
                  second_restaurant = 'Second\nrestaurant\nclosures',
                  second_bar        = 'Second\nbar\nclosures')

state_names <- setNames(c(state.name, 'District of Columbia'), c(state.abb, 'DC'))

# palette: one-hue sequential blue ramp, neutral gray for "not in ensemble"
col_none    <- '#efefef'
col_low     <- '#84b9f3'
col_high    <- '#1757ac'
ink_primary <- '#191919'
ink_secondary <- '#666666'


### Load data
## Context definitions (from the new run; the old run must describe the same contexts)
new_lookup <- fread(paste0(new_dir, 'inputs/context_lookup_table.csv'))
old_lookup <- fread(paste0(old_dir, 'inputs/context_lookup_table.csv'))
if (!all(model_cols %in% names(old_lookup))) {
  stop(old_version, ' context_lookup_table.csv is missing model_* columns.')
}

defs <- new_lookup[, c('context_id', key_cols, 'N'), with = FALSE]
chk  <- merge(defs, old_lookup[, c('context_id', key_cols), with = FALSE], by = key_cols,
              all = TRUE, suffixes = c('', '_old'))
if (chk[, anyNA(context_id) | anyNA(context_id_old)]) {
  warning('Contexts present in only one version are dropped:\n',
          paste(capture.output(print(chk[is.na(context_id) | is.na(context_id_old)])), collapse = '\n'))
}
if (chk[!is.na(context_id) & !is.na(context_id_old), any(context_id != context_id_old)]) {
  message('Note: context_ids differ between versions; contexts are matched on ',
          paste(key_cols, collapse = ', '), ' and labeled with the ', new_version, ' context_id.')
}

## Old version: fixed ensemble
old_dt <- melt(old_lookup[, c(key_cols, model_cols), with = FALSE], id.vars = key_cols,
               variable.name = 'model', value.name = 'old_in', variable.factor = FALSE)

## New version: one ensemble per context and prediction week
read_context_file <- function(prefix, ctx) {
  path <- paste0(new_dir, 'batched_output/', prefix, ctx, '.csv')
  if (!file.exists(path)) return(NULL)
  fread(path)[, context_id := ctx]
}
weights_dt   <- rbindlist(lapply(defs$context_id, function(ctx) read_context_file('ens_weights_context_', ctx)))
inclusion_dt <- rbindlist(lapply(defs$context_id, function(ctx) read_context_file('model_inclusion_context_', ctx)))

missing_ctx <- setdiff(defs$context_id, weights_dt$context_id)
if (length(missing_ctx) > 0) {
  warning(length(missing_ctx), ' contexts have no ens_weights file in ', new_version,
          ' and are dropped: ', paste(missing_ctx, collapse = ', '))
}
defs <- defs[!context_id %in% missing_ctx]

# Membership: a model is in the ensemble for a prediction week if it received a weight there
pred_weeks <- sort(unique(weights_dt$target_time_id))
n_weeks    <- length(pred_weeks)
new_dt <- CJ(context_id = defs$context_id, target_time_id = pred_weeks, model = model_cols)
new_dt[, new_in := 0L]
new_dt[weights_dt, on = .(context_id, target_time_id, model), new_in := 1L]

# Check against the in_ensemble flags written by select_models()
if (nrow(inclusion_dt) > 0) {
  cmp <- merge(new_dt, inclusion_dt[, .(context_id, target_time_id, model, in_ensemble)],
               by = c('context_id', 'target_time_id', 'model'), all.x = TRUE)
  n_bad <- cmp[is.na(in_ensemble) | in_ensemble != new_in, .N]
  if (n_bad > 0) {
    warning(n_bad, ' context x week x model cells disagree between ens_weights and model_inclusion files.')
  } else {
    message('ens_weights agree with model_inclusion in_ensemble flags.')
  }
}

### Combine
new_dt <- merge(defs, new_dt, by = 'context_id')
new_dt <- merge(new_dt, old_dt, by = c(key_cols, 'model'))

long <- new_dt[, .(n_weeks_in = sum(new_in), old_in = old_in[1]),
               by = c('context_id', key_cols, 'N', 'model')]

# row and column labels
label_rows <- function(dt) {
  dt[, event := factor(paste(mandate_num, mandate_type, sep = '_'), levels = event_levels,
                       labels = event_titles[event_levels])]
  dt[, state_name := fifelse(state_abbrev %in% names(state_names), state_names[state_abbrev], state_abbrev)]
  row_levels <- unique(dt[order(-context_id), paste0(context_id, ': ', state_name)])
  dt[, row_lab := factor(paste0(context_id, ': ', state_name), levels = row_levels)]
  dt[, model_lab := factor(model_labs[model], levels = model_labs)]
  dt
}
long   <- label_rows(long)
new_dt <- label_rows(new_dt)

week_labs <- setNames(paste0('t = ', sub('-', '-', pred_weeks)), pred_weeks)
new_dt[, week_lab := factor(week_labs[as.character(target_time_id)], levels = week_labs)]

# save the table behind the figures
out_tab <- merge(new_dt[, .(context_id, mandate_type, mandate_num, state_abbrev, N, model,
                            target_time_id, in_ensemble_new = new_in, in_ensemble_old = old_in)],
                 long[, .(context_id, model, n_weeks_in_new = n_weeks_in)], by = c('context_id', 'model'))
setorder(out_tab, context_id, target_time_id, model)
fwrite(out_tab, paste0(out_dir, 'ensemble_membership_by_version.csv'))

# console summary: number of contexts including each model
summ <- long[order(match(model, model_cols))][, .(old = sum(old_in), new_all_weeks = sum(n_weeks_in == n_weeks),
                 new_some_weeks = sum(n_weeks_in > 0 & n_weeks_in < n_weeks),
                 new_no_weeks = sum(n_weeks_in == 0)), by = model]
print(summ)


### Shared plot pieces
n_rows <- uniqueN(long$context_id)
fig_height <- 2.6 + 0.15 * n_rows + 0.25 * uniqueN(long$event)

base_theme <- theme_minimal(base_size = 9) +
  theme(text              = element_text(colour = ink_primary),
        axis.text         = element_text(colour = ink_secondary),
        axis.text.y       = element_text(size = 6.5),
        axis.text.x.top   = element_text(size = 7, lineheight = 0.9),
        plot.title        = element_text(face = 'bold', size = 11),
        plot.subtitle     = element_text(colour = ink_secondary),
        plot.caption      = element_text(colour = ink_secondary, hjust = 0),
        strip.text        = element_text(face = 'bold'),
        strip.text.y      = element_text(angle = 0, hjust = 0),
        legend.position   = 'top',
        legend.justification = 'left',
        panel.grid        = element_blank(),
        panel.spacing     = unit(5, 'pt'),
        strip.placement   = 'outside',
        plot.background   = element_rect(fill = 'white', colour = NA))

caption_models <- paste0(
  'Models: M1 random walk; M2 random walk with trend; M3 OLS on lagged y; M4-M11 OLS on lagged y plus the named covariate(s).\n',
  'Rows are contexts (context_id: state), grouped by mandate event.')

# fill levels shared by both versions: 0 weeks / some weeks / all weeks
fill_levels <- c('Not in ensemble',
                 if (n_weeks > 1) paste0(seq_len(n_weeks - 1), ' of ', n_weeks, ' prediction weeks'),
                 'Every prediction week')
fill_values <- setNames(c(col_none, if (n_weeks > 1) colorRampPalette(c(col_low, col_high))(n_weeks + 1)[2:n_weeks],
                          col_high), fill_levels)
if (n_weeks == 2) fill_values[2] <- col_low


### Figure 1: new vs old, by context and model
version_labs <- c(old = paste0(old_version, '\nfixed ensemble (included / not)'),
                  new = paste0(new_version, '\ntime-varying ensemble (', n_weeks, ' prediction weeks)'))
fig1_dt <- rbind(
  long[, .(event, row_lab, model_lab, version = version_labs[['old']],
           fill = fill_levels[fifelse(old_in == 1, length(fill_levels), 1L)], glyph = '')],
  long[, .(event, row_lab, model_lab, version = version_labs[['new']],
           fill = fill_levels[n_weeks_in + 1],
           glyph = fcase(old_in == 0 & n_weeks_in > 0, '+',
                         old_in == 1 & n_weeks_in < n_weeks, '-',
                         default = ''))]
)
fig1_dt[, version := factor(version, levels = version_labs)]
fig1_dt[, fill := factor(fill, levels = fill_levels)]

n_plus  <- long[old_in == 0 & n_weeks_in > 0, .N]
n_minus <- long[old_in == 1 & n_weeks_in < n_weeks, .N]

p1 <- ggplot(fig1_dt, aes(x = model_lab, y = row_lab, fill = fill)) +
  geom_tile(colour = 'white', linewidth = 0.5) +
  geom_text(aes(label = glyph, colour = fill), size = 2.6, fontface = 'bold', show.legend = FALSE) +
  facet_grid(event ~ version, scales = 'free_y', space = 'free_y') +
  scale_fill_manual(values = fill_values, drop = FALSE, name = 'Model in ensemble for') +
  scale_colour_manual(values = setNames(c(rep(ink_primary, length(fill_levels) - 1), 'white'), fill_levels)) +
  scale_x_discrete(position = 'top', expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(title = 'Candidate models in the ensemble, by context',
       subtitle = paste0(new_version, ' (right) lets the ensemble vary by prediction week; shading counts the weeks whose ensemble included the model. ',
                         old_version, ' (left) used one fixed ensemble per context.\n',
                         '+ = in the ', new_version, ' ensemble for at least one week but not in ', old_version, ' (', n_plus, ' cells);  ',
                         '- = in ', old_version, ' but missing from at least one ', new_version, ' week (', n_minus, ' cells).'),
       x = NULL, y = NULL, caption = caption_models) +
  guides(fill = guide_legend(override.aes = list(colour = 'grey70', linewidth = 0.3))) +
  base_theme

ggsave(paste0(out_dir, 'ensemble_membership_by_version.pdf'), p1, width = 15, height = fig_height, limitsize = FALSE)
ggsave(paste0(out_dir, 'ensemble_membership_by_version.png'), p1, width = 15, height = fig_height, dpi = 200, limitsize = FALSE)


### Figure 2: new version only, by context, model and prediction week
fig2_dt <- copy(new_dt)
fig2_dt[, fill := factor(fifelse(new_in == 1, 'In ensemble', 'Not in ensemble'),
                         levels = c('In ensemble', 'Not in ensemble'))]
fig2_dt[, glyph := fcase(new_in == 1 & old_in == 0, '+',
                         new_in == 0 & old_in == 1, '-',
                         default = '')]

week_note <- if (identical(as.numeric(pred_weeks), c(-1, 0))) {
  't = 0: final forecast (weights fit on predictions for t = -1). t = -1: forecast used for WIS and the UI multiplier (weights fit on t = -2).\n'
} else ''

p2 <- ggplot(fig2_dt, aes(x = week_lab, y = row_lab, fill = fill)) +
  geom_tile(colour = 'white', linewidth = 0.5) +
  geom_text(aes(label = glyph, colour = fill), size = 2.6, fontface = 'bold', show.legend = FALSE) +
  facet_grid(event ~ model_lab, scales = 'free_y', space = 'free_y', switch = 'x') +
  scale_fill_manual(values = c('In ensemble' = col_high, 'Not in ensemble' = col_none), name = NULL) +
  scale_colour_manual(values = c('In ensemble' = 'white', 'Not in ensemble' = ink_primary)) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(title = paste0('Candidate models in the ensemble, by context and prediction week (', new_version, ')'),
       subtitle = paste0('Columns: prediction (target) week within each candidate model.  ',
                         '+ = added relative to the fixed ', old_version, ' ensemble;  - = dropped relative to it.'),
       x = 'Prediction week', y = NULL,
       caption = paste0(week_note, caption_models)) +
  guides(fill = guide_legend(override.aes = list(colour = 'grey70', linewidth = 0.3))) +
  base_theme +
  theme(strip.text.x    = element_text(size = 7, face = 'bold', lineheight = 0.9),
        axis.text.x     = element_text(size = 6.5))

ggsave(paste0(out_dir, 'ensemble_membership_by_pred_week.pdf'), p2, width = 15, height = fig_height, limitsize = FALSE)
ggsave(paste0(out_dir, 'ensemble_membership_by_pred_week.png'), p2, width = 15, height = fig_height, dpi = 200, limitsize = FALSE)

message('Saved figures and ensemble_membership_by_version.csv to ', out_dir)
