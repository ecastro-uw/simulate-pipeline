# NOTE: SUPERSEDED. This script relies on the shift-specific lookups with model_* columns
#   (context_lookup_inv2[_intersect][_SHIFT]_v3.csv) and the second pass of define_location_groups.R,
#   which have been removed. Candidate model inclusion is now decided within the pipeline for each
#   context and forecast target week; see batched_output/model_inclusion_context_*.csv in each run.
#
# Candidate model inclusion by mandate shift week: per-week rule vs. old all-5-weeks rule
#
# Per-week rule (current): for each shift week (onset shifted -2, -1, 0, +1, +2 weeks), the
#   covariate inclusion criteria from define_location_groups.R are evaluated on the intersect
#   counties for that week (context_lookup_inv2_intersect[_SHIFT]_v3.csv, written by the second
#   pass of define_location_groups.R with restrict_to_intersect = TRUE).
# Old rule (previous combine_location_groups.R): a model was included only if it met the criteria
#   in all 5 shift weeks, i.e. the min of each model flag across the 5 unrestricted
#   context_lookup_inv2[_SHIFT]_v3.csv files. The same flags apply to every shift week.
#
# Outputs (in out_dir):
#   model_inclusion_by_shift.pdf
#     page 1   : number of contexts including each model, by shift week (bars = per-week rule,
#                dashed line = old rule)
#     pages 2-5: one heatmap per event (first/second x restaurant/bar); state x shift week, by model.
#                '+' marks models gained under the per-week rule, '-' models lost.
#   model_inclusion_comparison.csv  - the long table behind the figure
#
# Models 1-3 (random walk, random walk with trend, OLS: lagged y) are always included and not shown.

### Prep
library(data.table)
library(ggplot2)

# directories
config_dir <- '/ihme/homes/ems2285/repos/simulate-pipeline/config_files/'
out_dir    <- '/ihme/scratch/users/ems2285/thesis/outputs/model_inclusion/'
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Optional: a saved copy of the old (min-rule) context_lookup_inv2_intersect_v3.csv, used only to
# check that the old rule is reproduced correctly here. NULL to skip the check.
old_reference_path <- '/ihme/scratch/users/ems2285/thesis/outputs/outputs/20261013.02/inputs/context_lookup_table.csv'

# shift weeks and their file tags
shifts <- data.table(week  = c(-2, -1, 0, 1, 2),
                     label = c('-2', '-1', '0', '+1', '+2'),
                     tag   = c('_TWO_WEEKS_PRE', '_ONE_WEEK_PRE', '', '_ONE_WEEK_POST', '_TWO_WEEKS_POST'))

key_cols    <- c('mandate_type', 'mandate_num', 'state_abbrev')
model_cols  <- paste0('model_', 1:11)
shown_cols  <- paste0('model_', 4:11)
model_names <- c(model_4  = 'Cases',
                 model_5  = 'Deaths',
                 model_6  = 'Cases + deaths',
                 model_7  = 'Schools',
                 model_8  = 'Gatherings',
                 model_9  = 'Gym',
                 model_10 = 'Bar',
                 model_11 = 'Sum of mandates')
model_labs  <- paste0(sub('model_', 'Model ', names(model_names)), '\n', model_names)
names(model_labs) <- names(model_names)

event_levels <- c('first_restaurant', 'first_bar', 'second_restaurant', 'second_bar')
event_titles <- c(first_restaurant  = 'First restaurant closures',
                  first_bar         = 'First bar closures',
                  second_restaurant = 'Second restaurant closures',
                  second_bar        = 'Second bar closures')

status_levels <- c('Included under both rules', 'Per-week rule only', 'Old rule only', 'Excluded under both rules')
status_fill   <- c('Included under both rules' = '#1757ac',
                   'Per-week rule only'        = '#84b9f3',
                   'Old rule only'             = '#f47230',
                   'Excluded under both rules' = '#efefef')
status_glyph  <- c('Included under both rules' = '',
                   'Per-week rule only'        = '+',
                   'Old rule only'             = '-',
                   'Excluded under both rules' = '')
ink_primary   <- '#191919'
ink_secondary <- '#666666'


### Load data
# Intersect context definitions (shared by all shift weeks)
defs <- fread(paste0(config_dir, 'context_defs_inv2_intersect_v3.csv'))

# Per-week rule: one intersect lookup per shift week
new_list <- lapply(seq_len(nrow(shifts)), function(i) {
  path <- paste0(config_dir, 'context_lookup_inv2_intersect', shifts$tag[i], '_v3.csv')
  if (!file.exists(path)) {
    stop('Missing ', basename(path), '. Run define_location_groups.R with restrict_to_intersect = TRUE ',
         'for mandate_shift_wks = ', shifts$week[i], ' first.')
  }
  dt <- fread(path)
  # must describe the same contexts as the intersect definitions
  chk <- merge(dt[, .(context_id, state_abbrev, N)], defs[, .(context_id, state_abbrev, N)],
               by = 'context_id', all = TRUE)
  if (chk[, anyNA(state_abbrev.x) || anyNA(state_abbrev.y) || any(state_abbrev.x != state_abbrev.y) || any(N.x != N.y)]) {
    stop(basename(path), ' does not match context_defs_inv2_intersect_v3.csv (context ids, states or N).')
  }
  dt <- melt(dt[, .SD, .SDcols = c('context_id', model_cols)], id.vars = 'context_id',
             variable.name = 'model', value.name = 'new', variable.factor = FALSE)
  dt[, week := shifts$week[i]]
  dt
})
new_dt <- rbindlist(new_list)

# Old rule: min of each model flag across the 5 unrestricted shift-week lookups
old_stacked <- rbindlist(lapply(shifts$tag, function(tag) {
  fread(paste0(config_dir, 'context_lookup_inv2', tag, '_v3.csv'))[, .SD, .SDcols = c(key_cols, model_cols)]
}))
old_stacked[, n_tables := .N, by = key_cols]
old_wide <- old_stacked[n_tables == nrow(shifts), lapply(.SD, min), by = key_cols, .SDcols = model_cols]
old_wide <- merge(defs[, c('context_id', key_cols), with = FALSE], old_wide, by = key_cols, all.x = TRUE)
if (anyNA(old_wide)) stop('Some intersect contexts are missing from the unrestricted shift-week lookups.')

if (!is.null(old_reference_path)) {
  ref <- fread(old_reference_path)[, .SD, .SDcols = c(key_cols, model_cols)]
  cmp <- merge(old_wide, ref, by = key_cols, suffixes = c('', '_ref'))
  mismatch <- sapply(model_cols, function(m) sum(cmp[[m]] != cmp[[paste0(m, '_ref')]]))
  if (any(mismatch > 0)) warning('Old rule does not match ', basename(old_reference_path), ': ',
                                 paste(names(mismatch)[mismatch > 0], collapse = ', '))
  else message('Old rule reproduces ', basename(old_reference_path), '.')
}

old_dt <- melt(old_wide[, .SD, .SDcols = c('context_id', model_cols)], id.vars = 'context_id',
               variable.name = 'model', value.name = 'old', variable.factor = FALSE)


### Combine
long <- merge(new_dt, old_dt, by = c('context_id', 'model'))
long <- merge(defs[, .(context_id, mandate_type, mandate_num, state_abbrev, N)], long, by = 'context_id')
long[, event := factor(paste(mandate_num, mandate_type, sep = '_'), levels = event_levels)]
long[, status := fcase(new == 1 & old == 1, status_levels[1],
                       new == 1 & old == 0, status_levels[2],
                       new == 0 & old == 1, status_levels[3],
                       default = status_levels[4])]
long[, status := factor(status, levels = status_levels)]
long[, week_lab := factor(shifts$label[match(week, shifts$week)], levels = shifts$label)]
setorder(long, event, state_abbrev, model, week)

fwrite(long[, .(context_id, event, state_abbrev, N, model, shift_week = week, per_week_rule = new,
                old_rule = old, status)],
       paste0(out_dir, 'model_inclusion_comparison.csv'))

# Console summary
print(dcast(long[model %in% shown_cols, .N, by = .(model, status)], model ~ status, value.var = 'N', fill = 0))

plot_dt <- long[model %in% shown_cols]
plot_dt[, model_lab := factor(model_labs[model], levels = model_labs)]

rule_caption <- paste0(
  'Per-week rule: covariate inclusion criteria evaluated separately for each shift week on the intersect counties.\n',
  'Old rule: model included only if it met the criteria in all 5 shift weeks (same for every week).\n',
  'Models 1-3 (random walk, random walk with trend, OLS: lagged y) are always included and not shown.')

base_theme <- theme_minimal(base_size = 10) +
  theme(text             = element_text(colour = ink_primary),
        axis.text        = element_text(colour = ink_secondary),
        plot.caption     = element_text(colour = ink_secondary, hjust = 0),
        strip.text       = element_text(face = 'bold'),
        legend.position  = 'top',
        legend.justification = 'left')


### Page 1: counts by model and shift week
counts <- plot_dt[, .(n_new = sum(new)), by = .(model_lab, week_lab)]
old_counts <- plot_dt[week == 0, .(n_old = sum(old)), by = model_lab]

p_counts <- ggplot(counts, aes(x = week_lab, y = n_new)) +
  geom_col(fill = status_fill[['Included under both rules']], width = 0.7) +
  geom_text(aes(label = n_new), vjust = -0.4, size = 3, colour = ink_primary) +
  geom_hline(data = old_counts, aes(yintercept = n_old), linetype = 'dashed', colour = ink_secondary, linewidth = 0.5) +
  geom_text(data = old_counts, aes(x = Inf, y = n_old, label = paste0('old rule: ', n_old)),
            hjust = 1, vjust = -0.5, size = 2.8, colour = ink_secondary) +
  facet_wrap(~model_lab, nrow = 2) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = 'Contexts including each candidate model, by mandate shift week',
       subtitle = paste0('Bars: per-week rule. Dashed line: old all-5-weeks rule. ',
                         nrow(defs), ' intersect contexts in total.'),
       x = 'Mandate onset shift (weeks)', y = 'Number of contexts', caption = rule_caption) +
  base_theme +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank())


### Pages 2-5: heatmap per event
plot_event <- function(ev) {
  dt <- plot_dt[event == ev]
  dt[, state_abbrev := factor(state_abbrev, levels = rev(sort(unique(state_abbrev))))]
  dt[, glyph := status_glyph[as.character(status)]]
  ggplot(dt, aes(x = week_lab, y = state_abbrev, fill = status)) +
    geom_tile(colour = 'white', linewidth = 0.6) +
    geom_text(aes(label = glyph), colour = ink_primary, size = 3, fontface = 'bold') +
    facet_grid(~model_lab) +
    scale_fill_manual(values = status_fill, drop = FALSE, name = NULL) +
    scale_x_discrete(expand = c(0, 0)) +
    scale_y_discrete(expand = c(0, 0)) +
    labs(title = paste0(event_titles[[ev]], ': candidate model inclusion by mandate shift week'),
         subtitle = '+ = included only under the per-week rule;  - = included only under the old rule',
         x = 'Mandate onset shift (weeks)', y = NULL, caption = rule_caption) +
    base_theme +
    theme(panel.grid = element_blank(),
          panel.spacing.x = unit(6, 'pt'),
          axis.text.x = element_text(size = 7))
}


### Save
pdf(paste0(out_dir, 'model_inclusion_by_shift.pdf'), width = 13, height = 10)
print(p_counts)
for (ev in event_levels) {
  if (nrow(plot_dt[event == ev]) > 0) print(plot_event(ev))
}
dev.off()
message('Saved ', out_dir, 'model_inclusion_by_shift.pdf and model_inclusion_comparison.csv')
