# Compare context-level characteristics across results groups
#
# (1) For each test, code the result as -1 (significant decrease, "G" = green),
#     1 (significant increase, "R" = red) or 0 (no significant change) and combine
#     the sensitivity weeks (-2, -1, 0, 1, 2) into one wide table. Test 1 (binomial
#     p-value) only detects decreases, so it is coded -1/0.
# (2) Flag each context's membership in four result groups. Shorthand: G = -1,
#     R = 1, N = not green (0 or 1), * = any value. Weeks are ordered -2, -1, 0, 1, 2.
#       A (NNGNN): t0 = -1 and every other week != -1
#       B (**GNN): t0 = -1 and t+1, t+2 != -1 (t-2, t-1 ignored)
#       C (**R**): t0 = 1 (other weeks ignored)
#       D (NNNNN): no week = -1
#     The groups overlap (every A context is also in B, and a C context with no -1
#     is also in D), so each group is compared with all other contexts.
# (3) Test whether contexts in each group differ from the rest with respect to:
#       (a) political leaning      - % voted Republican (2020 presidential)
#       (b) political heterogeneity - SD of county-level % Republican
#       (c) baseline visit volume   - median restaurant/bar visits per 10K pop during 2019
#       (d) baseline visit heterogeneity - CV of county-level baseline visit volume
#       (e) cumulative COVID cases per 10K pop at mandate onset
#       (f) population
#     Do this separately for each mandate category (first/second restaurant/bar closures).

# Contexts come from the context lookup table (dropping those with N < min_counties).
# The counties in each context come from the locs_by_context file.

## SET UP
# libraries
library(data.table)
library(ggplot2)
library(patchwork)
library(sf)
source("/ihme/cc_resources/libraries/current/r/get_location_metadata.R")

# args
Scenario <- 'C_flex'
alpha    <- 0.05
min_counties <- 10   # drop contexts with fewer counties than this

# dirs
versions_path <- '/ihme/scratch/users/ems2285/thesis/inputs/sensitivity_version_ids.csv'
root_dir  <- '/ihme/scratch/users/ems2285/thesis/outputs/outputs/'
covar_dir <- '/ihme/scratch/users/ems2285/thesis/aim_3/processed_data/USA_counties/'
config_dir  <- '/ihme/homes/ems2285/repos/simulate-pipeline/config_files/'
lookup_path <- paste0(config_dir, 'context_lookup_inv2_intersect_v3.csv')   # which contexts to analyze
locs_path   <- paste0(config_dir, 'locs_by_context_inv2_intersect_v3.csv')   # which counties are in each context

## LOADING
versions_dt <- fread(versions_path, colClasses = 'character')[scenario==Scenario]
list_of_cols <- c('context_id', 'mandate_num', 'mandate_type', 'state_abbrev', 'N')
states_dt <- get_location_metadata(location_set_id = 128, release_id = 9)[
  level==2, .(loc_id = location_id, state_abbrev = gsub('US-','',local_id))]

# Contexts to analyze: every context in the lookup table with at least min_counties counties (N)
context_info <- fread(lookup_path)[, .(context_id, mandate_num, mandate_type, state_abbrev, N)]
message('Dropping ', context_info[N < min_counties, .N], ' of ', nrow(context_info),
        ' contexts in the lookup table with fewer than ', min_counties, ' counties')
context_info <- context_info[N >= min_counties]

# Mapping of context_id to state location_id
context_state_map <- merge(context_info[, .(context_id, state_abbrev)], states_dt, by='state_abbrev')

# Counties in each context
context_counties <- fread(locs_path)[context_id %in% context_info$context_id, .(context_id, location_id)]
n_check <- merge(context_info[, .(context_id, N)], context_counties[, .(n_locs = .N), by = context_id],
                 by = 'context_id', all.x = TRUE)
if (n_check[is.na(n_locs) | n_locs != N, .N] > 0) {
  warning('N in the context lookup table does not match the number of counties in the locs_by_context file for context(s): ',
          paste(n_check[is.na(n_locs) | n_locs != N, context_id], collapse = ', '))
}


### 1. CODE RESULTS (-1/0/1) AND COMBINE WEEKS

# define a function for processing one week (both tests)
combine_results <- function(row){
  # resolve versions
  week <- versions_dt[row, week]
  version <- versions_dt[row, version]
  input_path <- file.path(root_dir, version)

  # load results from test 1
  p_val <- fread(paste0(input_path,'/effect_size_summary.csv'))[, .SD, .SDcols = c(list_of_cols, 'binom_p')]
  # (one-sided test for a decrease, so only -1 or 0)
  p_val[, (week) := ifelse(binom_p < 0.05, -1, 0)]
  p_val$binom_p <- NULL

  # load results from test 2 (inverse-variance meta-analysis, summarize_results_v2.R)
  rr <- fread(paste0(input_path,'/effect_size_meta.csv'))[, .SD, .SDcols = c(list_of_cols, 'direction_IV')]
  rr[, (week) := fcase(direction_IV == 'decrease',      -1,
                       direction_IV == 'indeterminate',  0,
                       direction_IV == 'increase',       1)]
  rr$direction_IV <- NULL

  list(p_val = p_val, rr = rr)
}

# Build one wide table per test, one column per week
test1_dt <- NULL
test2_dt <- NULL

for (row in seq_len(nrow(versions_dt))) {
  result <- combine_results(row)
  if (is.null(test1_dt)) {
    test1_dt <- result$p_val
    test2_dt <- result$rr
  } else {
    test1_dt <- merge(test1_dt, result$p_val, by = list_of_cols, all = TRUE)
    test2_dt <- merge(test2_dt, result$rr, by = list_of_cols, all = TRUE)
  }
}

week_cols <- setdiff(names(test1_dt), list_of_cols)
week0_col <- "0"

# The week 0 version holds the unshifted mandate onset; use it for observed data
week0_vers <- versions_dt[week==week0_col, version]

# Keep only the contexts selected from the lookup table
all_contexts <- sort(unique(c(test1_dt$context_id, test2_dt$context_id)))
no_results <- setdiff(context_info$context_id, all_contexts)
if (length(no_results) > 0) warning('No test results found for context(s) in the lookup table: ',
                                    paste(no_results, collapse = ', '))
test1_dt <- test1_dt[context_id %in% context_info$context_id]
test2_dt <- test2_dt[context_id %in% context_info$context_id]
context_info <- context_info[context_id %in% all_contexts]
context_counties <- context_counties[context_id %in% all_contexts]


### 2. CATEGORIZE CONTEXTS
# Shorthand: G = -1 (decrease), R = 1 (increase), N = not green (0 or 1), * = any value.
# Weeks are ordered -2, -1, 0, 1, 2. The groups overlap, so membership is stored as one
# logical column per group (in_A ... in_D). Membership is NA when a week the rule
# depends on has no result.
group_labels <- c(A = 'A: NNGNN',
                  B = 'B: **GNN',
                  C = 'C: **R**',
                  D = 'D: NNNNN')
group_cols <- paste0('in_', names(group_labels))

# week columns ordered by shift, and the columns each rule depends on
week_num   <- as.integer(week_cols)
week_cols  <- week_cols[order(week_num)]
week_num   <- sort(week_num)
other_cols <- week_cols[week_num != 0]   # every week except t0
after_cols <- week_cols[week_num > 0]    # t+1, t+2

# TRUE if no value in the columns is -1; NA if any is missing
not_green <- function(dt, cols) Reduce(`&`, lapply(cols, function(col) dt[[col]] != -1))

assign_groups <- function(dt){
  # take mandate type/number from the context lookup table
  dt <- merge(copy(dt)[, .SD, .SDcols = c('context_id', week_cols)],
              context_info[, .(context_id, mandate_num, mandate_type)], by = 'context_id')
  # result pattern across weeks, e.g. 'NNGNN' (? = missing)
  dt[, pattern := do.call(paste0, lapply(.SD, function(x) fcase(x == -1, 'G', x == 1, 'R', x == 0, 'N',
                                                                 default = '?'))),
     .SDcols = week_cols]
  t0 <- dt[[week0_col]]
  dt[, in_A := t0 == -1 & not_green(dt, other_cols)]
  dt[, in_B := t0 == -1 & not_green(dt, after_cols)]
  dt[, in_C := t0 == 1]
  dt[, in_D := not_green(dt, week_cols)]
  # `==` and `&` give NA for missing weeks unless the result is already decided
  # (e.g. t0 = 0 puts a context outside A and B whatever the other weeks are)
  n_missing <- dt[, sum(Reduce(`|`, lapply(.SD, is.na))), .SDcols = group_cols]
  if (n_missing > 0) message(n_missing, ' context(s) have undetermined membership in at least one group (missing week results)')
  # combination of groups each context belongs to, e.g. 'A+B' (used for colouring)
  dt[, groups := apply(.SD, 1, function(x){
    g <- names(group_labels)[which(x)]
    if (length(g) > 0) paste(g, collapse = '+') else if (anyNA(x)) 'Undetermined' else 'None'
  }), .SDcols = group_cols]
  dt
}

# Long table: one row per context and group it belongs to
groups_long <- function(dt){
  long <- melt(dt[, .SD, .SDcols = c('context_id', group_cols)], id.vars = 'context_id',
               variable.name = 'group', value.name = 'member', variable.factor = FALSE)
  long <- long[member == TRUE, .(context_id, group = sub('^in_', '', group))]
  long[, group := factor(group_labels[group], levels = group_labels)]
  long
}

test1_dt <- assign_groups(test1_dt)
test2_dt <- assign_groups(test2_dt)

# Number of contexts in each group (contexts can be counted in more than one group)
count_groups <- function(dt){
  dt[, c(.(n_contexts = .N), lapply(.SD, function(x) sum(x, na.rm = TRUE)),
         .(in_none = sum(groups == 'None'))),
     by = .(mandate_num, mandate_type), .SDcols = group_cols]
}
print(count_groups(test1_dt))
print(count_groups(test2_dt))
print(dcast(test2_dt, pattern ~ mandate_num + mandate_type, fun.aggregate = length, value.var = 'context_id'))


### 3. CONTEXT-LEVEL COVARIATES
# Every covariate is computed over the counties listed for the context in the
# locs_by_context file

county_map <- merge(context_counties, context_info[, .(context_id, mandate_num, mandate_type)], by = 'context_id')

# Population
pop_dt <- fread(paste0(covar_dir, 'population.csv'))[, .(location_id, pop)]
county_map <- merge(county_map, pop_dt, by = 'location_id', all.x = TRUE)

## (f) Population
covars_dt <- county_map[, .(population = as.numeric(sum(pop, na.rm = TRUE))), by = context_id]

## (a), (b) Political leaning and heterogeneity
elect_dt <- fread(paste0(covar_dir, 'election_results.csv'))[party=='REPUBLICAN', .(location_id, votes, total_votes)]
elect_dt <- merge(county_map[, .(context_id, location_id)], elect_dt, by = 'location_id')
pol_dt <- elect_dt[, .(pct_rep = sum(votes) / sum(total_votes),       # pooled across counties
                       pct_rep_sd = sd(votes / total_votes)),         # spread of county-level shares
                   by = context_id]
covars_dt <- merge(covars_dt, pol_dt, by = 'context_id', all.x = TRUE)

## (c), (d) Baseline visit volume and heterogeneity (2019)
sg_dt <- fread(paste0(covar_dir, 'processed_safegraph_data.csv'))[
  location_id %in% unique(context_counties$location_id) & date >= '2019-01-01' & date <= '2019-12-31',
  .(location_id, date, top_category, visit_count)]
sg_dt[, mandate_type := fcase(top_category %like% 'Restaurant', 'restaurant',
                              top_category %like% 'Drinking',   'bar')]
sg_dt <- sg_dt[!is.na(mandate_type) & !is.na(visit_count),
               .(visit_count = sum(visit_count)), by = .(location_id, date, mandate_type)]
sg_dt <- merge(county_map[, .(context_id, location_id, mandate_type, pop)], sg_dt,
               by = c('location_id', 'mandate_type'))

# Context level: pool visits and population across counties each day, then take the 2019 median
visits_ctx <- sg_dt[, .(visits_per_10k = sum(visit_count) / sum(pop) * 10000), by = .(context_id, date)]
visits_ctx <- visits_ctx[, .(base_visits = median(visits_per_10k)), by = context_id]

# Heterogeneity: coefficient of variation of county-level 2019 medians
# (CV rather than SD, so that heterogeneity is not just a function of volume)
visits_cty <- sg_dt[, .(visits_per_10k = median(visit_count / pop * 10000)), by = .(context_id, location_id)]
visits_cty <- visits_cty[, .(base_visits_cv = sd(visits_per_10k) / mean(visits_per_10k)), by = context_id]

covars_dt <- merge(covars_dt, visits_ctx, by = 'context_id', all.x = TRUE)
covars_dt <- merge(covars_dt, visits_cty, by = 'context_id', all.x = TRUE)

## (e) Cumulative COVID cases per 10K at mandate onset
onset_dt <- rbindlist(lapply(c('first', 'second'), function(m_num){
  rbindlist(lapply(c('restaurant', 'bar'), function(m_type){
    fread(paste0(covar_dir, m_num, '_', m_type, '_close.csv'))[
      , .(location_id, onset_date, mandate_num = m_num, mandate_type = m_type)]
  }))
}))
cases_dt <- fread(paste0(covar_dir, 'covid_cases_deaths.csv'))[, .(location_id, date, cuml_cases)]
cases_ctx <- merge(county_map[, .(context_id, location_id, mandate_num, mandate_type, pop)], onset_dt,
                   by = c('location_id', 'mandate_num', 'mandate_type'))
cases_ctx <- merge(cases_ctx, cases_dt, by.x = c('location_id', 'onset_date'),
                   by.y = c('location_id', 'date'), all.x = TRUE)

cases_ctx <- cases_ctx[, .(cases_per_10k = sum(cuml_cases) / sum(pop) * 10000), by = context_id]
covars_dt <- merge(covars_dt, cases_ctx, by = 'context_id', all.x = TRUE)

# Variable labels; skewed variables are log-transformed for the t-test
covar_info <- data.table(
  var   = c('pct_rep', 'pct_rep_sd', 'base_visits', 'base_visits_cv', 'cases_per_10k', 'population'),
  label = c('% voted Republican (2020)', 'Political heterogeneity (SD of county % Rep)',
            'Baseline visits per 10K (2019 median)', 'Baseline visit heterogeneity (CV across counties)',
            'Cumulative cases per 10K at onset', 'Population'),
  log_for_test = c(FALSE, FALSE, TRUE, FALSE, TRUE, TRUE)
)

# Drop baseline visits for now
covar_info <- covar_info[! var %like% 'base']

### 4. STATISTICAL TESTS
# The groups overlap, so each group is compared with all other contexts of the same
# test and mandate category. Separately for each test, mandate category, group and covariate:
#  - Welch t-test, group vs. rest (log scale for skewed variables)
#  - Wilcoxon rank-sum test, group vs. rest (non-parametric; robust to small, skewed groups)
# Wilcoxon p-values are Holm-adjusted across the four groups within each test, mandate
# category and covariate. A comparison needs at least 2 contexts on each side. Contexts
# whose membership is undetermined (missing week results) are left out of that comparison.

mandate_cats <- CJ(mandate_num = c('first', 'second'), mandate_type = c('restaurant', 'bar'))
mandate_cats[, category := paste(mandate_num, mandate_type)]

# Compare x (original scale) between members and non-members; the t-test uses y
# (x, or log(x) for skewed variables)
test_in_vs_rest <- function(x, y, member){
  ok <- !is.na(member) & is.finite(x) & is.finite(y)
  x <- x[ok]; y <- y[ok]; member <- member[ok]
  n_in <- sum(member); n_out <- sum(!member)
  t_p <- w_p <- NA_real_
  if (n_in >= 2 && n_out >= 2) {
    t_p <- tryCatch(t.test(y[member], y[!member])$p.value, error = function(e) NA_real_)
    w_p <- wilcox.test(x[member], x[!member], exact = FALSE)$p.value
  }
  data.table(n_in = n_in, n_out = n_out,
             median_in  = if (n_in  > 0) as.numeric(median(x[member]))  else NA_real_,
             median_out = if (n_out > 0) as.numeric(median(x[!member])) else NA_real_,
             t_p = t_p, wilcox_p = w_p)
}

compare_groups <- function(test_dt, test_name, m_num, m_type){
  dt <- merge(test_dt[mandate_num == m_num & mandate_type == m_type,
                      .SD, .SDcols = c('context_id', 'mandate_num', 'mandate_type', 'pattern', 'groups', group_cols)],
              covars_dt, by = 'context_id')
  category <- paste(m_num, m_type)

  summary_dt <- rbindlist(lapply(seq_len(nrow(covar_info)), function(i){
    v <- covar_info[i, var]
    x <- dt[[v]]
    y <- if (covar_info[i, log_for_test]) log(x) else x
    res <- rbindlist(lapply(names(group_labels), function(g){
      cbind(data.table(group = group_labels[[g]]), test_in_vs_rest(x, y, dt[[paste0('in_', g)]]))
    }))
    res[, wilcox_p_holm := p.adjust(wilcox_p, method = 'holm')]
    cbind(data.table(test = test_name, category = category, variable = v, label = covar_info[i, label]), res)
  }))

  list(test = test_name, category = category, data = dt, summary = summary_dt)
}

results <- list()
for (k in seq_len(nrow(mandate_cats))) {
  m_num  <- mandate_cats[k, mandate_num]
  m_type <- mandate_cats[k, mandate_type]
  results[[paste('Test 1', m_num, m_type)]] <- compare_groups(test1_dt, 'Test 1', m_num, m_type)
  results[[paste('Test 2', m_num, m_type)]] <- compare_groups(test2_dt, 'Test 2', m_num, m_type)
}

summary_dt <- rbindlist(lapply(results, `[[`, 'summary'))
setorder(summary_dt, test, category)   # stable: keeps covariate and group order

num_cols <- names(summary_dt)[sapply(summary_dt, is.numeric)]
print(copy(summary_dt)[, (num_cols) := lapply(.SD, signif, 3), .SDcols = num_cols][])
print(summary_dt[!is.na(wilcox_p_holm) & wilcox_p_holm < alpha])

fwrite(copy(summary_dt)[, (num_cols) := lapply(.SD, signif, 3), .SDcols = num_cols][],
       paste0(root_dir, week0_vers,'/group_comparison.csv'))

### 5. PLOTS
# Each context is shown once for every group it belongs to, plus once in 'All contexts'
all_label <- 'All contexts'
with_all_contexts <- function(dt, members){
  out <- rbind(merge(dt, members, by = 'context_id', allow.cartesian = TRUE),
               copy(dt)[, group := all_label])
  out[, group := factor(as.character(group), levels = c(group_labels, all_label))]
  out
}

plot_groups <- function(res){
  if (nrow(res$data) == 0) return(NULL)
  plot_dt <- melt(res$data, id.vars = 'context_id', measure.vars = covar_info$var,
                  variable.name = 'var', variable.factor = FALSE)
  plot_dt <- with_all_contexts(plot_dt, groups_long(res$data))
  plot_dt <- merge(plot_dt, covar_info, by = 'var')
  # label each point with its state abbreviation
  plot_dt <- merge(plot_dt, context_info[, .(context_id, state_abbrev)], by = 'context_id')
  # log scale for the most skewed variables
  plot_dt[var %in% c('population', 'cases_per_10k'), value := log(value)]
  plot_dt[, label := factor(label, levels = covar_info$label)]
  # annotate each group with its Holm-adjusted Wilcoxon p-value (group vs. rest)
  pvals <- merge(res$summary[!is.na(wilcox_p_holm), .(var = variable, group, wilcox_p_holm)],
                 covar_info[, .(var, label)], by = 'var')
  pvals[, `:=`(label = factor(label, levels = covar_info$label),
               group = factor(group, levels = c(group_labels, all_label)))]

  ggplot(plot_dt[!is.na(value) & is.finite(value)], aes(x = group, y = value)) +
    geom_boxplot(outlier.shape = NA, colour = 'grey65') +
    geom_text(aes(label = state_abbrev), size = 2.5, alpha = 0.8,
              position = position_jitter(width = 0.2, height = 0, seed = 1)) +
    geom_text(data = pvals, aes(x = group, y = -Inf, label = paste0('p = ', signif(wilcox_p_holm, 2))),
              vjust = -0.5, size = 2.6) +
    facet_wrap(~label, scales = 'free_y') +
    scale_x_discrete(name = NULL, drop = FALSE) +
    scale_y_continuous(name = NULL, expand = expansion(mult = c(0.12, 0.05))) +   # room for the p-values
    theme_bw() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1)) +
    ggtitle(paste0(res$test, ', ', res$category, ' closures: context characteristics by result group'),
            subtitle = paste0('Groups overlap; p = Holm-adjusted Wilcoxon test, group vs. all other contexts\n',
                              '(population and cases shown as log(x))'))
}

# one plot per test x mandate category
plots <- Filter(Negate(is.null), lapply(results, plot_groups))
for (p in plots) print(p)


### 6. MAPS

# Load and subset shape file once (contiguous US)
shape_file_path <- "/snfs1/WORK/11_geospatial/admin_shapefiles/2024_07_29/lbd_standard_admin_1.shp"
states_sf <- st_read(shape_file_path, quiet = TRUE)
states_sf <- states_sf[states_sf$ADM0_NAME == "United States" &
                       !(states_sf$ADM1_NAME %in% c("Alaska", "Hawaii")), ]

# Shared categories and colors (same for every map, so one legend covers all)
map_levels <- c("In group", "Not in group", "Undetermined (missing weeks)",
                "Excluded (< 10 counties)", "No mandate / unassigned")
map_colors <- setNames(c("#1F618D", "#AED6F1", "grey55", "grey75", "grey92"), map_levels)

# Full lookup table (before the min_counties filter), to flag states excluded for size
all_lookup <- fread(lookup_path)[, .(mandate_num, mandate_type, state_abbrev, N)]

# Map membership in group g for one test x mandate category
map_groups <- function(res_name, g){
  res <- results[[res_name]]
  m_num  <- res$data$mandate_num[1]
  m_type <- res$data$mandate_type[1]

  member <- res$data[[paste0('in_', g)]]
  dt <- data.table(context_id = res$data$context_id,
                   cat = fcase(is.na(member),    "Undetermined (missing weeks)",
                               member %in% TRUE, "In group",
                               default =         "Not in group"))
  dt <- merge(dt, context_state_map[, .(context_id, state_abbrev)], by = "context_id")[, .(state_abbrev, cat)]

  # states whose context was too small to analyze
  small <- all_lookup[mandate_num == m_num & mandate_type == m_type & N < min_counties,
                      .(state_abbrev, cat = "Excluded (< 10 counties)")]
  dt <- merge(rbind(dt, small), states_dt, by = "state_abbrev")

  map_sf <- merge(states_sf, dt[, .(loc_id, cat)], by = "loc_id", all.x = TRUE)
  map_sf$cat[is.na(map_sf$cat)] <- "No mandate / unassigned"
  map_sf$cat <- factor(map_sf$cat, levels = map_levels)

  ggplot(map_sf) +
    geom_sf(aes(fill = cat), colour = "white", linewidth = 0.2) +
    coord_sf(crs = 5070) +   # CONUS Albers equal-area
    scale_fill_manual(name = NULL, values = map_colors, drop = FALSE) +
    labs(title = group_labels[[g]]) +
    theme_void(base_size = 11)
}

# One 2 x 2 panel per mandate (one map per group) with a single shared legend
map_panel <- function(res_name, title){
  wrap_plots(lapply(names(group_labels), function(g) map_groups(res_name, g)), ncol = 2) +
    plot_layout(guides = "collect") +
    plot_annotation(title = title) &
    theme(legend.position = "bottom")
}
print(map_panel("Test 2 first restaurant", "Test 2, first restaurant mandate: result group membership by state"))
print(map_panel("Test 2 first bar",        "Test 2, first bar mandate: result group membership by state"))


### 7. Effect Size

# load effect size estimates by context
eff_dt <- fread(file.path(root_dir,week0_vers,'effect_size_meta.csv'))
eff_dt <- eff_dt[, .(context_id, RR = RR_IV, RR_lower = RR_IV_lower, RR_upper = RR_IV_upper)]

# Plot effect size (inverse-variance pooled RR and 95% CI) against each covariate for group A
# (NNGNN) contexts. Groups come from Test 2, which is the test based on effect_size_meta.csv.
plot_effect_size <- function(res, subtitle){
  ctx_dt <- res$data[in_A == TRUE]
  if (nrow(ctx_dt) == 0) return(NULL)

  plot_dt <- melt(ctx_dt, id.vars = 'context_id', measure.vars = covar_info$var,
                  variable.name = 'var', variable.factor = FALSE)
  plot_dt <- merge(plot_dt, covar_info[, .(var, label)], by = 'var')
  plot_dt <- merge(plot_dt, eff_dt, by = 'context_id')
  plot_dt <- merge(plot_dt, context_info[, .(context_id, state_abbrev)], by = 'context_id')
  # log scale for the most skewed variables (as in section 5)
  plot_dt[var %in% c('population', 'cases_per_10k'), value := log(value)]
  plot_dt[, label := factor(label, levels = covar_info$label)]

  ggplot(plot_dt[!is.na(value) & is.finite(value)], aes(x = value, y = RR)) +
    geom_hline(yintercept = 1, linetype = 'dashed', colour = 'grey50') +
    geom_errorbar(aes(ymin = RR_lower, ymax = RR_upper), width = 0, colour = 'grey60') +
    geom_point(colour = '#48A860', size = 2) +
    geom_text(aes(label = state_abbrev), size = 2.5, vjust = -0.8) +
    facet_wrap(~label, scales = 'free_x') +
    scale_x_continuous(name = NULL) +
    scale_y_continuous(name = 'Effect size (pooled IV RR and 95% CI)') +
    theme_bw() +
    ggtitle(paste0(subtitle, ': effect size vs. context characteristics'),
            subtitle = paste0(group_labels[['A']], ' contexts (Test 2), n = ', nrow(ctx_dt),
                              '\n(population and cases shown as log(x))'))
}

eff_plots <- list(
  restaurant = plot_effect_size(results$`Test 2 first restaurant`, 'First Restaurant Mandate'),
  bar        = plot_effect_size(results$`Test 2 first bar`,        'First Bar Mandate')
)
for (p in Filter(Negate(is.null), eff_plots)) print(p)


### 8. Mandate Onset
mandate_root <- '/ihme/scratch/users/ems2285/thesis/aim_3/processed_data/USA_counties/'
dining_dt <- fread(file.path(mandate_root,'first_restaurant_close.csv'))
bar_dt <- fread(file.path(mandate_root,'first_bar_close.csv'))
mandate_dt <- fread(file.path(mandate_root,'other_mandate_time_series.csv'))

# Compare the timing of mandate onset between each Test 2 result group and all other
# contexts, for first mandates only: first restaurant closure (dining_dt) for the
# restaurant contexts and first bar closure (bar_dt) for the bar contexts.
#
# Onset dates are county-level, so each context is summarised by the median onset
# date across its counties (as listed in the locs_by_context file). The earliest
# and latest county onset dates are kept to show the spread within each context.

onset_types  <- c('restaurant', 'bar')
onset_labels <- c(restaurant = 'First restaurant closure', bar = 'First bar closure')

# County-level onset dates for the Test 2 first-mandate contexts
onset_cty <- merge(test2_dt[mandate_num == 'first', .(context_id, mandate_type)],
                   county_map[mandate_num == 'first', .(context_id, location_id)], by = 'context_id')
first_onset <- rbind(dining_dt[, .(location_id, onset_date, mandate_type = 'restaurant')],
                     bar_dt[,    .(location_id, onset_date, mandate_type = 'bar')])
onset_cty <- merge(onset_cty, first_onset, by = c('location_id', 'mandate_type'), all.x = TRUE)
n_missing <- onset_cty[is.na(onset_date), .N]
if (n_missing > 0) message(n_missing, ' county(ies) in the Test 2 first-mandate contexts have no onset date')
onset_cty[, onset_num := as.numeric(as.Date(onset_date))]

# Context-level summary (dates held as numbers for the tests, converted back for display)
num_to_date <- function(x) as.Date(round(x), origin = '1970-01-01')
onset_ctx <- onset_cty[!is.na(onset_num), .(n_counties   = .N,
                                             onset_median = median(onset_num),
                                             onset_min    = min(onset_num),
                                             onset_max    = max(onset_num)),
                       by = .(context_id, mandate_type)]
onset_ctx[, onset_spread_days := onset_max - onset_min]
onset_ctx <- merge(onset_ctx, context_info[, .(context_id, state_abbrev)], by = 'context_id')
onset_ctx <- merge(onset_ctx, test2_dt[, .SD, .SDcols = c('context_id', 'groups', group_cols)], by = 'context_id')

# Long version: one row per context and group it belongs to
onset_long <- merge(onset_ctx[, !group_cols, with = FALSE], groups_long(test2_dt), by = 'context_id')

# Group-level description of context median onset dates
onset_summary <- onset_long[, .(n_contexts   = .N,
                                median_onset = num_to_date(median(onset_median)),
                                q25_onset    = num_to_date(quantile(onset_median, 0.25)),
                                q75_onset    = num_to_date(quantile(onset_median, 0.75)),
                                earliest     = num_to_date(min(onset_median)),
                                latest       = num_to_date(max(onset_median)),
                                median_within_ctx_spread_days = median(onset_spread_days)),
                            by = .(mandate_type, group)]
onset_summary[, mandate_type := factor(mandate_type, levels = onset_types)]
setorder(onset_summary, mandate_type, group)
print(onset_summary)

# Tests: Wilcoxon rank-sum, group vs. all other contexts, Holm-adjusted across the four
# groups within each mandate type (as in section 4)
onset_tests <- rbindlist(lapply(onset_types, function(m_type){
  sub <- onset_ctx[mandate_type == m_type]
  res <- rbindlist(lapply(names(group_labels), function(g){
    cbind(data.table(mandate_type = m_type, group = group_labels[[g]]),
          test_in_vs_rest(sub$onset_median, sub$onset_median, sub[[paste0('in_', g)]]))
  }))
  res[, wilcox_p_holm := p.adjust(wilcox_p, method = 'holm')]
}))
onset_tests[, `:=`(median_in = num_to_date(median_in), median_out = num_to_date(median_out))]
print(onset_tests)

# Figure 1: one point per context (state abbreviation) at its median county onset
# date, repeated for every group it belongs to and in 'All contexts'; boxplots
# summarise the distribution of context medians within each group
plot_onset <- with_all_contexts(onset_ctx[, .(context_id, mandate_type, state_abbrev, onset_median)],
                                groups_long(test2_dt))
plot_onset[, onset_median := num_to_date(onset_median)]
plot_onset[, facet := factor(onset_labels[mandate_type], levels = onset_labels[onset_types])]
onset_pvals <- onset_tests[!is.na(wilcox_p_holm)]
onset_pvals[, `:=`(facet = factor(onset_labels[mandate_type], levels = onset_labels[onset_types]),
                   group = factor(group, levels = c(group_labels, all_label)))]

onset_plot <- ggplot(plot_onset, aes(x = group, y = onset_median)) +
  geom_boxplot(outlier.shape = NA, colour = 'grey65') +
  geom_text(aes(label = state_abbrev), size = 2.5, alpha = 0.8,
            position = position_jitter(width = 0.2, height = 0, seed = 1)) +
  geom_text(data = onset_pvals, aes(x = group, y = as.Date(-Inf, origin = '1970-01-01'), label = paste0('p = ', signif(wilcox_p_holm, 2))),
            vjust = -0.5, size = 2.6) +
  facet_wrap(~facet, scales = 'free_y') +
  scale_x_discrete(name = NULL, drop = FALSE) +
  scale_y_date(name = 'Onset date (median across counties)', date_labels = '%b %d',
               expand = expansion(mult = c(0.12, 0.05))) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1)) +
  ggtitle('Test 2, first closures: mandate onset date by result group',
          subtitle = 'Groups overlap; p = Holm-adjusted Wilcoxon test, group vs. all other contexts')
print(onset_plot)

# Figure 2: within-state variation in onset date. One row per context, ordered by
# its median onset date; circle size is the share of the context's counties with
# that onset date, the black tick marks the median, and colour shows the combination
# of result groups the context belongs to
var_cty <- merge(onset_cty[!is.na(onset_num), .(context_id, mandate_type, onset_num)],
                 onset_ctx[, .(context_id, state_abbrev, groups, onset_median, onset_spread_days)], by = 'context_id')
var_cty[, groups := factor(groups, levels = sort(unique(groups)))]
# order rows within each mandate type by median onset (the key keeps the two panels separate)
var_cty[, row_key := paste(state_abbrev, mandate_type, sep = '__')]
row_order <- unique(var_cty[order(mandate_type, -onset_median, state_abbrev), row_key])
var_cty[, row_key := factor(row_key, levels = row_order)]
var_cty[, facet := factor(onset_labels[mandate_type], levels = onset_labels[onset_types])]
var_cty[, `:=`(onset_date = num_to_date(onset_num), onset_median = num_to_date(onset_median))]
var_med <- unique(var_cty[, .(row_key, facet, onset_median)])

onset_var_plot <- ggplot(var_cty, aes(x = onset_date, y = row_key)) +
  geom_count(aes(size = after_stat(prop), colour = groups, group = row_key), alpha = 0.6) +
  geom_point(data = var_med, aes(x = onset_median), shape = '|', size = 4, colour = 'black') +
  facet_wrap(~facet, scales = 'free') +
  scale_y_discrete(name = NULL, labels = function(x) sub('__.*', '', x)) +
  scale_x_date(name = 'County onset date', date_labels = '%b %d') +
  scale_size_area(name = 'Share of counties', max_size = 5) +
  scale_colour_brewer(name = 'Result groups', palette = 'Dark2', drop = FALSE) +
  theme_bw() +
  theme(axis.text.y = element_text(size = 6)) +
  ggtitle('Test 2, first closures: within-state variation in mandate onset date',
          subtitle = paste0('One row per state, ordered by median onset; | = median county onset date\n',
                            paste(group_labels, collapse = '; ')))
print(onset_var_plot)
