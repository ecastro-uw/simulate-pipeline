# County-level effect size vs. county-level covariates
#
# For each requested context (e.g. one state x mandate in Investigation 2), plot each county's
# effect size against four county-level characteristics, to see whether any of them are
# associated with larger effects within the state:
#   (1) Political affiliation    - Republican share of the presidential vote (election_results.csv;
#                                  2020, with 2016 as fallback, as in prep_election_results.R)
#   (2) Population               - 2020 census estimate (population.csv), log scale
#   (3) Cumulative COVID-19 cases - cumulative cases per 10K population on the county's mandate
#                                  onset date (covid_cases_deaths.csv; NYT data, 2020 only, so
#                                  onsets after 2020-12-31 have no value)
#   (4) Baseline visit volume    - median daily SafeGraph visits per 10K population during 2019
#                                  (processed_safegraph_data.csv; log scale): restaurant visits for
#                                  restaurant-mandate contexts, bar (Drinking Places) visits for
#                                  bar-mandate contexts
#
# Effect size: yi from county_theta_variance.csv (written by pipeline/summarize_results_v2.R),
# the mean of the county's theta draws, where theta = y - y_hat is a log rate ratio. It is plotted
# as RR = exp(yi) on a log axis, so RR < 1 is a decrease in visits. Error bars are
# exp(yi +/- 1.96 * sdi). The dashed horizontal line is the pooled inverse-variance RR for the
# context (effect_size_meta.csv), when one was estimated.
#
# Each panel also shows:
#   * a weighted linear fit of yi on x (weights 1/vi, the same weights as the inverse-variance
#     meta-analysis), with its 95% CI
#   * Spearman's rank correlation between x and yi (unweighted), with its p-value
#   * n = the number of counties with both an effect size and a covariate value
#
# Output: one PDF with one page per context, each page holding one panel per covariate.
#
# Usage: set the args below and source the script, or set run_now <- FALSE, source it, and call
#   plot_county_covariates(context_ids = c(3, 7, 12), version_id = '20261201.05')

### Prep
# libraries
library(data.table)
library(ggplot2)
library(patchwork)
library(scales)

# args
version_id  <- '20261201.05'
context_ids <- c(1)          # one context id or a vector of them
out_file    <- NULL          # NULL: <version dir>/county_covariates/effect_size_vs_covariates_<ids>.pdf
run_now     <- TRUE          # FALSE: only define the functions (e.g. to call plot_county_covariates() yourself)

# directories
root_dir  <- '/ihme/scratch/users/ems2285/thesis/outputs/outputs/'
covar_dir <- '/ihme/scratch/users/ems2285/thesis/aim_3/processed_data/USA_counties/'

# covariates to plot (in panel order) and their labels
covariate_info <- data.table(
  covariate = c('political', 'population', 'cases', 'visits'),
  x_lab     = c('Republican vote share (%)',
                'Population (log scale)',
                'Cumulative COVID-19 cases per 10K at mandate onset',
                'Median daily visits per 10K (2019, log scale)'),
  title     = c('Political affiliation', 'Population', 'Cumulative COVID-19 cases',
                'Baseline visit volume'),
  log_x     = c(FALSE, TRUE, FALSE, TRUE)
)


### Load data
# Effect sizes, pooled RRs and context definitions for a version
load_version_results <- function(version_id){
  version_dir <- file.path(root_dir, version_id)
  theta_path  <- file.path(version_dir, 'county_theta_variance.csv')
  if (!file.exists(theta_path)){
    stop('No county_theta_variance.csv for version ', version_id,
         '. Run pipeline/summarize_results_v2.R first.')
  }
  list(
    effects = fread(theta_path)[, .(context_id, location_id, yi, vi, sdi)],
    pooled  = fread(file.path(version_dir, 'effect_size_meta.csv'))[, .(context_id, RR_IV)],
    lookup  = fread(file.path(version_dir, 'inputs/context_lookup_table.csv'))
  )
}

# County covariates for a set of counties. Returns one row per location_id (and mandate type for
# visits, mandate for cases), so it can be computed once for all requested contexts.
load_covariates <- function(locs, mandates){

  # (2) Population
  pop_dt <- unique(fread(paste0(covar_dir, 'population.csv'))[location_id %in% locs,
                                                              .(location_id, county, pop)],
                   by = 'location_id')

  # (1) Political affiliation: Republican share of all votes cast
  pol_dt <- fread(paste0(covar_dir, 'election_results.csv'))[location_id %in% locs & party == 'REPUBLICAN',
                                                             .(location_id, political = 100 * votes / total_votes)]

  # (3) Cumulative cases per 10K on the onset date of each mandate (mandate = e.g. 'first_restaurant')
  cases_raw <- fread(paste0(covar_dir, 'covid_cases_deaths.csv'),
                     select = c('location_id', 'date', 'cuml_cases'))[location_id %in% locs]
  cases_raw[, date := as.Date(date)]
  cases_dt <- rbindlist(lapply(mandates, function(m){
    onset <- fread(paste0(covar_dir, m, '_close.csv'))[location_id %in% locs, .(location_id, onset_date)]
    onset[, onset_date := as.Date(onset_date)]
    dt <- merge(onset, cases_raw, by.x = c('location_id', 'onset_date'), by.y = c('location_id', 'date'),
                all.x = TRUE)
    dt[, .(mandate = m, location_id, onset_date, cuml_cases)]
  }))
  cases_dt <- merge(cases_dt, pop_dt[, .(location_id, pop)], by = 'location_id', all.x = TRUE)
  cases_dt[, cases := 10000 * cuml_cases / pop]

  # (4) Baseline visits: median daily visits per 10K in 2019, by category
  sg_dt <- fread(paste0(covar_dir, 'processed_safegraph_data.csv'),
                 select = c('location_id', 'date', 'top_category', 'visit_count'))[location_id %in% locs]
  sg_dt[, date := as.Date(date)]
  sg_dt <- sg_dt[date >= as.Date('2019-01-01') & date <= as.Date('2019-12-31')]
  sg_dt[, mandate_type := fifelse(top_category %like% 'Restaurants', 'restaurant',
                                  fifelse(top_category %like% 'Drinking', 'bar', NA_character_))]
  sg_dt <- sg_dt[!is.na(mandate_type), .(visit_count = sum(visit_count)),
                 by = .(location_id, mandate_type, date)]
  sg_dt <- merge(sg_dt, pop_dt[, .(location_id, pop)], by = 'location_id')
  visits_dt <- sg_dt[, .(visits = median(10000 * visit_count / pop, na.rm = TRUE),
                         n_days = .N),
                     by = .(location_id, mandate_type)]

  list(pop = pop_dt, pol = pol_dt, cases = cases_dt[, .(mandate, location_id, cases)],
       visits = visits_dt[, .(location_id, mandate_type, visits)])
}


### Plotting
# Spearman correlation label for one panel
corr_label <- function(x, y){
  ok <- is.finite(x) & is.finite(y)
  n  <- sum(ok)
  if (n < 3) return(paste0('n = ', n))
  ct <- suppressWarnings(cor.test(x[ok], y[ok], method = 'spearman', exact = FALSE))
  paste0('n = ', n, ';  Spearman rho = ', sprintf('%.2f', ct$estimate),
         ' (p = ', format.pval(ct$p.value, digits = 2, eps = 0.001), ')')
}

# One panel: effect size vs one covariate
plot_one_covariate <- function(dt, info, pooled_rr){

  dt <- dt[is.finite(x) & is.finite(yi)]
  if (info$log_x) dt <- dt[x > 0]

  p <- ggplot(dt, aes(x = x, y = exp(yi))) +
    geom_hline(yintercept = 1, color = 'grey40') +
    geom_errorbar(aes(ymin = exp(yi - 1.96 * sdi), ymax = exp(yi + 1.96 * sdi)),
                  width = 0, color = 'grey60', alpha = 0.6) +
    geom_point(size = 1.8, alpha = 0.8, color = '#2c5f8a') +
    scale_y_log10(name = 'Rate ratio (log scale)') +
    labs(title = info$title, subtitle = corr_label(dt$x, dt$yi)) +
    theme_bw(base_size = 10) +
    theme(plot.subtitle = element_text(size = 8))

  if (is.finite(pooled_rr)) p <- p + geom_hline(yintercept = pooled_rr, linetype = 'dashed', color = '#b2182b')
  if (nrow(dt) >= 3) {
    p <- p + geom_smooth(aes(weight = 1 / vi), method = 'lm', formula = y ~ x,
                         color = '#b2182b', fill = '#b2182b', alpha = 0.15, linewidth = 0.7)
  }
  if (info$log_x) {
    p <- p + scale_x_log10(name = info$x_lab, labels = label_comma())
  } else {
    p <- p + scale_x_continuous(name = info$x_lab)
  }
  p
}

# Page title from the context definition (works for Investigation 1 and 2 lookups)
context_title <- function(ctx){
  dims <- intersect(c('state_abbrev', 'pop_cat', 'pol_cat'), names(ctx))
  dims_txt <- paste(sapply(dims, function(d) ctx[[d]]), collapse = ', ')
  paste0('Context ', ctx$context_id, ': ', ctx$mandate_num, ' ', ctx$mandate_type, ' closure',
         if (nzchar(dims_txt)) paste0(' (', dims_txt, ')') else '')
}

# One page: all covariates for one context
plot_one_context <- function(context, results, covars){

  ctx <- results$lookup[context_id == context]
  if (nrow(ctx) == 0) stop('Context ', context, ' is not in the context lookup table.')
  mandate_key <- paste0(ctx$mandate_num, '_', ctx$mandate_type)

  eff <- results$effects[context_id == context]
  if (nrow(eff) == 0){
    warning('Context ', context, ': no county effect sizes in county_theta_variance.csv; skipped.')
    return(NULL)
  }
  pooled_rr <- results$pooled[context_id == context, RR_IV]
  pooled_rr <- if (length(pooled_rr) == 1) pooled_rr else NA_real_

  # x values for each covariate
  x_by_cov <- list(
    political  = covars$pol[, .(location_id, x = political)],
    population = covars$pop[, .(location_id, x = pop)],
    cases      = covars$cases[mandate == mandate_key, .(location_id, x = cases)],
    visits     = covars$visits[mandate_type == ctx$mandate_type, .(location_id, x = visits)]
  )

  panels <- lapply(seq_len(nrow(covariate_info)), function(i){
    info <- covariate_info[i]
    dt <- merge(eff, x_by_cov[[info$covariate]], by = 'location_id', all.x = TRUE)
    plot_one_covariate(dt, info, pooled_rr)
  })

  # caption: counties missing covariate values
  missing_txt <- sapply(covariate_info$covariate, function(cv){
    n_miss <- length(setdiff(eff$location_id, x_by_cov[[cv]][is.finite(x), location_id]))
    if (n_miss > 0) paste0(cv, ': ', n_miss) else NA_character_
  })
  missing_txt <- missing_txt[!is.na(missing_txt)]
  caption <- paste0('Points: counties (error bars: 95% interval from theta draws). ',
                    'Red line: inverse-variance weighted linear fit of log RR on x. ',
                    'Dashed red line: pooled inverse-variance RR for the context.',
                    if (length(missing_txt) > 0)
                      paste0('\nCounties with no covariate value (not plotted) - ',
                             paste(missing_txt, collapse = '; ')) else '')

  wrap_plots(panels, ncol = 2) +
    plot_annotation(title = context_title(ctx),
                    subtitle = paste0(nrow(eff), ' counties; RR < 1 = fewer visits than predicted'),
                    caption = caption,
                    theme = theme(plot.caption = element_text(hjust = 0, size = 8)))
}

# Main function: write a PDF with one page per context
plot_county_covariates <- function(context_ids, version_id, out_file = NULL, width = 11, height = 8.5){

  results <- load_version_results(version_id)
  bad_ids <- setdiff(context_ids, results$lookup$context_id)
  if (length(bad_ids) > 0) stop('Context id(s) not in the lookup for version ', version_id, ': ',
                                paste(bad_ids, collapse = ', '))

  # load covariates once for every county in the requested contexts
  ctx_dt   <- results$lookup[context_id %in% context_ids]
  locs     <- unique(results$effects[context_id %in% context_ids, location_id])
  mandates <- unique(paste0(ctx_dt$mandate_num, '_', ctx_dt$mandate_type))
  covars   <- load_covariates(locs, mandates)

  if (is.null(out_file)){
    out_dir <- file.path(root_dir, version_id, 'county_covariates')
    dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
    id_txt <- if (length(context_ids) <= 5) paste(context_ids, collapse = '_') else
      paste0(length(context_ids), '_contexts')
    out_file <- file.path(out_dir, paste0('effect_size_vs_covariates_', id_txt, '.pdf'))
  }

  pdf(out_file, width = width, height = height)
  on.exit(dev.off(), add = TRUE)
  for (context in context_ids){
    p <- plot_one_context(context, results, covars)
    if (!is.null(p)) print(p)
  }
  message('Saved ', out_file)
  invisible(out_file)
}


### Run
if (run_now) {
  plot_county_covariates(context_ids = context_ids, version_id = version_id, out_file = out_file)
}
