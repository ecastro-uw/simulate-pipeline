# Create location groups (context_ids) to be run through the pipeline together
# Outputs (suffix = inv{inv_num}_{TAG}, where TAG indicates the mandate shift, e.g. NO_SHIFT):
# (1) context_lookup_{suffix}.csv     - One row per context id; maps the ID to its definition.
# (2) locs_by_context_{suffix}.csv    - Long-format mapping of location_id to context_id.
# (3) dropped_locations_{suffix}.csv  - Log of locations dropped during QC and the reason.
#
# Candidate model inclusion is decided within the pipeline for each context and forecast target
# week (pipeline/select_models.R), so the lookup has no model_* columns.
#
# Workflow for the onset-shift sensitivity analysis:
#   1. Run this script once per shift week (mandate_shift_wks = -2, -1, 0, 1, 2).
#   2. Run combine_location_groups.R to write the lookup files for the locations shared by all
#      shift weeks (suffix inv2_INTERSECT).
# The pipeline can be run on any of these lookups (single shift week or INTERSECT).


# Investigation 1:
# For each of the four imposition categories (1st/2nd restaurant/bar), group US counties
# by size (big/small) and political affiliation (rep/dem/mod). 

# Investigation 2:
# For each of the four imposition categories (1st/2nd restaurant/bar), group US counties by
# state.

# Investigation 3:
# Location group definitions TBD

library(data.table)
library(lubridate)
source("/ihme/cc_resources/libraries/current/r/get_location_metadata.R")

### (1) SETUP ###

# --- Args ---
inv_num <- 2
mandate_shift_wks <- 0  # Shift mandate onset dates by this many weeks (-2 to 2)
country   <- 'USA'      # USA or Brazil
loc_units <- 'counties' # states or counties
data_source <- 'safegraph'

# Output file suffix: inv{inv_num}_{TAG}, where TAG indicates the mandate shift
shift_tags <- c('-2' = 'TWO_WEEKS_PRE', '-1' = 'ONE_WEEK_PRE', '0' = 'NO_SHIFT',
                '1'  = 'ONE_WEEK_POST', '2'  = 'TWO_WEEKS_POST')
shift_tag <- shift_tags[as.character(mandate_shift_wks)]
if (is.na(shift_tag)) stop('No file tag defined for mandate_shift_wks = ', mandate_shift_wks)
suffix <- paste0('inv', inv_num, '_', shift_tag)

# --- Paths ---
input_root <- paste0('/ihme/scratch/users/ems2285/thesis/aim_3/processed_data/', country, '_', loc_units, '/')
out_dir    <- '/ihme/homes/ems2285/repos/simulate-pipeline/config_files/'

# --- Thresholds ---
pop_threshold    <- 100000  # Counties >= this are classified "big"
pol_threshold    <- 0.55    # Party vote share above this → D or R; otherwise M
fixed_train_wks  <- TRUE    # TRUE: all contexts use exactly max_train_wks of training data.
                            # FALSE: second impositions use all weeks between the end of the washout
                            #        period and onset (may exceed max_train_wks).
                            # Should match 'fixed_train_wks' in config.yaml
padding          <- 1       # Washout period after first lift (weeks); should match 'padding' in config.yaml
max_train_wks    <- 8       # Training window length (weeks); should match 'default_train_wks' in config.yaml
min_train_wks    <- 5       # Shortest training window used in the pipeline (weeks -8 to -4, for the earliest hold-out forecast)
min_train_flex   <- 3       # Flexibility window around minimum for second impositions (weeks; only used if fixed_train_wks is FALSE)
# Second imposition must be >= this many weeks after first lift
min_interval_wks <- if (fixed_train_wks) max_train_wks + padding else 8
#mandate_lo       <- 0.1     # Mandate must be active in > this fraction of location-weeks to be eligible
#mandate_hi       <- 0.9     # Mandate must be active in < this fraction of location-weeks to be eligible
#epi_threshold    <- 0.05    # Cases/deaths must be non-zero in > this fraction of location-weeks to be eligible

if (inv_num==1){
  # Load population data and define bins (big/small)
  pop_dt <- fread(file.path(input_root, 'population.csv'))
  pop_dt[, pop_cat := ifelse(pop >= pop_threshold, 'big', 'small')]
  
  # Load political affiliation data and define bins (D/M/R)
  elect_dt   <- fread(file.path(input_root, 'election_results.csv'))
  elect_dt[, pct := votes / total_votes]
  elect_wide <- dcast(elect_dt, location_id ~ party, value.var = 'pct')
  elect_wide[, pol_cat := ifelse(DEMOCRAT > pol_threshold, 'D', ifelse(REPUBLICAN > pol_threshold, 'R', 'M'))]
}

if (inv_num==2){
  # Load state mapping
  hierarchy <- get_location_metadata(location_set_id = 128, release_id = 9)
  states_dt <- merge(hierarchy[level==3, .(parent_id, location_id, location_name)],
                     hierarchy[level==2, .(location_id, state = location_name, state_abbrev = gsub('US-','',local_id))],
                    by.x='parent_id', by.y='location_id')
}
  
# Helper: add per-location training window dates to a context subset (modifies in place).
# If fixed_train_wks, all contexts (first and second impositions) use exactly max_train_wks of
# training data; otherwise second impositions use all weeks after the washout period.
# The window checked for covariate inclusion is the shortest training set used in the pipeline.
add_train_window <- function(dt, mandate_num) {
  if (mandate_num == 'first' || fixed_train_wks) {
    dt[, start_date := onset_date - max_train_wks * 7L]
    dt[, end_date   := start_date + min_train_wks * 7L - 1L]
  } else {
    dt[, max_train_length := int_wks - padding]
    dt[, min_train_length := max_train_length - min_train_flex]
    dt[, start_date       := onset_date - max_train_length * 7L]
    dt[, end_date         := start_date + min_train_length * 7L - 1L]
  }
  dt
}


### (2) CREATE CONTEXT GROUPS ###

drop_log     <- list()
all_contexts <- data.table()
event_list   <- c('first_restaurant', 'second_restaurant', 'first_bar', 'second_bar')

for (event in event_list) {
  
  # Load the event data
  mandate_num  <- ifelse(substr(event, 1, 5) == 'first', 'first', 'second')
  cols_to_keep <- c('location_id', 'onset_date')
  if (mandate_num == 'second') cols_to_keep <- c(cols_to_keep, 'prev_lift')
  event_dt <- fread(paste0(input_root, event, '_close.csv'))[, .SD, .SDcols = cols_to_keep]
  
  ### ALTER MANDATE IMPOSITION ###
  if (mandate_shift_wks != 0){
    event_dt[, onset_date := onset_date + mandate_shift_wks*7]
  }

  # Second impositions must occur at least min_interval_wks weeks after lifting of the previous mandate.
  # If fixed_train_wks, this is max_train_wks + padding, so the full training window falls after the
  # washout period.
  if (mandate_num == 'second') {
    event_dt[, int_wks := as.numeric(floor((onset_date - prev_lift) / 7))]
    dropped <- event_dt[int_wks < min_interval_wks, location_id]
    if (length(dropped) > 0) {
      drop_log[[paste0(event, '__short_interval')]] <- data.table(
        location_id = dropped, event = event, reason = 'short_interval'
      )
    }
    event_dt <- event_dt[int_wks >= min_interval_wks]
  }
  
  # Load mobility data
  if (data_source == 'safegraph') {
    cat_name <- ifelse(grepl('restaurant', event), 'Restaurants', 'Drinking')
    outcome_dt <- fread(paste0(input_root,'/processed_safegraph_data.csv'))[top_category %like% cat_name, .(location_id, date, v = visit_count)]
    outcome_dt <- outcome_dt[! is.na(v)]
    setorder(outcome_dt, location_id, date)
  } else if (data_source == 'google') {
    outcome_dt <- fread(paste0(input_root,'/google_mobility.csv'))[, .(location_id, date, v = retail_and_recreation_percent_change_from_baseline)]
    setorder(outcome_dt, location_id, date)
  }
    
  # Check for locations missing from the mobility file
  no_mob <- setdiff(event_dt$location_id, outcome_dt$location_id)
  if (length(no_mob) > 0) {
    drop_log[[paste0(event, '__no_mob')]] <- data.table(
      location_id = no_mob, event = event, reason = 'no_mobility_data'
    )
  }
  event_dt <- event_dt[! location_id %in% no_mob]
  outcome_dt <- outcome_dt[location_id %in% event_dt$location_id]
  
  # Check for missing data in the baseline period
  if(data_source=='safegraph'){
    baseline_dt <- outcome_dt[date >= '2020-01-03' & date <= '2020-02-06']
    complete_baseline <- baseline_dt[!is.na(v), .N, by = location_id][N == 35, location_id]
    incomplete_baseline <- setdiff(unique(event_dt$location_id), complete_baseline)
    if (length(incomplete_baseline) > 0) {
      drop_log[[paste0(event, '__incomplete_baseline')]] <- data.table(
        location_id = incomplete_baseline, event = event, reason = 'incomplete_baseline'
      )
    }
    event_dt <- event_dt[! location_id %in% incomplete_baseline]
    outcome_dt <- outcome_dt[location_id %in% event_dt$location_id]
  }
  
  # Check for missing data in the analysis period
  outcome_dt <- merge(outcome_dt, event_dt, by='location_id')
  if (mandate_num=='first' || fixed_train_wks){
    # max_train_wks prior to onset and 1 week post
    outcome_dt <- outcome_dt[date >= (onset_date - (max_train_wks * 7L)) &
                               date < (onset_date + 7L)]
    outcome_dt[, time_id := as.numeric(floor((date - onset_date) / 7)), by = location_id]
    
    # Check if any locations having missing weeks (this also catches onset dates beyond the end of the data)
    missing_weeks <- outcome_dt[, length(unique(time_id)), by=location_id][V1 < (max_train_wks+1)]
    # Locations with no rows at all in the window
    no_window_data <- setdiff(event_dt$location_id, outcome_dt$location_id)
    # Check if any locations have missing days (each time_id should have 7 rows associated with it)
    missing_days <- outcome_dt[, .N, by=c('location_id', 'time_id')][N!=7]
    # Combine
    missing_mob <- unique(c(missing_weeks$location_id, no_window_data, missing_days$location_id))
  } else{
    # All weeks between the end of the washout period and onset, and 1 week post
    outcome_dt[, start_date := {
      base_date <- prev_lift + padding * 7L
      onset_dow  <- wday(onset_date)
      base_dow   <- wday(base_date)
      days_to_add <- (onset_dow - base_dow) %% 7
      base_date + days_to_add
    }]
    outcome_dt <- outcome_dt[date >= start_date & date < (onset_date + 7L)]
    outcome_dt[, time_id := as.numeric(floor((date - onset_date) / 7)), by = location_id]
    
    # Check if the onset date extends beyond the available data
    onset_after_data_ends <- outcome_dt[, max(time_id), by=location_id][V1<0]
    # Check if any locations have missing days (each time_id should have 7 rows associated with it)
    missing_days <- outcome_dt[, .N, by=c('location_id', 'time_id')][N!=7]
    # Combine
    missing_mob <- unique(c(onset_after_data_ends$location_id, missing_days$location_id))
  }
  if (length(missing_mob) > 0) {
    drop_log[[paste0(event, '__missing_mob')]] <- data.table(
      location_id = missing_mob, event = event, reason = 'missing_mobility'
    )
  }
  event_dt <- event_dt[! location_id %in% missing_mob]

  
  
  if(inv_num==1){
    # Add population category; log locations absent from pop_dt
    missing_pop <- setdiff(event_dt$location_id, pop_dt$location_id)
    if (length(missing_pop) > 0) {
      drop_log[[paste0(event, '__missing_pop')]] <- data.table(
        location_id = missing_pop, event = event, reason = 'missing_population'
      )
    }
    event_dt <- merge(event_dt, pop_dt[, .(location_id, pop_cat)], by = 'location_id')
  
    # Add political affiliation category; log locations absent from elect_wide
    missing_pol <- setdiff(event_dt$location_id, elect_wide$location_id)
    if (length(missing_pol) > 0) {
      drop_log[[paste0(event, '__missing_pol')]] <- data.table(
        location_id = missing_pol, event = event, reason = 'missing_election_data'
      )
    }
    event_dt <- merge(event_dt, elect_wide[, .(location_id, pol_cat)], by = 'location_id')
    # Define column names to keep
    cols_out <- c('location_id', 'onset_date', 'pop_cat', 'pol_cat')
  }
  
  if(inv_num==2){
    missing_state <- setdiff(event_dt$location_id, states_dt$location_id)
    if (length(missing_state) > 0) {
      drop_log[[paste0(event, '__missing_state')]] <- data.table(
        location_id = missing_state, event = event, reason = 'missing_state'
      )
    }
    event_dt <- merge(event_dt, states_dt[, .(location_id, state, state_abbrev)], by = 'location_id')
    # Define column names to keep
    cols_out <- c('location_id', 'onset_date', 'state', 'state_abbrev')
  }

  # Collect relevant columns and append to all_contexts
  if (mandate_num == 'second') cols_out <- c(cols_out, 'prev_lift', 'int_wks')
  context_map        <- event_dt[, .SD, .SDcols = cols_out]
  context_map[, event := event]
  all_contexts       <- rbind(all_contexts, context_map, fill = TRUE)
}

# Drop locations with missing case or death data from all_contexts before assigning context IDs
cases_dt <- fread(paste0(input_root, 'covid_cases_deaths.csv'))

for (event_name in event_list) {
  one_event   <- all_contexts[event == event_name]
  mandate_num <- ifelse(substr(event_name, 1, 5) == 'first', 'first', 'second')
  one_event_w <- add_train_window(copy(one_event), mandate_num)

  # Locations absent from cases_dt entirely
  absent <- setdiff(one_event_w$location_id, cases_dt$location_id)
  if (length(absent) > 0) {
    drop_log[[paste0(event_name, '__missing_cases_deaths')]] <- data.table(
      location_id = absent, event = event_name, reason = 'missing_cases_deaths_data'
    )
    all_contexts <- all_contexts[!(event == event_name & location_id %in% absent)]
    one_event_w  <- one_event_w[!location_id %in% absent]
  }

  # For present locations, check for all-NA within the training window
  present_dt <- merge(cases_dt,
                      one_event_w[, .(location_id, start_date, end_date)],
                      by = 'location_id')
  present_dt <- present_dt[date >= start_date & date <= end_date]

  na_cases  <- present_dt[, all(is.na(daily_cases)),  by = location_id][V1 == TRUE, location_id]
  na_deaths <- present_dt[, all(is.na(daily_deaths)), by = location_id][V1 == TRUE, location_id]
  locs_to_drop <- unique(c(na_cases, na_deaths))

  if (length(na_cases) > 0) {
    drop_log[[paste0(event_name, '__na_cases')]] <- data.table(
      location_id = na_cases, event = event_name, reason = 'missing_cases'
    )
  }
  if (length(na_deaths) > 0) {
    drop_log[[paste0(event_name, '__na_deaths')]] <- data.table(
      location_id = na_deaths, event = event_name, reason = 'missing_deaths'
    )
  }
  if (length(locs_to_drop) > 0) {
    all_contexts <- all_contexts[!(event == event_name & location_id %in% locs_to_drop)]
  }
}

# Ensure proper sorting before assigning context ids
all_contexts[, event      := factor(event,      levels = c('first_restaurant', 'first_bar', 'second_restaurant', 'second_bar'))]
if(inv_num==1){
  all_contexts <- all_contexts[order(event, pop_cat, pol_cat)]
  all_contexts[, context_id := .GRP, by = c('event', 'pop_cat', 'pol_cat')]
  context_dims <- c('pop_cat', 'pol_cat')
}
if(inv_num==2){
  all_contexts <- all_contexts[order(event, state)]
  all_contexts[, context_id := .GRP, by = c('event', 'state_abbrev')]
  context_dims <- c('state_abbrev')
}

# Build context definitions (one row per context)
context_guide <- all_contexts[, .N, by = c('context_id', 'event', context_dims)]
context_guide[, `:=`(
  country      = country,
  ADMN         = ifelse(loc_units == 'states', 1, 2),
  mandate_type = sub(".*_", "", event),
  mandate_num  = sub("_.*", "", event)
)]
context_guide[, outcome := paste0('visits to ', mandate_type, 's')]


### (3) Save to disk ###

# (a) context lookup
cols_to_keep <- c('context_id', 'country', 'ADMN', 'mandate_type', 'mandate_num',
                  'outcome', context_dims, 'N')
context_lookup <- context_guide[, .SD, .SDcols = cols_to_keep]
setorder(context_lookup, context_id)
fwrite(context_lookup, paste0(out_dir, 'context_lookup_', suffix, '.csv'))

# (b) locs by context
loc_map <- all_contexts[, .(context_id, location_id)]
fwrite(loc_map, paste0(out_dir, 'locs_by_context_', suffix, '.csv'))

# (c) drop log
if (length(drop_log) > 0) {
  drop_log_dt <- rbindlist(drop_log)
  fwrite(drop_log_dt, paste0(out_dir, 'dropped_locations_', suffix, '.csv'))
  message(sprintf('%d location-event pair(s) dropped during QC. See dropped_locations_%s.csv.', nrow(drop_log_dt), suffix))
}


### Optional: Subset for testing/development purposes, as desired ####
if(F){
  subset <- context_lookup[mandate_type=='restaurant' & mandate_num=='second']
  loc_subset <- loc_map[context_id %in% subset$context_id]

  # update context ids
  subset[,context_id := context_id - 6]
  loc_subset[,context_id := context_id - 6]

  # save
  fwrite(subset, paste0(out_dir, 'context_lookup_testing.csv'))
  fwrite(loc_subset, paste0(out_dir, 'locs_by_context_testing.csv'))
}
