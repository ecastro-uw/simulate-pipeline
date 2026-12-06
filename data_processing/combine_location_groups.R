# Combine context/location lookup files across the 5 mandate-shift weeks (two weeks pre through
# two weeks post). Only keep the contexts/locations present across all 5 files.
#
# Workflow:
#   1. Run define_location_groups.R once per shift week (restrict_to_intersect = FALSE).
#   2. Run this script. It writes:
#        - locs_by_context_inv2_intersect_v3.csv  : intersect locations (shared by all shift weeks)
#        - context_defs_inv2_intersect_v3.csv     : intersect context definitions (no model columns)
#   3. Run define_location_groups.R once per shift week again (restrict_to_intersect = TRUE). This
#      re-evaluates the covariate inclusion criteria on the intersect counties and writes one
#      context_lookup_inv2_intersect[_SHIFT]_v3.csv per shift week. Candidate models may therefore
#      differ across shift weeks, while the locations and context ids are the same.
#
# NOTE: Step 3 is no longer needed by the pipeline. Candidate model inclusion is now decided within
#   the pipeline for each context and forecast target week (pipeline/select_models.R), so every shift
#   week runs from context_defs_inv2_intersect_v3.csv + locs_by_context_inv2_intersect_v3.csv, with
#   onset_shift_wks set in the config. The context_lookup_inv2_intersect[_SHIFT]_v3.csv files are no
#   longer read by pipeline/00_launcher.R.

library(data.table)

# Root directory
root <- '/ihme/homes/ems2285/repos/simulate-pipeline/config_files/'

# File tag for each shift week ('' = unshifted)
shifts <- c(base  = '',
            pre2  = '_TWO_WEEKS_PRE',
            pre1  = '_ONE_WEEK_PRE',
            post1 = '_ONE_WEEK_POST',
            post2 = '_TWO_WEEKS_POST')
key_cols <- c('mandate_type', 'mandate_num', 'state_abbrev')

# Load location lists by context and add the context definitions
locs_list <- lapply(names(shifts), function(s) {
  locs <- fread(paste0(root, 'locs_by_context_inv2', shifts[s], '_v3.csv'))
  defs <- fread(paste0(root, 'context_lookup_inv2', shifts[s], '_v3.csv'))[, .(context_id, mandate_type, mandate_num, state_abbrev)]
  locs <- merge(locs, defs, by = 'context_id')
  # rename ids to differentiate (keep the unshifted id as 'context_id')
  if (s != 'base') setnames(locs, 'context_id', paste0('context_id_', s))
  locs
})

# combine, keeping only contexts & locations found in all 5 files
locs_intersect <- Reduce(function(a, b) merge(a, b, by = c(key_cols, 'location_id')), locs_list)

# remove any contexts with just one county
contexts_to_drop <- locs_intersect[, .N, by=context_id][N==1]$context_id
locs_intersect <- locs_intersect[! context_id %in% contexts_to_drop]

# assign new context ids
context_lookup_new <- unique(locs_intersect[, .(mandate_type, mandate_num, state_abbrev, old_context_id = context_id)])
context_lookup_new <- context_lookup_new[order(old_context_id)]
context_lookup_new[, context_id := .I]
context_lookup_new <- context_lookup_new[, .(context_id, mandate_type, mandate_num, state_abbrev)]

# create new loc lookup file (shared by all shift weeks)
loc_lookup_new <- merge(context_lookup_new, locs_intersect[, .(mandate_type, mandate_num, state_abbrev, location_id)],
                        by=key_cols)
loc_lookup_new <- loc_lookup_new[order(context_id)][, .(context_id, location_id)]
fwrite(loc_lookup_new, paste0(root, 'locs_by_context_inv2_intersect_v3.csv'))

# Finalize the context definitions. Candidate models are resolved per shift week by
# define_location_groups.R (restrict_to_intersect = TRUE).
context_lookup_new[, `:=` (country='USA',
                           ADMN=2,
                           outcome=ifelse(mandate_type=='restaurant', 'visits to restaurants', 'visits to bars'))]
context_lookup_new <- merge(context_lookup_new,
                            loc_lookup_new[, .N, by=context_id],
                            by='context_id')
context_lookup_new <- context_lookup_new[order(context_id),
                                         .(context_id, country, ADMN, mandate_type, mandate_num,
                                           outcome, state_abbrev, N)]

fwrite(context_lookup_new, paste0(root, 'context_defs_inv2_intersect_v3.csv'))
