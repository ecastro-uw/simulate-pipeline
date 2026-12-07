# Combine context/location lookup files across the 5 mandate-shift weeks (two weeks pre through
# two weeks post). Only keep the contexts/locations present across all 5 files.
#
# Workflow:
#   1. Run define_location_groups.R once per shift week. This writes context_lookup_inv2_{TAG}.csv
#      and locs_by_context_inv2_{TAG}.csv for TAG in NO_SHIFT, TWO_WEEKS_PRE, ONE_WEEK_PRE,
#      ONE_WEEK_POST, TWO_WEEKS_POST.
#   2. Run this script. It writes:
#        - locs_by_context_inv2_INTERSECT.csv : intersect locations (shared by all shift weeks)
#        - context_lookup_inv2_INTERSECT.csv  : intersect context definitions
#      These have the same structure as the single shift-week files, so the pipeline can be run on
#      either (set lookup_suffix in the config, along with onset_shift_wks).

library(data.table)

# Root directory
root <- '/ihme/homes/ems2285/repos/simulate-pipeline/config_files/'

# File tag for each shift week
shifts <- c(base  = 'NO_SHIFT',
            pre2  = 'TWO_WEEKS_PRE',
            pre1  = 'ONE_WEEK_PRE',
            post1 = 'ONE_WEEK_POST',
            post2 = 'TWO_WEEKS_POST')
key_cols <- c('mandate_type', 'mandate_num', 'state_abbrev')

# Load location lists by context and add the context definitions
locs_list <- lapply(names(shifts), function(s) {
  locs <- fread(paste0(root, 'locs_by_context_inv2_', shifts[s], '.csv'))
  defs <- fread(paste0(root, 'context_lookup_inv2_', shifts[s], '.csv'))[, .(context_id, mandate_type, mandate_num, state_abbrev)]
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
fwrite(loc_lookup_new, paste0(root, 'locs_by_context_inv2_INTERSECT.csv'))

# Finalize the context definitions (same columns as the single shift-week lookups)
context_lookup_new[, `:=` (country='USA',
                           ADMN=2,
                           outcome=ifelse(mandate_type=='restaurant', 'visits to restaurants', 'visits to bars'))]
context_lookup_new <- merge(context_lookup_new,
                            loc_lookup_new[, .N, by=context_id],
                            by='context_id')
context_lookup_new <- context_lookup_new[order(context_id),
                                         .(context_id, country, ADMN, mandate_type, mandate_num,
                                           outcome, state_abbrev, N)]

fwrite(context_lookup_new, paste0(root, 'context_lookup_inv2_INTERSECT.csv'))
