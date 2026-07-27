rm(list = ls())
require(dplyr)

# Create folder to save inputs:
dir.create("inputs", showWarnings = FALSE)

# Define stock and annual catch vectors:
stock_vec = c("BET", "SKJ", "YFT")
ann_catch_vec = c("tac") # 'status-quo', 'msy', 'tac', 'tac-over'

# TODO: incorporate two more types of scenarios:
# 1) reducing N_init by 50%
# 2) compare reducing catch (but no closure) proportional to a closure

# -------------------------------------------------------------------------
# First, define no closure scenarios:
closed_flt_vec = "None"
scen_df1 = expand.grid(stock = stock_vec, ann_catch = ann_catch_vec, closed_flt = closed_flt_vec,
                       stringsAsFactors = FALSE)

# -------------------------------------------------------------------------
# Second, define closure scenarios:
closed_flt_vec = c("All", "PSLS", "BB", "LL") # fleet closed
closed_qtr_vec = 1:4 # quarter closed
closed_str_day_vec = 1 # start day closure
closed_end_day_vec = c(35, 60, 85) # end day closure
catch_dist_prop_vec = c(0, 0.5, 1) # proportion of 'closed' catch redistributed among open days
catch_dist_type_vec = c("year") # type of redistribution of 'closed' catch: quarter or year
scen_df2 = expand.grid(stock = stock_vec, ann_catch = ann_catch_vec, closed_flt = closed_flt_vec,
                       closed_qtr = closed_qtr_vec, closed_str_day = closed_str_day_vec,
                       closed_end_day = closed_end_day_vec, catch_dist_prop = catch_dist_prop_vec,
                       catch_dist_type = catch_dist_type_vec,
                       stringsAsFactors = FALSE)
# Remove OTH scenarios for SKJ, since that fleet is absent:
# scen_df2 = scen_df2 %>% filter_out(stock == "SKJ" & closed_flt == "OTH")
# Remove dist_type when dist_prop is 0:
scen_df2 = scen_df2 %>% mutate(catch_dist_type = if_else(catch_dist_prop > 0, catch_dist_type, NA))
scen_df2 = scen_df2[!duplicated(scen_df2), ]

# -------------------------------------------------------------------------
# Merge 
scen_df = bind_rows(scen_df1, scen_df2)
# Add scenario number:
scen_df = scen_df %>% mutate(scen = 1:n())
# Save
saveRDS(scen_df, file = file.path("inputs", "scen_df.rds"))
