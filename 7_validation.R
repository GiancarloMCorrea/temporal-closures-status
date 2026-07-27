# After running projections with no closures in SS, let's compare the SSB and R trends
# between the daily model and SS

require(dplyr)
require(ggplot2)
source("2_set_params.R")
set_theme(theme_bw())
# Where outputs are saved:
dir_output = "outputs"

# Read scenarios:
scen_df = readRDS(file.path("inputs", "scen_df.rds"))

# -------------------------------------------------------------------------
# Read SS outputs:
SSB_SS = readRDS(file.path("SS_proj", "SS_bio_proj.rds")) 

# Subset only model configs run:
if(!is.null(mod_config)) SSB_SS = SSB_SS %>% filter(model %in% mod_config)

# Remove years <= 2024:
SSB_SS = SSB_SS %>% filter(Yr > lst_c_yr)

# Add Year column from 1 to n_projection_years:
SSB_SS = SSB_SS %>% group_by(stock) %>% mutate(minYr = min(Yr, na.rm = TRUE)) %>% ungroup() %>%
  mutate(Year = Yr - minYr + 1)

# Add Time column:
SSB_SS = SSB_SS %>% mutate(Time = Year + (1 + (Seas - 1) * n_days_qtr)/n_days_yr)

# -------------------------------------------------------------------------
# Read daily model outputs:
SSB_df = readRDS(file.path(dir_output, "SSB_merged.RDS")) %>% left_join(scen_df, by = "scen")
R_df = readRDS(file.path(dir_output, "R_merged.RDS")) %>% left_join(scen_df, by = "scen")

# Filter only no closure scenarios:
SSB_filt = SSB_df %>% filter(closed_flt == "None") %>% mutate(Time = Year + (Day + (Quarter - 1) * n_days_qtr)/n_days_yr)
R_filt = R_df %>% filter(closed_flt == "None") %>% mutate(Time = Year + (1 + (Quarter - 1) * n_days_qtr)/n_days_yr)

# Plot SSB:
ggplot(data = SSB_filt, aes(x = Time, y = Value)) +
  geom_line() +
  geom_point(data = SSB_SS, aes(x = Time, y = SpawnBio), color = "red") +
  facet_wrap(~ stock, scales = "free_y")

# Plot R:
ggplot(data = R_filt, aes(x = Time, y = Value)) +
  geom_point() +
  geom_point(data = SSB_SS, aes(x = Time, y = Recruit_0), color = "red") +
  facet_wrap(~ stock, scales = "free_y")


# -------------------------------------------------------------------------
# Make sure projected catch is the same:
this_stock = "BET"

# SS Forecast catch:
ForeCatch_SS = readRDS(file.path("SS_proj", "SS_catch_proj.rds")) %>% filter(stock == this_stock) %>%
  mutate(Seas = as.integer(Seas), Fleet = as.integer(Fleet))

# Remove years <= 2024:
ForeCatch_SS = ForeCatch_SS %>% filter(Yr > lst_c_yr)

# Add Year column from 1 to n_projection_years:
ForeCatch_SS = ForeCatch_SS %>% mutate(minYr = min(Yr, na.rm = TRUE)) %>% ungroup() %>%
  mutate(Year = Yr - minYr + 1)
# Add fleet group:
ForeCatch_SS$Fleet_Gr = fleet_cat[[this_stock]][ ForeCatch_SS$Fleet ]
# Group by fleet group:
ForeCatch_Gr = ForeCatch_SS %>% group_by(Year, Seas, Fleet_Gr) %>% summarise(Catch = sum(Catch), .groups = "drop")
# Add Time column:
ForeCatch_Gr = ForeCatch_Gr %>% mutate(Time = Year + (1 + (Seas - 1) * n_days_qtr)/n_days_yr)

# Daily model forecast:
predC = readRDS(file.path(dir_output, "predC_merged.rds")) %>% left_join(scen_df, by = "scen") %>%
  filter(stock == this_stock, closed_flt == "None") # just select one scenario
# Group by year and season:
predC_Gr = predC %>% group_by(Year, Quarter, Fleet_Gr) %>% summarise(Catch = sum(Value), .groups = "drop")
# Add Time column:
predC_Gr = predC_Gr %>% mutate(Time = Year + (1 + (Quarter - 1) * n_days_qtr)/n_days_yr)

ggplot(data = predC_Gr, aes(x = Time, y = Catch)) +
  geom_line() +
  geom_point(data = ForeCatch_Gr, aes(x = Time, y = Catch), color = "red") +
  facet_wrap(~ Fleet_Gr, scales = "free_y")
