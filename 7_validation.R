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
SSB_SS = rbind(
  readRDS(file.path(dir_output, "SS_BET_bio_proj.rds")) %>% mutate(stock = "BET"),
  readRDS(file.path(dir_output, "SS_SKJ_bio_proj.rds")) %>% mutate(stock = "SKJ"),
  readRDS(file.path(dir_output, "SS_YFT_bio_proj.rds")) %>% mutate(stock = "YFT")
)

# Subset only model configs run:
SSB_SS = SSB_SS %>% filter(model %in% mod_config)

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
  geom_line() +
  geom_point(data = SSB_SS, aes(x = Time, y = Recruit_0), color = "red") +
  facet_wrap(~ stock, scales = "free_y")


