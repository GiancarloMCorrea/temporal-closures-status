require(dplyr)
require(ggplot2)
dir_output = "outputs"
set_theme(theme_bw())
source("2_set_params.R")

# Read scenarios:
scen_df = readRDS(file.path("inputs", "scen_df.rds"))

# -------------------------------------------------------------------------
# Read data:
inputC_df = readRDS(file.path(dir_output, "inputC_merged.RDS"))
inputC_df = inputC_df %>% mutate(Quarter = as.integer(gsub(pattern = "Q", replacement = "", x = Quarter)),
                                 Day = as.integer(gsub(pattern = "D", replacement = "", x = Day)) )
predC_df = readRDS(file.path(dir_output, "predC_merged.RDS"))
predC_df = predC_df %>% mutate(Quarter = as.integer(gsub(pattern = "Q", replacement = "", x = Quarter)),
                               Day = as.integer(gsub(pattern = "D", replacement = "", x = Day)) )

# -------------------------------------------------------------------------
# Plot check pred vs input catch are equal:
inputC_vec = inputC_df %>% pull(Value)
predC_vec = predC_df %>% pull(Value)
diff_vec = inputC_vec - predC_vec
range(diff_vec)


# -------------------------------------------------------------------------
# Plot redistribution strategies:

# Find scenarios you want to plot:
sub_scen_df = scen_df %>% filter(stock == "BET", 
                                 closed_flt == "all",
                                 closed_qtr == 1,
                                 closed_end_day == 40, 
                                 catch_dist_prop %in% c(0, 0.5, 1) )
these_scen = sub_scen_df$n_sim

# Only select one fleet and model:
plot_df = predC_df %>% filter(Fleet == "4_PS_FAD_9123", model == "M0.26_h0.7_BAI")
# First, subset no closure scenario:
noC_df = plot_df %>% filter(scen %in% 1)
# Subset closure scenarios:
plot_df = plot_df %>% filter(scen %in% these_scen)
# Left join with no closure data frame:
left_join(plot_df, noC_df)


# -------------------------------------------------------------------------
# Read output
SSB_df = readRDS(file.path(dir_output, "SSB_merged.RDS"))
SSB_df = SSB_df %>% mutate(Year = as.integer(gsub(pattern = "Y", replacement = "", x = Year)),
                           Quarter = as.integer(gsub(pattern = "Q", replacement = "", x = Quarter)),
                           Day = as.integer(gsub(pattern = "D", replacement = "", x = Day)))

R_df = readRDS(file.path(dir_output, "R_merged.RDS"))
R_df = R_df %>% mutate(Year = as.integer(gsub(pattern = "Y", replacement = "", x = Year)),
                       Quarter = as.integer(gsub(pattern = "Q", replacement = "", x = Quarter)) )

F_df = readRDS(file.path(dir_output, "F_merged.RDS"))
F_df = F_df %>% mutate(Year = as.integer(gsub(pattern = "Y", replacement = "", x = Year)),
                       Quarter = as.integer(gsub(pattern = "Q", replacement = "", x = Quarter)),
                       Day = as.integer(gsub(pattern = "D", replacement = "", x = Day)) )

inputC_df = readRDS(file.path(dir_output, "inputC_merged.RDS"))
inputC_df = inputC_df %>% mutate(Quarter = as.integer(gsub(pattern = "Q", replacement = "", x = Quarter)),
                                 Day = as.integer(gsub(pattern = "D", replacement = "", x = Day)) )

# -------------------------------------------------------------------------
# Find scenario:
scen_df %>% filter(stock == "BET", closed_end_day == 60, catch_dist_prop %in% c(0, 1),
                   catch_dist_type == "year")
sel_scen = c(1, 820)

# SSB Filter by scenario:
sub_df = SSB_df %>% filter(scen %in% sel_scen) # 100% catch redist
sub_df = sub_df %>% mutate(Time = Year + (Day + (Quarter - 1) * n_days_qtr) / n_days_yr)

ggplot(data = sub_df %>% filter(Year == 1, Quarter == 1), 
       aes(x = Day, y = Value, color = factor(scen))) +
  geom_line() +
  facet_wrap(~ model, scales = "free_y")

ggplot(data = sub_df, 
       aes(x = Time, y = Value, color = factor(scen))) +
  geom_line() +
  facet_wrap(~ model, scales = "free_y")

# R Filter by scenario:
sub_df = R_df %>% filter(scen %in% sel_scen) # 100% catch redist
sub_df = sub_df %>% mutate(Time = Year + (1 + (Quarter - 1) * n_days_qtr) / n_days_yr)

ggplot(data = sub_df, 
       aes(x = Time, y = Value, color = factor(scen))) +
  geom_line() +
  facet_wrap(~ model, scales = "free_y")

# F by scenario:
sub_df = F_df %>% filter(scen %in% sel_scen) # 100% catch redist
sub_df = sub_df %>% mutate(Time = Year + (Day + (Quarter - 1) * n_days_qtr) / n_days_yr)

ggplot(data = sub_df, 
       aes(x = Time, y = Value, color = factor(scen))) +
  geom_line() +
  facet_wrap(~ model, scales = "free_y")

# inputC by scenario:
sub_df = inputC_df %>% filter(scen %in% sel_scen) # 100% catch redist
sub_df = sub_df %>% mutate(Time = (Day + (Quarter - 1) * n_days_qtr) / n_days_yr)

ggplot(data = sub_df %>% filter(Fleet == "3_PS_FSC_9123"), 
       aes(x = Time, y = Value, color = factor(scen))) +
  geom_line() +
  facet_wrap(~ model, scales = "free_y")



# Remove objects to save storage
rm(SSB_df)