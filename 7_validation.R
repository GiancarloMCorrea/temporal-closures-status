# After running projections with no closures in SS, let's compare the SSB and R trends
# between the daily model and SS

require(dplyr)
require(ggplot2)
source("2_set_params.R")
source("code/read_catch_data.R")
source("code/aux_functions.R")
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
SSB_SS = SSB_SS %>% mutate(Time = lst_c_yr + Year + (1 + (Seas - 1) * n_days_qtr)/n_days_yr)

# Format model config names:
SSB_SS = format_modname(SSB_SS)

# -------------------------------------------------------------------------
# Read daily model outputs:
SSB_df = readRDS(file.path(dir_output, "SSB_merged.RDS")) %>% left_join(scen_df, by = "scen")
R_df = readRDS(file.path(dir_output, "R_merged.RDS")) %>% left_join(scen_df, by = "scen")

# Filter only no closure scenarios:
SSB_filt = SSB_df %>% filter(closed_flt == "None") %>% mutate(Time = lst_c_yr + Year + (1 + (Quarter - 1) * n_days_qtr)/n_days_yr)
R_filt = R_df %>% filter(closed_flt == "None") %>% mutate(Time = lst_c_yr + Year + (1 + (Quarter - 1) * n_days_qtr)/n_days_yr)

# Format model config names:
SSB_filt = format_modname(SSB_filt)
R_filt = format_modname(R_filt)

# Plot: 
this_stock = "BET"
# SSB by stock:
p1 = ggplot(data = SSB_filt %>% filter(stock == this_stock), aes(x = Time, y = Value*1e-03)) +
  geom_line() +
  geom_point(shape = 0, size = 0.5) +
  geom_point(data = SSB_SS %>% filter(stock == this_stock), 
             aes(x = Time, y = SpawnBio*1e-03), color = "red", size = 1.5, shape = 1) +
  scale_x_continuous(breaks = seq(from = lst_c_yr + 1, by = 4, length.out = 3)) +
  coord_cartesian(ylim = c(0, NA)) +
  ylab("Spawning biomass (x1000 tonnes)") +
  theme(strip.background = element_blank()) +
  facet_wrap(~ model)
ggsave(filename = file.path("figures", paste0("validation_SSB_", this_stock, ".png")), plot = p1, 
       width = 180, height = 150, units = "mm", dpi = 300)
# R by stock:
p2 = ggplot(data = R_filt %>% filter(stock == this_stock), aes(x = Time, y = Value*1e-03)) +
  geom_line() +
  geom_point(shape = 0, size = 0.5) +
  geom_point(data = SSB_SS %>% filter(stock == this_stock), 
             aes(x = Time, y = Recruit_0*1e-03), color = "red", size = 1.5, shape = 1) +
  ylab("Recruitment (million fish)") +
  scale_x_continuous(breaks = seq(from = lst_c_yr + 1, by = 4, length.out = 3)) +
  coord_cartesian(ylim = c(0, NA)) +
  theme(strip.background = element_blank()) +
  facet_wrap(~ model)
ggsave(filename = file.path("figures", paste0("validation_R_", this_stock, ".png")), plot = p2, 
       width = 180, height = 150, units = "mm", dpi = 300)


# -------------------------------------------------------------------------
# Plot trajectories per config in SSB from DM:
median_dat = SSB_filt %>% group_by(Time, stock) %>% summarise(Value = median(Value), .groups = "drop")
p1 = ggplot(data = SSB_filt, aes(x = Time, y = Value*1e-03, group = model)) +
  geom_line(color = "grey", alpha = 0.7) +
  geom_line(data = median_dat, aes(x = Time, y = Value*1e-03), 
            color = "black", inherit.aes = FALSE) +
  scale_x_continuous(breaks = seq(from = lst_c_yr + 1, by = 4, length.out = 3)) +
  coord_cartesian(ylim = c(0, NA)) +
  ylab("Spawning biomass (x1000 tonnes)") +
  theme(strip.background = element_blank()) +
  facet_wrap(~ stock, scales = "free_y")
ggsave(filename = file.path("figures", "validation_SSB_traj.png"), plot = p1, 
       width = 180, height = 75, units = "mm", dpi = 300)


# -------------------------------------------------------------------------
# Make sure projected catch-per-fleet in DM is identical to SS input catch:

# SS Forecast catch:
ForeCatch_SS = readRDS(file.path("SS_proj", "SS_catch_proj.rds")) %>% 
  mutate(Seas = as.integer(Seas), Fleet = as.integer(Fleet)) %>% 
  filter(Yr > lst_c_yr) # Remove years <= 2024
# Add Year column from 1 to n_projection_years:
ForeCatch_SS = ForeCatch_SS %>% mutate(minYr = min(Yr, na.rm = TRUE)) %>% ungroup() %>%
  mutate(Year = Yr - minYr + 1)

# Daily model forecast:
predC = readRDS(file.path(dir_output, "predC_merged.rds")) 
# Filter no closure, do it this way otherwise object size would be too big:
predC_filt = predC %>% filter(scen %in% 1:3) 
# Add scenario information:
predC_filt = predC_filt %>% left_join(scen_df, by = "scen") 
# Check aggregated annual catch:
predC_filt %>% group_by(Year, stock, model) %>%
  summarise(Value = sum(Value), .groups = "drop") %>%
  group_by(stock) %>%
  summarise(Mean = mean(Value), Min = min(Value), Max = max(Value), .groups = "drop")
# Make sure all are No Closure scenarios:
unique(predC_filt$closed_flt)
# Group by stock, model, year and season:
predC_Gr = predC_filt %>% group_by(stock, model, Year, Quarter, Fleet_Gr) %>% summarise(Catch = sum(Value), .groups = "drop")
# Find mean over model config to remove that axis. if anything wrong, it will pop up in the plot
predC_Gr_2 = predC_Gr %>% group_by(stock, Year, Quarter, Fleet_Gr) %>% summarise(Catch = mean(Catch), .groups = "drop")
# Add Time column:
predC_Gr_2 = predC_Gr_2 %>% mutate(Time = lst_c_yr + Year + (1 + (Quarter - 1) * n_days_qtr)/n_days_yr)

# Plot 
this_stock = "SKJ"
# Format Forcast SS
ForeCatch_Gr = ForeCatch_SS %>% filter(stock == this_stock)
ForeCatch_Gr$Fleet_Gr = fleet_cat[[this_stock]][ ForeCatch_Gr$Fleet ]
ForeCatch_Gr = ForeCatch_Gr %>% group_by(Year, Seas, Fleet_Gr) %>% summarise(Catch = sum(Catch), .groups = "drop")
ForeCatch_Gr = ForeCatch_Gr %>% mutate(Time = lst_c_yr + Year + (1 + (Seas - 1) * n_days_qtr)/n_days_yr)

p3 = ggplot(data = predC_Gr_2 %>% filter(stock == this_stock, Fleet_Gr != "PS"), 
            aes(x = Time, y = Catch*1e-03)) +
  geom_line() +
  geom_point(shape = 0, size = 0.5) +
  geom_point(data = ForeCatch_Gr %>% filter(Fleet_Gr != "PS"), 
             aes(x = Time, y = Catch*1e-03), color = "red", size = 1.5, shape = 1) +
  ylab("Catch (x1000 tonnes)") +
  scale_x_continuous(breaks = seq(from = lst_c_yr + 1, by = 4, length.out = 3)) +
  coord_cartesian(ylim = c(0, NA)) + 
  theme(strip.background = element_blank()) +
  facet_wrap(~ Fleet_Gr, scales = "free_y")
ggsave(filename = file.path("figures", paste0("validation_Catch_", this_stock, ".png")), plot = p3, 
       width = 180, height = 130, units = "mm", dpi = 300)


# -------------------------------------------------------------------------
# Plot catch proportions by fleet and season used in projection:
Master_Fleet = imap_dfr(
                  fleet_cat,
                  ~ tibble(
                    stock = .y,
                    Fleet_Gr = .x,
                    Fleet = seq_along(.x)
                  )
                )
# Add Fleet group to catch data:
ForeCatch_SS = left_join(ForeCatch_SS, Master_Fleet, by = c("stock", "Fleet"))
# Remove PS fleet since no important:
ForeCatch_SS = ForeCatch_SS %>% filter(Fleet_Gr != "PS")
# Aggregate:
Proj_Catch = ForeCatch_SS %>% filter(Year == 1) %>% # only first year is needed
  group_by(stock, Seas, Fleet_Gr) %>%
  summarise(Catch = sum(Catch), .groups = "drop")
Proj_Catch = Proj_Catch %>% mutate(Seas = factor(Seas), Fleet_Gr = factor(Fleet_Gr))

p1 = ggplot(data = Proj_Catch) +
  geom_bar(aes(x = Seas, y = Catch*1e-03, fill = Fleet_Gr), position = "stack", stat = "identity") +
  scale_fill_brewer(palette = "Set2") +
  theme_bw() +
  labs(x = "Season", y = "Catch (x1000 tonnes)", fill = "Fleet group:") +
  theme(legend.position = "bottom",
        strip.background = element_blank()) +
  facet_wrap(~ stock, scales = "free_y")
ggsave(filename = file.path("figures", "catch_seas_fleet.png"), plot = p1, 
       width = 180, height = 100, units = "mm", dpi = 300)