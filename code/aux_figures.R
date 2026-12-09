rm(list = ls())

require(dplyr)
require(tidyr)
require(ggplot2)
require(ggh4x)
require(r4ss)
require(gridExtra)
require(purrr)
dir_output = "outputs"
set_theme(theme_bw())
source("2_set_params.R")
source("code/read_catch_data.R")
source("code/aux_functions.R")

# Read scenarios:
scen_df = readRDS(file.path("inputs", "scen_df.rds"))

# Read scenarios passed:
pass_df = readRDS(file.path("outputs", "pass_merged.rds"))
pass_df = left_join(pass_df,
                    scen_df %>% filter(scen %in% pass_df$scen) %>% select(scen, stock))
pass_df = format_modname(pass_df)

# Read data:
F_df = readRDS(file.path(dir_output, "F_merged.RDS"))

# SSB data:
SSB_df = readRDS(file.path(dir_output, "SSB_merged.RDS")) %>% left_join(scen_df, by = "scen")
SSB_filt = SSB_df %>% filter(closed_flt == "None") %>% mutate(Time = lst_c_yr + Year + (1 + (Quarter - 1) * n_days_qtr)/n_days_yr)
SSB_filt = format_modname(SSB_filt)

# SS SSB values:
SSB_SS = readRDS(file.path("SS_proj", "status-quo", "SS_bio_proj.rds")) 
SSB_SS = SSB_SS %>% filter(Yr %in% 1991:lst_c_yr)
SSB_SS = SSB_SS %>% select(Yr, SpawnBio, model, stock) %>% na.omit

# SS Forecast catch:
ForeCatch_SS = bind_rows(readRDS(file.path("SS_proj", "status-quo", "SS_catch_proj.rds")),
                         readRDS(file.path("SS_proj", "tac", "SS_catch_proj.rds")))
ForeCatch_SS = ForeCatch_SS %>% 
  mutate(Seas = as.integer(Seas), Fleet = as.integer(Fleet)) %>% 
  filter(Yr > lst_c_yr) # Remove years <= lst_c_yr
# Add Year column from 1 to n_projection_years:
ForeCatch_SS = ForeCatch_SS %>% mutate(minYr = min(Yr, na.rm = TRUE)) %>% ungroup() %>%
  mutate(Year = Yr - minYr + 1)


# -------------------------------------------------------------------------
# SSB SS trajectories:

# Polygon for projection area:
polydf = data.frame(
  stock = c("BET", "SKJ", "YFT"),
  xmin = c(2023.5, 2020.5, 2022.5)
)
# Median:
median_dat = SSB_SS %>% group_by(Yr, stock) %>% summarise(SpawnBio = median(SpawnBio), .groups = "drop")

p1 = ggplot(data = SSB_SS, aes(x = Yr, y = SpawnBio*1e-03, group = model)) +
  geom_rect(
    data = polydf,
    aes(
      xmin = xmin,
      xmax = lst_c_yr + 1,
      ymin = -Inf,
      ymax = Inf
    ),
    inherit.aes = FALSE,
    fill = "grey80",
    alpha = 0.4
  ) +
  geom_line(color = "grey", alpha = 0.7) +
  geom_line(data = median_dat, aes(x = Yr, y = SpawnBio*1e-03), 
            color = "black", inherit.aes = FALSE) +
  coord_cartesian(ylim = c(0, NA), xlim = c(1991, lst_c_yr), expand = c(1, 0, 0, 0)) +
  ylab("Spawning biomass (x1000 tonnes)") +
  theme(strip.background = element_blank()) +
  facet_wrap(~ stock, scales = "free_y")
ggsave(filename = file.path("figures", paste0("SSB_SS3_traj.", fig_file)), 
       plot = p1, width = width_mm, height = 75, units = "mm", dpi = res)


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
  group_by(stock, Seas, ann_catch, Fleet_Gr) %>%
  summarise(Catch = sum(Catch), .groups = "drop")
Proj_Catch = Proj_Catch %>% mutate(Seas = factor(Seas), Fleet_Gr = factor(Fleet_Gr))
# Rename fleets:
Proj_Catch = Proj_Catch |> mutate(Fleet_Gr = if_else(Fleet_Gr == "PSLS", "dFAD", Fleet_Gr))
Proj_Catch = Proj_Catch |> mutate(Fleet_Gr = if_else(Fleet_Gr == "PSFS", "FSC", Fleet_Gr))
# Format ann catch
Proj_Catch = Proj_Catch |> mutate(ann_catch = factor(ann_catch, levels = c("status-quo", "tac"), labels = c("Status-quo", "TAC")))

p1 = ggplot(data = Proj_Catch) +
  geom_bar(aes(x = Seas, y = Catch*1e-03, fill = Fleet_Gr), position = "stack", stat = "identity") +
  scale_fill_brewer(palette = "Set2") +
  theme_bw() +
  labs(x = "Season", y = "Catch (x1000 tonnes)", fill = "Fleet group:") +
  theme(legend.position = "bottom",
        strip.background = element_blank()) +
  facet_grid(stock ~ ann_catch , scales = "free_y")
ggsave(filename = file.path("figures", paste0("catch_seas_fleet.", fig_file)), plot = p1, 
       width = width_mm, height = 180, units = "mm", dpi = res)

# -------------------------------------------------------------------------
# Plot trajectories per config in SSB from DM:
# Only models that passed check

SSB_passed = SSB_filt %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))
# Format ann catch
SSB_passed = SSB_passed |> mutate(ann_catch = factor(ann_catch, levels = c("status-quo", "tac"), labels = c("Status-quo", "TAC")))
median_dat = SSB_passed %>% group_by(Time, stock, ann_catch) %>% summarise(Value = median(Value), .groups = "drop")

p1 = ggplot(data = SSB_passed, aes(x = Time, y = Value*1e-03, group = model)) +
  geom_line(color = "grey", alpha = 0.7) +
  geom_line(data = median_dat, aes(x = Time, y = Value*1e-03), 
            color = "black", inherit.aes = FALSE) +
  scale_x_continuous(breaks = seq(from = lst_c_yr + 1, by = 4, length.out = 3)) +
  coord_cartesian(ylim = c(0, NA)) +
  ylab("Spawning biomass (x1000 tonnes)") +
  theme(strip.background = element_blank()) +
  facet_grid(stock ~ ann_catch, scales = "free_y")
ggsave(filename = file.path("figures", paste0("SSB_open_traj.", fig_file)), plot = p1, 
       width = width_mm, height = 180, units = "mm", dpi = res)

# -------------------------------------------------------------------------
# Plot F redistribution strategies:

# First, plot daily F (no closure):
this_scen = 2 # select one scenario (YFT) with no closure to plot
this_fleet = 4 # PSLS is 4 for all stocks
this_fleet_gr = "PSLS"

filt_df = F_df %>% filter(scen == this_scen) # filter scenario
filt_df = left_join(filt_df, scen_df, by = "scen")
plot_df = filt_df %>% filter(model == unique(filt_df$model)[1],
                             Year == 1,
                             Fleet == this_fleet)
plot_df = plot_df %>% mutate(Time = as.integer((Day + (Quarter - 1) * n_days_qtr))) %>%
  arrange(Time)

# Make plot:
p1 = ggplot(data = plot_df, aes(x = Time, y = Value)) +
  geom_line() +
  xlab("Day of the year") + ylab("Daily fishing mortality") +
  coord_cartesian(expand = c(1, 0, 0, 0), ylim = c(0, 1.3e-03)) +
  ggtitle("No closure") +
  theme(plot.title = element_text(hjust = 0.5, size = 11))

# Save no closure df:
closure_df = plot_df
closure_df = closure_df %>% mutate(scenario = "No closure")

# Find aggregated F:
n_closed_days = 60
agg_F = sum(closure_df$Value[1:n_closed_days])
F_open = agg_F/(n_days_qtr - n_closed_days + (n_qtrs - 1) * n_days_qtr )

# Make redistribution scenarios df:
redist_df = closure_df
redist_df$Value[1:n_closed_days] = 0
# 0%:
redist_0 = redist_df
redist_p = 0
redist_0$Value[(n_closed_days+1):(n_qtrs*n_days_qtr)] = redist_0$Value[(n_closed_days+1):(n_qtrs*n_days_qtr)] + F_open*redist_p
redist_0 = redist_0 %>% mutate(scenario = "0%")
# 50%:
redist_50 = redist_df
redist_p = 0.5
redist_50$Value[(n_closed_days+1):(n_qtrs*n_days_qtr)] = redist_50$Value[(n_closed_days+1):(n_qtrs*n_days_qtr)] + F_open*redist_p
redist_50 = redist_50 %>% mutate(scenario = "50%")
# 100%:
redist_100 = redist_df
redist_p = 1
redist_100$Value[(n_closed_days+1):(n_qtrs*n_days_qtr)] = redist_100$Value[(n_closed_days+1):(n_qtrs*n_days_qtr)] + F_open*redist_p
redist_100 = redist_100 %>% mutate(scenario = "100%")

# Plot all scenarios:
merged_df = rbind(redist_0, redist_50, redist_100)
merged_df = merged_df %>% mutate(scenario = factor(scenario, levels = c("0%", "50%", "100%")))

# Make plot:
p2 = ggplot(data = merged_df, aes(x = Time, y = Value, linetype = scenario)) +
  geom_line() +
  annotate(
    "rect",
    xmin = 1, xmax = n_closed_days,
    ymin = 0, ymax = 1,
    fill = "grey70", alpha = 0.3
  ) +
  coord_cartesian(expand = c(1, 0, 0, 0), ylim = c(0, 1.3e-03)) +
  labs(x = "Day of the year", y = "Daily fishing mortality", linetype = "Redistribution:") +
  ggtitle("Closures") +
  theme(strip.background = element_blank(),
        plot.title = element_text(hjust = 0.5, size = 11),
        legend.position = c(0.7, 0.25)) 

# Merge plots:
p3 = gridExtra::grid.arrange(p1, p2, ncol = 2)
ggsave(filename = file.path("figures", paste0("ex_F_redist.", fig_file)), plot = p3, 
       width = width_mm, height = 80, units = "mm", dpi = res)

# -------------------------------------------------------------------------
# Make Gantt diagram projections

diag_df = data.frame(Stock = c(rep("BET", times = 3), rep("SKJ", times = 3), rep("YFT", times = 3)),
                     Type = rep(c("End of assessment period", "Projections in SS3 (observed catch)",
                                  "Projections in DM (catch- or F-based) and SS3 (catch-based)"), times = 3),
                     start  = as.Date(c(
                       "2019-01-01", "2024-01-01", "2026-01-01",
                       "2019-01-01", "2021-01-01", "2026-01-01",
                       "2019-01-01", "2023-01-01", "2026-01-01"
                     )),
                     end = as.Date(c(
                       "2023-12-31", "2025-12-31", "2035-12-31",
                       "2020-12-31", "2025-12-31", "2035-12-31",
                       "2022-12-31", "2025-12-31", "2035-12-31"
                     )))

diag_df$Stock = factor(diag_df$Stock, levels = c("YFT", "SKJ", "BET"))
diag_df$Type = factor(diag_df$Type, levels = unique(diag_df$Type))

p1 = ggplot(diag_df) +
  geom_segment(
    aes(x = start, xend = end, y = Stock, yend = Stock, colour = Type
    ), linewidth = 10
  ) +
  scale_x_date(date_breaks = "1 year",
               date_labels = "%Y") +
  scale_color_brewer(palette = "Dark2") +
  labs(x = NULL, y = NULL, colour = "Period:") +
  coord_cartesian(expand = c(1, 0, 1, 0)) +
  theme_bw() +
  theme(legend.position = "bottom",
        panel.grid.minor.x = element_blank()) +
  guides(colour = guide_legend(nrow = 3, override.aes = list(linewidth = 5))) 
ggsave(filename = file.path("figures", paste0("ex_proj_diag.", fig_file)), plot = p1, 
       width = width_mm, height = 120, units = "mm", dpi = res)
