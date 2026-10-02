rm(list = ls())

require(dplyr)
require(tidyr)
require(ggplot2)
require(ggh4x)
require(r4ss)
require(gridExtra)
dir_output = "outputs"
set_theme(theme_bw())
source("2_set_params.R")
source("code/aux_functions.R")

# Read scenarios:
scen_df = readRDS(file.path("inputs", "scen_df.rds"))

# Read data:
F_df = readRDS(file.path(dir_output, "F_merged.RDS"))

# -------------------------------------------------------------------------
# Plot F redistribution strategies:

# First, plot daily F (no closure):
this_scen = 3 # select one scenario (YFT) with no closure to plot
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
ggsave(filename = file.path("figures", "ex_noclosure.png"), plot = p1, 
       width = 120, height = 80, units = "mm", dpi = 300)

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
ggsave(filename = file.path("figures", "ex_F_redist.png"), plot = p3, 
       width = 170, height = 80, units = "mm", dpi = 300)


# -------------------------------------------------------------------------
# TotB trajectories in one year:

# Read output
TotB_df = readRDS(file.path(dir_output, "TotB_merged.RDS"))

# SSB:
# Year 1 and Time variable:
filt_df = TotB_df %>% filter(Year == 1) %>% 
  mutate(Time = as.integer((Day + (Quarter - 1) * n_days_qtr)))
# Add scenario information:
filt_df = filt_df %>% left_join(scen_df, by = "scen")
# Select only one stock and model:
plot_df = filt_df %>% filter(stock == "YFT", model == "22_ref_case_midM_h08")

# Filtering No Closure:
plot_df1 = plot_df %>% filter(closed_flt %in% c("None"))
plot_df2 = plot_df %>% filter(closed_flt %in% c("All"),
                              closed_end_day %in% c(60),
                              catch_dist_prop %in% c(1),
                              catch_dist_type %in% c(NA, "year"),
                              closed_qtr %in% c(1))
# Merge:
plot_df3 = rbind(plot_df1, plot_df2)
plot_df3 = plot_df3 %>% mutate(closed_flt = if_else(closed_flt == "All", "All fleets closed (60 days, 100% reallocation)", "No closure"))

p1 = ggplot(data = plot_df3, aes(x = Time, y = Value*1e-03)) +
  annotate(
    "rect",
    xmin = 1, xmax = 60,
    ymin = -Inf, ymax = Inf,
    fill = "grey70", alpha = 0.3
  ) +
  geom_line(aes(color = factor(closed_flt))) +
  scale_color_brewer(palette = "Set1") +
  annotate(
    "segment",
    x = 60, y = 1423,
    xend = 60, yend = 1442,
    colour = "black",
    linewidth = 0.5,
    arrow = arrow(
      length = unit(0.2, "cm"),
      type = "closed"
    )
  ) +
  annotate("text", label = "Biomass gain \ndue to closure", x = 65, y = 1432, hjust = 0) +
  annotate("text", label = "Closed \nperiod", x = 30, y = 1400, size = 3) +
  guides(color = guide_legend(title = NULL)) +
  xlab("Day of the year") + ylab("Total biomass (x1000 tonnes)") +
  coord_cartesian(expand = c(1, 0, 1, 0)) +
  theme(legend.position = "bottom",
        strip.background = element_blank()) 
ggsave(filename = file.path("figures", "ex_totB_closure.png"), plot = p1, 
       width = 120, height = 100, units = "mm", dpi = 300)


# -------------------------------------------------------------------------
# Make Gantt diagram projections

diag_df = data.frame(Stock = c(rep("BET", times = 3), rep("SKJ", times = 3), rep("YFT", times = 3)),
                     Type = rep(c("End of assessment", "Projections in SS3 (observed annual catches)",
                                  "Projections in DM (catch- or F-based)"), times = 3),
                     start  = as.Date(c(
                       "2018-01-01", "2024-01-01", "2025-01-01",
                       "2018-01-01", "2021-01-01", "2025-01-01",
                       "2018-01-01", "2023-01-01", "2025-01-01"
                     )),
                     end = as.Date(c(
                       "2023-12-31", "2024-12-31", "2034-12-31",
                       "2020-12-31", "2024-12-31", "2034-12-31",
                       "2022-12-31", "2024-12-31", "2034-12-31"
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
ggsave(filename = file.path("figures", "ex_proj_diag.png"), plot = p1, 
       width = 170, height = 120, units = "mm", dpi = 300)

# -------------------------------------------------------------------------
# Make BET fleet tables:

mydat = SS_readdat(file = "SS_proj/BET/M0.26_h0.7_BAI/data.ss", verbose = FALSE)
mytab = data.frame(Fleet = mydat$fleetinfo %>% filter(type == 1) %>% pull(fleetname),
                   Fleet_Group = fleet_cat[["BET"]] )
mytab = mytab %>% mutate(Description = c("Purse-seine fishery from 1964 to 1985",
                                         "Purse-seine fishery from 1986 to 1990",
                                         "Purse-seine fishery targeting free-schools from 1991",
                                         "Purse-seine fishery operating on FADs from 1991",
                                         "Ghana purse-seine or baitboat fisheries operating on FADs",
                                         "Baitboat fishery South Dakar",
                                         "Baitboat fishery North Dakar from 1962 to 1980",
                                         "Baitboat fishery North Dakar from 1981",
                                         "Baitboat fishery North Azores",
                                         "Japan longline fishery North",
                                         "Japan longline fishery Tropical",
                                         "Japan longline fishery South",
                                         "Chinese Taipei longline fishery North",
                                         "Chinese Taipei longline fishery Tropical",
                                         "Chinese Taipei longline fishery South",
                                         "RR West Atlantic USA, Canada, UK Sta Helena",
                                         "Purse-seine fishery West Atlantic (USA, Venezuela)",
                                         "Other longline fishery North",
                                         "Other longline fishery Tropical",
                                         "Other longline fishery South",
                                         "Brazil handline fishery",
                                         "Other fisheries"),
                         .after = "Fleet")
colnames(mytab) = c("SS3 Fleet", "Description", "Fleet Group")
tab_txt = knitr::kable(mytab,
                       align = c("c", "c", "c"),)
writeLines(tab_txt, "tables/fleet_table_bet.txt")

# -------------------------------------------------------------------------
# Make SKJ fleet tables:

mydat = SS_readdat(file = "SS_proj/SKJ/noBuoy_25thGrowth_h0.7/data.ss_new", verbose = FALSE)
mytab = data.frame(Fleet = mydat$fleetinfo %>% filter(type == 1) %>% pull(fleetname),
                   Fleet_Group = fleet_cat[["SKJ"]] )
mytab = mytab %>% mutate(Description = c("Purse-seine fishery from 1964 to 1985",
                                         "Purse-seine fishery from 1986 to 1990",
                                         "Purse-seine fishery targeting free-schools from 1991",
                                         "Purse-seine fishery operating on FADs from 1991",
                                         "Ghana purse-seine or baitboat fisheries operating on FADs",
                                         "Baitboat fishery South Dakar",
                                         "Baitboat fishery North Dakar from 1962 to 1980",
                                         "Baitboat fishery North Dakar from 1981",
                                         "Baitboat fishery North Azores",
                                         "Longline fishery"),
                         .after = "Fleet")
colnames(mytab) = c("SS3 Fleet", "Description", "Fleet Group")
tab_txt = knitr::kable(mytab,
                       align = c("c", "c", "c"),)
writeLines(tab_txt, "tables/fleet_table_skj.txt")

# -------------------------------------------------------------------------
# Make YFT fleet tables:

mydat = SS_readdat(file = "SS_proj/YFT/22_ref_case_highM_h07/_data_YFT_2024.dat", verbose = FALSE)
mytab = data.frame(Fleet = mydat$fleetinfo %>% filter(type == 1) %>% pull(fleetname),
                   Fleet_Group = fleet_cat[["YFT"]] )
mytab = mytab %>% mutate(Description = c("Purse-seine fishery from 1964 to 1985",
                                         "Purse-seine fishery from 1986 to 1990",
                                         "Purse-seine fishery targeting free-schools from 1991",
                                         "Purse-seine fishery operating on FADs from 1991",
                                         "Ghana purse-seine or baitboat fisheries operating on FADs",
                                         "Baitboat fishery South Dakar",
                                         "Baitboat fishery North Dakar from 1962 to 1980",
                                         "Baitboat fishery North Dakar from 1981",
                                         "Baitboat fishery North Azores",
                                         "Japan longline fishery North",
                                         "Japan longline fishery Tropical",
                                         "Japan longline fishery South",
                                         "Other longline fishery North",
                                         "Other longline fishery Tropical",
                                         "Other longline fishery South",
                                         "Brazil handline fishery",
                                         "RR West Atlantic USA, Canada, UK Sta Helena",
                                         "Purse-seine fishery West Atlantic (USA, Venezuela)",
                                         "Other fisheries"),
                         .after = "Fleet")
colnames(mytab) = c("SS3 Fleet", "Description", "Fleet Group")
tab_txt = knitr::kable(mytab,
                       align = c("c", "c", "c"),)
writeLines(tab_txt, "tables/fleet_table_yft.txt")
