require(dplyr)
require(tidyr)
require(ggplot2)
require(ggh4x)
require(gridExtra)
dir_output = "outputs"
set_theme(theme_bw())
source("2_set_params.R")
source("code/aux_functions.R")

# Read scenarios:
scen_df = readRDS(file.path("inputs", "scen_df.rds"))

# Read data:
inputC_df = readRDS(file.path(dir_output, "inputC_merged.RDS"))

# -------------------------------------------------------------------------
# Plot catch redistribution strategies:

# First, plot daily catch (no closure):
this_scen = 3 # select one scenario (YFT) with no closure to plot
this_fleet = "PSLS" 

filt_df = inputC_df %>% filter(scen == this_scen) # filter scenario
filt_df = left_join(filt_df, scen_df, by = "scen")
plot_df = filt_df %>% filter(model == unique(filt_df$model)[1],
                             Fleet_Gr == this_fleet)
plot_df = plot_df %>% mutate(Time = as.integer((Day + (Quarter - 1) * n_days_qtr)))

# Make plot:
p1 = ggplot(data = plot_df, aes(x = Time, y = Value)) +
  geom_col(fill = "aquamarine3", width = 0.7) +
  xlab("Day of the year") + ylab("Daily catch (tonnes)") +
  coord_cartesian(expand = c(1, 0, 0, 0), ylim = c(0, 160)) +
  ggtitle("No closure") +
  theme(plot.title = element_text(hjust = 0.5, size = 11))
ggsave(filename = file.path("figures", "ex_noclosure.png"), plot = p1, 
       width = 120, height = 80, units = "mm", dpi = 300)

# Save no closure df:
closure_df = plot_df

# Find scenarios you want to plot:
n_close_days = 60 # make sure it is in scenarios
sub_scen_df = scen_df %>% filter(stock == unique(filt_df$stock), 
                                 closed_flt == this_fleet,
                                 closed_qtr == 1,
                                 closed_end_day == n_close_days, 
                                 catch_dist_prop %in% c(0, 0.5, 1) )
these_scen = sub_scen_df$scen

# Only select one fleet and model:
plot_df = inputC_df %>% filter(scen %in% these_scen, 
                               model == unique(filt_df$model)[1],
                               Fleet_Gr == this_fleet)
plot_df = plot_df %>% mutate(Time = as.integer((Day + (Quarter - 1) * n_days_qtr)))
# Left join with no closure data frame:
plot_df = left_join(plot_df, closure_df %>% select(Time, Value) %>% rename(ValueNoC = Value), by = "Time")
# Calculate added daily catch:
plot_df = plot_df %>% mutate(AddValue = if_else(Value > 0, Value - ValueNoC, Value))
# Mutate closure days for plotting:
plot_df = plot_df %>% mutate(ValueNoC = if_else(Value == 0, 0, ValueNoC))
# Format for plotting:
plot_df = plot_df %>% pivot_longer(cols = c("ValueNoC", "AddValue"))
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")

# Make plot for catch_dist_prop == 0:
p2 = ggplot(data = plot_df %>% filter(is.na(catch_dist_type)), 
            aes(x = Time, y = value)) +
  annotate(
    "rect",
    xmin = 1, xmax = n_close_days,
    ymin = 0, ymax = 300,
    fill = "grey70", alpha = 0.3
  ) +
  geom_col(aes(fill = name), width = 0.5) +
  scale_fill_manual(values = c("coral3", "aquamarine3")) +
  xlab("Day of the year") + ylab("Daily catch (tonnes)") +
  coord_cartesian(expand = c(1, 0, 0, 0), ylim = c(0, 160)) +
  ggtitle("0%") +
  theme(legend.position = "none",
        strip.background = element_blank(),
        plot.title = element_text(hjust = 0.5, size = 11)) 

# Make plot for catch_dist_prop != 0:
plot_df_2 = plot_df %>% filter_out(is.na(catch_dist_type))
plot_df_2 = format_df(plot_df_2)
p3 = ggplot(data = plot_df_2, aes(x = Time, y = value)) +
  annotate(
    "rect",
    xmin = 1, xmax = n_close_days,
    ymin = 0, ymax = 300,
    fill = "grey70", alpha = 0.3
  ) +
  geom_col(aes(fill = name), width = 0.5) +
  scale_fill_manual(values = c("coral3", "aquamarine3")) +
  xlab("Day of the year") + ylab("Daily catch (tonnes)") +
  coord_cartesian(expand = c(1, 0, 0, 0), ylim = c(0, 160)) +
  theme(legend.position = "none",
        strip.background = element_blank(),
        strip.text.x = element_text(size = 11)) +
  facet_wrap(~ catch_dist_prop, ncol = 1)

# Merge plots:
p4 = gridExtra::grid.arrange(p1, p2, p3, layout_matrix = matrix(c(1,2,3,3), ncol = 2))
ggsave(filename = file.path("figures", "ex_catch_redist.png"), plot = p4, 
       width = 170, height = 160, units = "mm", dpi = 300)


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
plot_df3 = plot_df3 %>% mutate(closed_flt = if_else(closed_flt == "All", "Closure (60 days, 100% reallocation)", "No closure"))

p1 = ggplot(data = plot_df3, aes(x = Time, y = Value*1e-03)) +
  annotate(
    "rect",
    xmin = 1, xmax = 60,
    ymin = -Inf, ymax = Inf,
    fill = "grey70", alpha = 0.3
  ) +
  geom_line(aes(color = factor(closed_flt))) +
  annotate(
    "segment",
    x = 60, y = 1423,
    xend = 60, yend = 1442,
    colour = "black",
    linewidth = 0.5,
    arrow = arrow(
      length = unit(0.2, "cm"),
      ends = "both",
      type = "closed"
    )
  ) +
  annotate("text", label = "Biomass gain \ndue to closure", x = 65, y = 1432, hjust = 0) +
  guides(color = guide_legend(title = NULL)) +
  xlab("Day of the year") + ylab("SSB (x1000 tonnes)") +
  coord_cartesian(expand = c(1, 0, 1, 0)) +
  theme(legend.position = "bottom",
        strip.background = element_blank()) 
ggsave(filename = file.path("figures", "ex_totB_closure.png"), plot = p1, 
       width = 120, height = 100, units = "mm", dpi = 300)
