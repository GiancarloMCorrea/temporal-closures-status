require(dplyr)
require(tidyr)
require(ggplot2)
require(ggh4x)
dir_output = "outputs"
set_theme(theme_bw())
source("2_set_params.R")

# Read scenarios:
scen_df = readRDS(file.path("inputs", "scen_df.rds"))

# -------------------------------------------------------------------------
# Read data:
inputC_df = readRDS(file.path(dir_output, "inputC_merged.RDS"))
predC_df = readRDS(file.path(dir_output, "predC_merged.RDS"))

# -------------------------------------------------------------------------
# Plot check pred vs input catch are equal:
inputC_vec = inputC_df %>% pull(Value)
predC_vec = predC_df %>% pull(Value)
diff_vec = inputC_vec - predC_vec
range(diff_vec)


# -------------------------------------------------------------------------
# Plot redistribution strategies:

# First, plot daily catch (no closure):
this_scen = 1 # select one scenario with no closure to plot
this_fleet = "PS" 
this_mod = "M0.26_h0.7_BAI"

plot_df = predC_df %>% filter(scen == this_scen, 
                              Fleet_Gr == this_fleet, 
                              model == this_mod)
plot_df = plot_df %>% mutate(Time = as.integer((Day + (Quarter - 1) * n_days_qtr)))

# Make plot:
ggplot(data = plot_df, aes(x = Time, y = Value)) +
  geom_col(fill = "skyblue", width = 0.75) +
  xlab("Day of the year") + ylab("Daily catch (tons)") +
  coord_cartesian(expand = c(1, 0, 0, 0))

# Save no closure df:
closure_df = plot_df

# Find scenarios you want to plot:
sub_scen_df = scen_df %>% filter(stock == "BET", 
                                 closed_flt == this_fleet,
                                 closed_qtr == 2,
                                 closed_end_day == 40, 
                                 catch_dist_prop %in% c(0, 0.5, 1) )
these_scen = sub_scen_df$n_scen

# Only select one fleet and model:
plot_df = predC_df %>% filter(scen %in% these_scen, 
                              Fleet_Gr == this_fleet, 
                              model == this_mod)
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
plot_df = plot_df %>% left_join(scen_df %>% rename(scen = n_scen), by = "scen")

# Make plot:
ggplot(data = plot_df, aes(x = Time, y = value)) +
  annotate(
    "rect",
    xmin = 91, xmax = 131,
    ymin = 0, ymax = 100,
    fill = "grey70", alpha = 0.3
  ) +
  geom_col(aes(fill = name), width = 0.75) +
  xlab("Day of the year") + ylab("Daily catch (tons)") +
  coord_cartesian(expand = c(1, 0, 0, 0), ylim = c(0, 70)) +
  theme(legend.position = "none",
        strip.background = element_blank()) +
  facet_grid(catch_dist_prop ~ catch_dist_type)


# -------------------------------------------------------------------------
# Plot SSB final day

# Read output
SSB_df = readRDS(file.path(dir_output, "SSB_merged.RDS"))

# Find scenario:
sub_scen_df = scen_df %>% filter(closed_qtr == 2,
                                 catch_dist_type == "year")
these_scen = sub_scen_df$n_scen

# SSB Filter by scenario and last projection day:
sub_df = SSB_df %>% filter(scen %in% these_scen,
                           Year == n_yrs, Quarter == n_qtrs, Day == n_days_qtr) 
# Day of year:
# sub_df = sub_df %>% mutate(Time = as.integer(
#   (Year - 1) * n_days_yr + (Quarter - 1) * n_days_qtr + Day ))
# Add scenario information:
plot_df = sub_df %>% left_join(scen_df %>% rename(scen = n_scen), by = "scen")

p1 = ggplot(plot_df,
       aes(x = closed_flt,
           y = Value,
           colour = factor(closed_end_day),
           fill = factor(closed_end_day))) +
  geom_point(
    position = position_jitterdodge(
      jitter.width = 0.15,
      dodge.width = 0.75
    ),
    alpha = 0.7,
    size = 1.5
  ) +
  geom_boxplot(
    aes(group = interaction(closed_flt, closed_end_day)),
    position = position_dodge(width = 0.75),
    fill = NA,
    colour = "black",
    linewidth = 0.5,
    outlier.shape = NA
  ) +
  ylab("SSB at final day of projection") +
  guides(color = guide_legend(title = "Number of closed days"),
         fill = guide_legend(title = "Number of closed days")) +
  theme(
    legend.position = "bottom",
    strip.background = element_blank()
  ) +
  facet_grid2(stock ~ catch_dist_prop, scales = "free_y")
ggsave(filename = file.path("figures", "SSB_example.png"), plot = p1, 
       width = 170, height = 170, units = "mm", dpi = 300)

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