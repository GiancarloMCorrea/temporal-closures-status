require(dplyr)
require(tidyr)
require(ggplot2)
require(ggh4x)
require(gridExtra)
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
# Check pred vs input catch are equal:
inputC_vec = inputC_df %>% pull(Value)
predC_vec = predC_df %>% filter(Year == n_yrs) %>% pull(Value)
diff_vec = inputC_vec - predC_vec
range(diff_vec)


# -------------------------------------------------------------------------
# Plot redistribution strategies:

# First, plot daily catch (no closure):
this_scen = 1 # select one scenario with no closure to plot
this_fleet = "PSLS" 

plot_df = predC_df %>% filter(scen == this_scen, 
                              Year == n_yrs,
                              Fleet_Gr == this_fleet)
plot_df = plot_df %>% mutate(Time = as.integer((Day + (Quarter - 1) * n_days_qtr)))

# Make plot:
p1 = ggplot(data = plot_df, aes(x = Time, y = Value)) +
  geom_col(fill = "skyblue", width = 0.7) +
  xlab("Day of the year") + ylab("Daily catch (tons)") +
  coord_cartesian(expand = c(1, 0, 0, 0))
ggsave(filename = file.path("figures", "inputC_noclosure_ex.png"), plot = p1, 
       width = 120, height = 80, units = "mm", dpi = 300)

# Save no closure df:
closure_df = plot_df

# Find scenarios you want to plot:
sub_scen_df = scen_df %>% filter(stock == "BET", 
                                 closed_flt == this_fleet,
                                 closed_qtr == 1,
                                 closed_end_day == 45, 
                                 catch_dist_prop %in% c(0, 0.5, 1) )
these_scen = sub_scen_df$scen

# Only select one fleet and model:
plot_df = predC_df %>% filter(scen %in% these_scen, 
                              Year == n_yrs,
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
p1 = ggplot(data = plot_df %>% filter(is.na(catch_dist_type)), 
            aes(x = Time, y = value)) +
  annotate(
    "rect",
    xmin = 1, xmax = 45,
    ymin = 0, ymax = 100,
    fill = "grey70", alpha = 0.3
  ) +
  geom_col(aes(fill = name), width = 0.5) +
  xlab("Day of the year") + ylab("Daily catch (tons)") +
  coord_cartesian(expand = c(1, 0, 0, 0), ylim = c(0, 70)) +
  theme(legend.position = "none",
        strip.background = element_blank()) 

# Make plot for catch_dist_prop != 0:
p2 = ggplot(data = plot_df %>% filter_out(is.na(catch_dist_type)), aes(x = Time, y = value)) +
  annotate(
    "rect",
    xmin = 1, xmax = 45,
    ymin = 0, ymax = 100,
    fill = "grey70", alpha = 0.3
  ) +
  geom_col(aes(fill = name), width = 0.5) +
  xlab("Day of the year") + ylab("Daily catch (tons)") +
  coord_cartesian(expand = c(1, 0, 0, 0), ylim = c(0, 70)) +
  theme(legend.position = "none",
        strip.background = element_blank()) +
  facet_grid(catch_dist_prop ~ catch_dist_type)

# Merge plots:
p3 = gridExtra::grid.arrange(p1, p2, layout_matrix = matrix(c(1,1,2,2,2,2), ncol = 2, byrow = TRUE))
ggsave(filename = file.path("figures", "inputC_closure_ex.png"), plot = p3, 
       width = 170, height = 200, units = "mm", dpi = 300)


# -------------------------------------------------------------------------
# SSB and R trajectories in one year:

# Read output
SSB_df = readRDS(file.path(dir_output, "SSB_merged.RDS"))
R_df = readRDS(file.path(dir_output, "R_merged.RDS"))

# SSB:
# Year 1 and Time variable:
plot_df = SSB_df %>% filter(Year == 1) %>% 
  mutate(Time = as.integer((Day + (Quarter - 1) * n_days_qtr)))
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")

# Filtering No Closure:
plot_df1 = plot_df %>% filter(closed_flt %in% c("None"))
plot_df2 = plot_df %>% filter(closed_flt %in% c("All"),
                             closed_end_day %in% c(45),
                             catch_dist_prop %in% c(1),
                             catch_dist_type %in% c(NA, "year"),
                             closed_qtr %in% c(1))
# Merge:
plot_df3 = rbind(plot_df1, plot_df2)

p1 = ggplot(data = plot_df3, aes(x = Time, y = Value*1e-03)) +
  annotate(
    "rect",
    xmin = 1, xmax = 45,
    ymin = -Inf, ymax = Inf,
    fill = "grey70", alpha = 0.3
  ) +
  geom_line(aes(color = factor(closed_flt))) +
  xlab("Day of the year") + ylab("SSB (x1000 tons)") +
  coord_cartesian(expand = c(1, 0, 1, 0)) +
  theme(legend.position = "none",
        strip.background = element_blank()) +
  facet_wrap( ~ stock, scales = "free_y")

# R:
# Year 1 and Time variable:
plot_df = R_df %>% filter(Year == 1) %>% 
  mutate(Time = as.integer(Quarter))
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")

# Filtering No Closure:
plot_df1 = plot_df %>% filter(closed_flt %in% c("None"))
plot_df2 = plot_df %>% filter(closed_flt %in% c("All"),
                              closed_end_day %in% c(45),
                              catch_dist_prop %in% c(1),
                              catch_dist_type %in% c(NA, "year"),
                              closed_qtr %in% c(1))
# Merge:
plot_df3 = rbind(plot_df1, plot_df2)

p2 = ggplot(data = plot_df3, aes(x = factor(Time), y = Value*1e-03)) +
  geom_col(aes(fill = factor(closed_flt)), position = position_dodge(0.5), width = 0.5) +
  xlab("Quarter") + ylab("Recruitment (million fish)") +
  coord_cartesian(expand = c(1, 1, 0, 1)) +
  guides(fill = guide_legend(title = "Closed fleet:")) +
  theme(legend.position = "bottom",
        strip.background = element_blank()) +
  facet_wrap( ~ stock, scales = "free_y")

# Merge plots:
p3 = gridExtra::grid.arrange(p1, p2, ncol = 1)
ggsave(filename = file.path("figures", "SSB_R_traj1_ex.png"), plot = p3, 
       width = 170, height = 170, units = "mm", dpi = 300)

# -------------------------------------------------------------------------
# Plot SSB final projection day

# Read output
SSB_df = readRDS(file.path(dir_output, "SSB_merged.RDS"))

# Filter only last projection day:
plot_df = SSB_df %>% filter(Year == n_yrs, 
                             Quarter == n_qtrs, 
                             Day == n_days_qtr)
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")

# First, create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None")
# Second, create data frame for some kind of closure:
plot_df2 = plot_df %>% filter(closed_flt != "None")

# Attach no closure values to closure data.frame:
plot_df3 = left_join(plot_df2, plot_df1 %>% select(model, stock, ann_catch, Value) %>% rename(Value_open = Value),
                     by = c("model", "stock", "ann_catch"))
# Calculate % increase due to closure with respect to no closure scenario:
plot_df3 = plot_df3 %>% mutate(perc_diff = ((Value - Value_open)/Value_open)*100)
# Replace Inf or NaN with NA (this should not happen)
plot_df3 = plot_df3 %>% mutate(perc_diff = if_else(is.nan(perc_diff)|is.infinite(perc_diff), NA, perc_diff))
# Summarise over model configs:
plot_df4 = plot_df3 %>% group_by(stock, ann_catch, closed_flt, closed_qtr, closed_end_day,
                                 catch_dist_prop, catch_dist_type) %>% 
  summarise(perc_diff = median(perc_diff), .groups = "drop")

# Plot:

# Format df:
plot_df4 = format_df(plot_df4)
# Plot type tile
plot_df4 = plot_df4 %>%
  mutate(x_var = interaction(closed_flt, sep = " | "),
         y_var = interaction(closed_end_day, catch_dist_prop, sep = " | "))

# Make plot:
p1 = ggplot(data = plot_df4, aes(x = x_var, y = y_var, fill = perc_diff)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.1f", perc_diff)),
            size = 3,
            colour = "white") +
  scale_fill_viridis_c(name = "% SSB difference") +
  xlab("Closed fleet") + ylab("Number of closed days | % catch redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "SSB_endyr_perc.png"), plot = p1, 
       width = 170, height = 170, units = "mm", dpi = 300)


# -------------------------------------------------------------------------
# Plot SSB average

# Read output
SSB_df = readRDS(file.path(dir_output, "SSB_merged.RDS"))

# Find mean:
plot_df = SSB_df %>% group_by(scen, model) %>% 
  summarise(Value = mean(Value), .groups = "drop")
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")

# First, create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None")
# Second, create data frame for some kind of closure:
plot_df2 = plot_df %>% filter(closed_flt != "None")

# Attach no closure values to closure data.frame:
plot_df3 = left_join(plot_df2, plot_df1 %>% select(model, stock, ann_catch, Value) %>% rename(Value_open = Value),
                     by = c("model", "stock", "ann_catch"))

# Calculate % increase due to closure with respect to no closure scenario:
plot_df3 = plot_df3 %>% mutate(perc_diff = ((Value - Value_open)/Value_open)*100)
# Replace Inf or NaN with NA (this should not happen)
plot_df3 = plot_df3 %>% mutate(perc_diff = if_else(is.nan(perc_diff)|is.infinite(perc_diff), NA, perc_diff))
# Summarise over model configs:
plot_df4 = plot_df3 %>% group_by(stock, ann_catch, closed_flt, closed_qtr, closed_end_day,
                                 catch_dist_prop, catch_dist_type) %>% 
  summarise(perc_diff = median(perc_diff), .groups = "drop")

# Plot:

# Format df:
plot_df4 = format_df(plot_df4)
# Plot type tile
plot_df4 = plot_df4 %>%
  mutate(x_var = interaction(closed_flt, sep = " | "),
         y_var = interaction(closed_end_day, catch_dist_prop, sep = " | "))

# Make plot:
p2 = ggplot(data = plot_df4, aes(x = x_var, y = y_var, fill = perc_diff)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.1f", perc_diff)),
            size = 3,
            colour = "white") +
  scale_fill_viridis_c(name = "% SSB difference") +
  xlab("Closed fleet") + ylab("Number of closed days | % catch redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "SSB_mean_perc.png"), plot = p2, 
       width = 170, height = 170, units = "mm", dpi = 300)



# -------------------------------------------------------------------------
# Make plot bet:
# s1 = ggplot(data = plot_df4 %>% filter(stock == "BET"), aes(x = x_var, y = y_var, fill = Value)) +
#   geom_tile() +
#   facet_grid2(closed_qtr ~ stock) +
#   scale_fill_viridis_c() +
#   theme_minimal() +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
#         axis.text.y = element_text(size = 9))
# 
# # Make plot skj:
# s2 = ggplot(data = plot_df3 %>% filter(stock == "SKJ"), aes(x = x_var, y = y_var, fill = Value)) +
#   geom_tile() +
#   facet_grid2(closed_qtr ~ stock) +
#   scale_fill_viridis_c() +
#   theme_minimal() +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
#         axis.text.y = element_text(size = 9))
# 
# # Make plot yft:
# s3 = ggplot(data = plot_df3 %>% filter(stock == "YFT"), aes(x = x_var, y = y_var, fill = Value)) +
#   geom_tile() +
#   facet_grid2(closed_qtr ~ stock) +
#   scale_fill_viridis_c() +
#   theme_minimal() +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
#         axis.text.y = element_text(size = 9))
# 
# # Merge:
# s4 = grid.arrange(s1, s2, s3, ncol = 3)
# ggsave(filename = file.path("figures", "SSB_endyr.png"), plot = s4, 
#        width = 170, height = 170, units = "mm", dpi = 300)


# -------------------------------------------------------------------------
# Plot average R 

# Read output
R_df = readRDS(file.path(dir_output, "R_merged.RDS"))

# Calculate mean recruitment:
plot_df = R_df %>% group_by(scen, model) %>% 
  summarise(Value = mean(Value), .groups = "drop")
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")

# First, create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None")

# Second, create data frame for some kind of closure:
plot_df2 = plot_df %>% filter(closed_flt != "None")

# Attach no closure values to closure data.frame:
plot_df3 = left_join(plot_df2, plot_df1 %>% select(model, stock, ann_catch, Value) %>% rename(Value_open = Value),
                     by = c("model", "stock", "ann_catch"))
# Calculate % increase due to closure with respect to no closure scenario:
plot_df3 = plot_df3 %>% mutate(perc_diff = ((Value - Value_open)/Value_open)*100)
# Replace Inf or NaN with NA (this should not happen)
plot_df3 = plot_df3 %>% mutate(perc_diff = if_else(is.nan(perc_diff)|is.infinite(perc_diff), NA, perc_diff))
# Summarise over model configs:
plot_df4 = plot_df3 %>% group_by(stock, ann_catch, closed_flt, closed_qtr, closed_end_day,
                                 catch_dist_prop, catch_dist_type) %>% 
  summarise(perc_diff = median(perc_diff), .groups = "drop")

# Plot:

# Format df:
plot_df4 = format_df(plot_df4)
# Plot type tile
plot_df4 = plot_df4 %>%
  mutate(x_var = interaction(closed_flt, sep = " | "),
         y_var = interaction(closed_end_day, catch_dist_prop, sep = " | "))

# Make plot:
p3 = ggplot(data = plot_df4, aes(x = x_var, y = y_var, fill = perc_diff)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.1f", perc_diff)),
            size = 3,
            colour = "white") +
  scale_fill_viridis_c(name = "% R difference") +
  xlab("Closed fleet") + ylab("Number of closed days | % catch redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "R_mean_perc.png"), plot = p3, 
       width = 170, height = 170, units = "mm", dpi = 300)

# -------------------------------------------------------------------------
# Plot mean FAA

# Read output
FAA_df = readRDS(file.path(dir_output, "FAA_merged.RDS"))

# Sum FAA per year and then average over years:
plot_df = FAA_df %>% group_by(Year, scen, model) %>% 
  summarise(Value = sum(Value), .groups = "drop") %>% # now calculate average F over years
  group_by(scen, model) %>% summarise(Value = mean(Value), .groups = "drop")
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")

# First, create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None")

# Second, create data frame for some kind of closure:
plot_df2 = plot_df %>% filter(closed_flt != "None")

# Attach no closure values to closure data.frame:
plot_df3 = left_join(plot_df2, plot_df1 %>% select(model, stock, ann_catch, Value) %>% rename(Value_open = Value),
                     by = c("model", "stock", "ann_catch"))
# Calculate % increase due to closure with respect to no closure scenario:
plot_df3 = plot_df3 %>% mutate(perc_diff = ((Value - Value_open)/Value_open)*100)
# Replace Inf or NaN with NA (this should not happen)
plot_df3 = plot_df3 %>% mutate(perc_diff = if_else(is.nan(perc_diff)|is.infinite(perc_diff), NA, perc_diff))
# Summarise over model configs:
plot_df4 = plot_df3 %>% group_by(stock, ann_catch, closed_flt, closed_qtr, closed_end_day,
                                 catch_dist_prop, catch_dist_type) %>% 
  summarise(perc_diff = median(perc_diff), .groups = "drop")

# Plot:

# Format df:
plot_df4 = format_df(plot_df4)
# Plot type tile
plot_df4 = plot_df4 %>%
  mutate(x_var = interaction(closed_flt, sep = " | "),
         y_var = interaction(closed_end_day, catch_dist_prop, sep = " | "))

# Make plot:
p4 = ggplot(data = plot_df4, aes(x = x_var, y = y_var, fill = perc_diff)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.1f", perc_diff)),
            size = 3,
            colour = "white") +
  scale_fill_viridis_c(name = "% R difference") +
  xlab("Closed fleet") + ylab("Number of closed days | % catch redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "F_mean_perc.png"), plot = p4, 
       width = 170, height = 170, units = "mm", dpi = 300)



# -------------------------------------------------------------------------
# Plot SSB_MSY and MSY final projection year

# Read output
MSY_df = readRDS(file.path(dir_output, "MSY_merged.RDS"))

# Add scenario information:
plot_df = MSY_df %>% left_join(scen_df, by = "scen")

# First, create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None")

# Second, create data frame for some kind of closure:
plot_df2 = plot_df %>% filter(closed_flt != "None")

# Attach no closure values to closure data.frame:
plot_df3 = left_join(plot_df2, plot_df1 %>% select(model, stock, type, ann_catch, value) %>% rename(Value_open = value),
                     by = c("model", "stock", "type", "ann_catch"))
# Calculate % increase due to closure with respect to no closure scenario:
plot_df3 = plot_df3 %>% mutate(perc_diff = ((value - Value_open)/Value_open)*100)
# Replace Inf or NaN with NA (this should not happen)
plot_df3 = plot_df3 %>% mutate(perc_diff = if_else(is.nan(perc_diff)|is.infinite(perc_diff), NA, perc_diff))

# Summarise over model configs:
plot_df4 = plot_df3 %>% group_by(type, stock, ann_catch, closed_flt, closed_qtr, closed_end_day,
                                 catch_dist_prop, catch_dist_type) %>% 
  summarise(perc_diff = median(perc_diff), .groups = "drop")

# Plot:

# Format df:
plot_df4 = format_df(plot_df4)
# Plot type tile
plot_df4 = plot_df4 %>%
  mutate(x_var = interaction(closed_flt, sep = " | "),
         y_var = interaction(closed_end_day, catch_dist_prop, sep = " | "))

# Make plot:
p5 = ggplot(data = plot_df4 %>% filter(type == "MSY"), aes(x = x_var, y = y_var, fill = perc_diff)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.1f", perc_diff)),
            size = 3,
            colour = "white") +
  scale_fill_viridis_c(name = "% MSY difference") +
  xlab("Closed fleet") + ylab("Number of closed days | % catch redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "MSY_perc.png"), plot = p5, 
       width = 170, height = 170, units = "mm", dpi = 300)

# Make plot SSB_MSY:
p6 = ggplot(data = plot_df4 %>% filter(type == "SSB_MSY"), aes(x = x_var, y = y_var, fill = perc_diff)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.1f", perc_diff)),
            size = 3,
            colour = "white") +
  scale_fill_viridis_c(name = "% SSB_MSY difference") +
  xlab("Closed fleet") + ylab("Number of closed days | % catch redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "SSBMSY_perc.png"), plot = p6, 
       width = 170, height = 170, units = "mm", dpi = 300)

