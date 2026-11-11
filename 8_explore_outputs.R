rm(list = ls())

require(dplyr)
require(tidyr)
require(ggplot2)
require(ggh4x)
require(gridExtra)
require(farver)
require(scales)
dir_output = "outputs"
set_theme(theme_bw())
source("2_set_params.R")
source("code/aux_functions.R")

# Read scenarios:
scen_df = readRDS(file.path("inputs", "scen_df.rds"))

# Read scenarios passed:
pass_df = readRDS(file.path("outputs", "pass_merged.rds"))
pass_df = left_join(pass_df,
                    scen_df %>% filter(scen %in% pass_df$scen) %>% select(scen, stock))

# Read SSB output
SSB_df = readRDS(file.path(dir_output, "SSB_merged.RDS"))

# Read output
R_df = readRDS(file.path(dir_output, "R_merged.RDS"))

# Read output
MSY_df = readRDS(file.path(dir_output, "MSY_merged.RDS"))

# Read output
Catch_df = readRDS(file.path(dir_output, "predC_merged.RDS"))

# -------------------------------------------------------------------------
# Plot SSB final projection day

# Filter only last projection day:
plot_df = SSB_df %>% filter(Year == n_yrs, 
                            Quarter == n_qtrs)
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")

# Filter passed:
plot_df = plot_df %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))

# First, create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None")
# Second, create data frame for some kind of closure:
plot_df2 = plot_df %>% filter(closed_flt != "None")

# Save both dfs for later (SSB/SSB_MSY):
plot_ssb_open = plot_df1
plot_ssb_closed = plot_df2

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
  geom_text(aes(label = sprintf("%.1f", perc_diff), 
                colour = after_scale(
                  ifelse(farver::decode_colour(fill, "rgb", to = "hcl")[, "l"] > 55,
                         "black", "white"))),
            size = 3 ) +
  scale_fill_viridis_c(name = "% SSB") +
  xlab("Closed fleet") + ylab("Number of closed days | % F redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "SSB_endyr_perc.png"), plot = p1, 
       width = 170, height = 170, units = "mm", dpi = 300)


# -------------------------------------------------------------------------
# Plot SSB average

# Find mean:
plot_df = SSB_df %>% group_by(scen, model) %>% 
  summarise(Value = mean(Value), .groups = "drop")
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")
# Filter passed:
plot_df = plot_df %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))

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
  geom_text(aes(label = sprintf("%.1f", perc_diff),
                colour = after_scale(
                  ifelse(farver::decode_colour(fill, "rgb", to = "hcl")[, "l"] > 55,
                         "black", "white"))),
            size = 3) +
  scale_fill_viridis_c(name = "% SSB") +
  xlab("Closed fleet") + ylab("Number of closed days | % F redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "SSB_mean_perc.png"), plot = p2, 
       width = 170, height = 170, units = "mm", dpi = 300)

# -------------------------------------------------------------------------
# Plot Total Biomass gain after closure:
# 
# # Read output
# TotB_df = readRDS(file.path(dir_output, "TotB_merged.RDS"))
# 
# # Add scenario information:
# plot_df = TotB_df %>% left_join(scen_df, by = "scen")
# 
# # First, create data frame for "None" fishery closed:
# plot_df1 = plot_df %>% filter(closed_flt == "None")
# # Second, create data frame for some kind of closure:
# plot_df2 = plot_df %>% filter(closed_flt != "None")
# 
# # Subset second dataset with day after closure:
# plot_df2 = plot_df2 %>% filter(Day == closed_end_day & Quarter == closed_qtr)
# 
# # Attach no closure values to closure data.frame:
# plot_df3 = left_join(plot_df2, plot_df1 %>% select(Year, Quarter, Day, model, stock, ann_catch, Value) %>% rename(Value_open = Value),
#                      by = c("Year", "Quarter", "Day", "model", "stock", "ann_catch"))
# 
# # Calculate % increase due to closure with respect to no closure scenario:
# plot_df3 = plot_df3 %>% mutate(perc_diff = ((Value - Value_open)/Value_open)*100)
# # Replace Inf or NaN with NA (this should not happen)
# plot_df3 = plot_df3 %>% mutate(perc_diff = if_else(is.nan(perc_diff)|is.infinite(perc_diff), NA, perc_diff))
# # Summarise over model configs:
# plot_df4 = plot_df3 %>% group_by(stock, ann_catch, closed_flt, closed_qtr, closed_end_day,
#                                  catch_dist_prop, catch_dist_type) %>% 
#   summarise(perc_diff = median(perc_diff), .groups = "drop")
# 
# # Plot:
# 
# # Format df:
# plot_df4 = format_df(plot_df4)
# # Plot type tile
# plot_df4 = plot_df4 %>%
#   mutate(x_var = interaction(closed_flt, sep = " | "),
#          y_var = interaction(closed_end_day, catch_dist_prop, sep = " | "))
# 
# # Make plot:
# c1 = ggplot(data = plot_df4, aes(x = x_var, y = y_var, fill = perc_diff)) +
#   geom_tile() +
#   geom_text(aes(label = sprintf("%.1f", perc_diff)),
#             size = 3,
#             colour = "white") +
#   scale_fill_viridis_c(name = "% SSB difference") +
#   xlab("Closed fleet") + ylab("Number of closed days | % catch redistribution") +
#   theme_minimal() +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
#         axis.text.y = element_text(size = 9)) +
#   facet_grid2(closed_qtr ~ stock) 
# ggsave(filename = file.path("figures", "TotB_aferC_perc.png"), plot = c1, 
#        width = 170, height = 170, units = "mm", dpi = 300)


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

# Calculate mean recruitment:
plot_df = R_df %>% group_by(scen, model) %>% 
  summarise(Value = mean(Value), .groups = "drop")
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")
# Filter passed:
plot_df = plot_df %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))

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
  geom_text(aes(label = sprintf("%.1f", perc_diff),
                colour = after_scale(
                  ifelse(farver::decode_colour(fill, "rgb", to = "hcl")[, "l"] > 55,
                         "black", "white"))),
            size = 3) +
  scale_fill_viridis_c(name = "% R") +
  xlab("Closed fleet") + ylab("Number of closed days | % F redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "R_mean_perc.png"), plot = p3, 
       width = 170, height = 170, units = "mm", dpi = 300)

# -------------------------------------------------------------------------
# Plot mean FAA

# # Read output
# FAA_df = readRDS(file.path(dir_output, "FAA_merged.RDS"))
# 
# # Sum FAA per year and then average over years:
# plot_df = FAA_df %>% group_by(Year, scen, model) %>% 
#   summarise(Value = sum(Value), .groups = "drop") %>% # now calculate average F over years
#   group_by(scen, model) %>% summarise(Value = mean(Value), .groups = "drop")
# # Add scenario information:
# plot_df = plot_df %>% left_join(scen_df, by = "scen")
# 
# # First, create data frame for "None" fishery closed:
# plot_df1 = plot_df %>% filter(closed_flt == "None")
# 
# # Second, create data frame for some kind of closure:
# plot_df2 = plot_df %>% filter(closed_flt != "None")
# 
# # Attach no closure values to closure data.frame:
# plot_df3 = left_join(plot_df2, plot_df1 %>% select(model, stock, ann_catch, Value) %>% rename(Value_open = Value),
#                      by = c("model", "stock", "ann_catch"))
# # Calculate % increase due to closure with respect to no closure scenario:
# plot_df3 = plot_df3 %>% mutate(perc_diff = ((Value - Value_open)/Value_open)*100)
# # Replace Inf or NaN with NA (this should not happen)
# plot_df3 = plot_df3 %>% mutate(perc_diff = if_else(is.nan(perc_diff)|is.infinite(perc_diff), NA, perc_diff))
# # Summarise over model configs:
# plot_df4 = plot_df3 %>% group_by(stock, ann_catch, closed_flt, closed_qtr, closed_end_day,
#                                  catch_dist_prop, catch_dist_type) %>% 
#   summarise(perc_diff = median(perc_diff), .groups = "drop")
# 
# # Plot:
# 
# # Format df:
# plot_df4 = format_df(plot_df4)
# # Plot type tile
# plot_df4 = plot_df4 %>%
#   mutate(x_var = interaction(closed_flt, sep = " | "),
#          y_var = interaction(closed_end_day, catch_dist_prop, sep = " | "))
# 
# # Make plot:
# p4 = ggplot(data = plot_df4, aes(x = x_var, y = y_var, fill = perc_diff)) +
#   geom_tile() +
#   geom_text(aes(label = sprintf("%.1f", perc_diff)),
#             size = 3,
#             colour = "black") +
#   scale_fill_viridis_c(name = "% F difference") +
#   xlab("Closed fleet") + ylab("Number of closed days | % catch redistribution") +
#   theme_minimal() +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
#         axis.text.y = element_text(size = 9)) +
#   facet_grid2(closed_qtr ~ stock) 
# ggsave(filename = file.path("figures", "F_mean_perc.png"), plot = p4, 
#        width = 170, height = 170, units = "mm", dpi = 300)

# -------------------------------------------------------------------------
# Plot SSB_MSY and MSY final projection year

# Add scenario information:
plot_df = MSY_df %>% left_join(scen_df, by = "scen")
# Filter passed:
plot_df = plot_df %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))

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
p4 = ggplot(data = plot_df4 %>% filter(type == "MSY"), aes(x = x_var, y = y_var, fill = perc_diff)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.1f", perc_diff),
                colour = after_scale(
                  ifelse(farver::decode_colour(fill, "rgb", to = "hcl")[, "l"] > 55,
                         "black", "white"))),
            size = 3) +
  scale_fill_viridis_c(name = "% MSY") +
  xlab("Closed fleet") + ylab("Number of closed days | % F redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "MSY_perc.png"), plot = p4, 
       width = 170, height = 170, units = "mm", dpi = 300)

# Make plot SSB_MSY:
p5 = ggplot(data = plot_df4 %>% filter(type == "SSB_MSY"), aes(x = x_var, y = y_var, fill = perc_diff)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.1f", perc_diff),
                colour = after_scale(
                  ifelse(farver::decode_colour(fill, "rgb", to = "hcl")[, "l"] > 55,
                         "black", "white"))),
            size = 3) +
  scale_fill_viridis_c(name = expression("% "*SSB[MSY])) +
  xlab("Closed fleet") + ylab("Number of closed days | % F redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "SSBMSY_perc.png"), plot = p5, 
       width = 170, height = 170, units = "mm", dpi = 300)

# -------------------------------------------------------------------------
# Plot SSB/SSB_MSY final projection year

# Add scenario information:
plot_df = MSY_df %>% filter(type == "SSB_MSY") %>% left_join(scen_df, by = "scen")
# Filter passed:
plot_df = plot_df %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))

# First, create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None")
plot_df1 = left_join(plot_df1, plot_ssb_open)
plot_df1 = plot_df1 %>% mutate(Value = Value/value) %>% select(-value)

# Second, create data frame for some kind of closure:
plot_df2 = plot_df %>% filter(closed_flt != "None")
plot_df2 = left_join(plot_df2, plot_ssb_closed)
plot_df2 = plot_df2 %>% mutate(Value = Value/value) %>% select(-value)

# Attach no closure values to closure data.frame:
plot_df3 = left_join(plot_df2, plot_df1 %>% select(model, stock, ann_catch, Value) %>% rename(Value_open = Value),
                     by = c("model", "stock", "ann_catch"))
# Calculate % increase due to closure with respect to no closure scenario:
plot_df3 = plot_df3 %>% mutate(perc_diff = ((Value - Value_open)/Value_open)*100)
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

# Make plot SSB/SSB_MSY
p6 = ggplot(data = plot_df4, aes(x = x_var, y = y_var, fill = perc_diff)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.1f", perc_diff),
                colour = after_scale(
                  ifelse(farver::decode_colour(fill, "rgb", to = "hcl")[, "l"] > 55,
                         "black", "white"))),
            size = 3) +
  scale_fill_viridis_c(name = expression("% SSB/"*SSB[MSY])) +
  xlab("Closed fleet") + ylab("Number of closed days | % F redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "SSB_SSBMSY_perc.png"), plot = p6, 
       width = 170, height = 170, units = "mm", dpi = 300)

# -------------------------------------------------------------------------
# Annual average catch changes:
Catch_df = Catch_df %>% left_join(scen_df, by = "scen")
# Filter passed:
Catch_df = Catch_df %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))

# Get average over years:
Catch_dfa = Catch_df %>% group_by(Fleet_Gr, Year, scen, model) %>%
  summarise(Value = sum(Value), .groups = "drop")

# Aggregate to get average annual catches:
Catch_dfa = Catch_dfa %>% group_by(Fleet_Gr, scen, model) %>%
  summarise(Value = mean(Value), .groups = "drop")

# Summarise over model configs:
Catch_dfa = Catch_dfa %>% group_by(Fleet_Gr, scen) %>%
  summarise(Value = mean(Value), .groups = "drop")


# -------------------------------------------------------------------------

# Add scenario information:
plot_df = Catch_dfa %>% left_join(scen_df, by = "scen")

# First, make data frame for None and All closure:
# Create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None") %>% 
  group_by(scen, stock, ann_catch) %>% 
  summarise(Value = sum(Value), .groups = "drop")
# Create data frame for "All" fishery closed:
plot_df2 = plot_df %>% filter(closed_flt == "All") %>% 
  group_by(scen, stock, ann_catch, closed_qtr, closed_end_day, catch_dist_prop, catch_dist_type) %>% 
  summarise(Value = sum(Value), .groups = "drop")
# Attach no closure values to closure data.frame:
plot_df3 = left_join(plot_df2, plot_df1 %>% select(stock, ann_catch, Value) %>% rename(Value_open = Value),
                     by = c("stock", "ann_catch"))
# Calculate % increase due to closure with respect to no closure scenario:
plot_df3 = plot_df3 %>% mutate(perc_diff = ((Value - Value_open)/Value_open)*100)
# Replace Inf or NaN with NA (this should not happen)
plot_df3 = plot_df3 %>% mutate(perc_diff = if_else(is.nan(perc_diff)|is.infinite(perc_diff), NA, perc_diff))
# Add closure type:
plot_df3 = plot_df3 %>% mutate(closed_flt = "All")

# Second, make data frame for fleet-specific closures:
# Create data frame for "None" fishery closed:
plot_df4 = plot_df %>% filter(closed_flt == "None")
# Create data frame for "All" fishery closed:
plot_df5 = plot_df %>% filter(closed_flt == Fleet_Gr)
# Attach no closure values to closure data.frame:
plot_df6 = left_join(plot_df5, plot_df4 %>% select(Fleet_Gr, stock, ann_catch, Value) %>% rename(Value_open = Value),
                     by = c("Fleet_Gr", "stock", "ann_catch"))
# Calculate % increase due to closure with respect to no closure scenario:
plot_df6 = plot_df6 %>% mutate(perc_diff = ((Value - Value_open)/Value_open)*100)
# Replace Inf or NaN with NA (this should not happen)
plot_df6 = plot_df6 %>% mutate(perc_diff = if_else(is.nan(perc_diff)|is.infinite(perc_diff), NA, perc_diff))

# Now merge both data frames:
plot_merged = bind_rows(plot_df3, plot_df6)
# Format df:
plot_merged = format_df(plot_merged)
# Plot type tile
plot_merged = plot_merged %>%
  mutate(x_var = interaction(closed_flt, sep = " | "),
         y_var = interaction(closed_end_day, catch_dist_prop, sep = " | "))

# Make plot:
p7 = ggplot(data = plot_merged, aes(x = x_var, y = y_var, fill = perc_diff)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.1f", perc_diff),
                colour = after_scale(
                  ifelse(farver::decode_colour(fill, "rgb", to = "hcl")[, "l"] > 55,
                         "black", "white"))),
            size = 3) +
  scale_fill_viridis_c(name = "% Annual Catch") +
  xlab("Closed fleet") + ylab("Number of closed days | % F redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "AnnCatch_perc.png"), plot = p7, 
       width = 170, height = 170, units = "mm", dpi = 300)


# -------------------------------------------------------------------------
# Average gain in annual catch of open fleets due to PSLS closure:

# Add scenario information:
plot_df = Catch_dfa %>% left_join(scen_df, by = "scen")

# First, make data frame for None and All closure:
# Create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None", Fleet_Gr != "PSLS") %>% 
  group_by(scen, stock, ann_catch) %>% 
  summarise(Value = sum(Value), .groups = "drop")
# Create data frame for "All" fishery closed:
plot_df2 = plot_df %>% filter(closed_flt == "PSLS", Fleet_Gr != "PSLS") %>% 
  group_by(scen, stock, ann_catch, closed_qtr, closed_end_day, catch_dist_prop, catch_dist_type) %>% 
  summarise(Value = sum(Value), .groups = "drop")
# Attach no closure values to closure data.frame:
plot_df3 = left_join(plot_df2, plot_df1 %>% select(stock, ann_catch, Value) %>% rename(Value_open = Value),
                     by = c("stock", "ann_catch"))
# Calculate % increase due to closure with respect to no closure scenario:
plot_df3 = plot_df3 %>% mutate(perc_diff = ((Value - Value_open)/Value_open)*100)
# Replace Inf or NaN with NA (this should not happen)
plot_df3 = plot_df3 %>% mutate(perc_diff = if_else(is.nan(perc_diff)|is.infinite(perc_diff), NA, perc_diff))
# Add closure type:
plot_df3 = plot_df3 %>% mutate(closed_flt = "All")

# Format df:
plot_df4 = format_df(plot_df3)
# Plot type tile
plot_df4 = plot_df4 %>%
  mutate(x_var = interaction(closed_flt, sep = " | "),
         y_var = interaction(closed_end_day, catch_dist_prop, sep = " | "))

# Make plot:
p8 = ggplot(data = plot_df4, aes(x = x_var, y = y_var, fill = perc_diff)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.1f", perc_diff),
                colour = after_scale(
                  ifelse(farver::decode_colour(fill, "rgb", to = "hcl")[, "l"] > 55,
                         "black", "white"))),
            size = 3) +
  scale_fill_viridis_c(name = "% Annual Catch (All excluding PSLS)") +
  xlab("Closed fleet") + ylab("Number of closed days | % F redistribution") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_text(size = 9)) +
  facet_grid2(closed_qtr ~ stock) 
ggsave(filename = file.path("figures", "AnnCatch_open_perc.png"), plot = p8, 
       width = 170, height = 170, units = "mm", dpi = 300)
