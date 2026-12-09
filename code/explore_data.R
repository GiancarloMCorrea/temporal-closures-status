
rm(list = ls())
require(dplyr)
require(readxl)
require(r4ss)
require(tidyr)
require(ggh4x)
source("2_set_params.R") # Read simulation parameters
set_theme(theme_bw())

# Last year to plot, this should be similar to last year with obs catches
last_yr_plot = 2024

# -------------------------------------------------------------------------
# Explore SS F patterns for PSLS fleets:

fdat = readRDS(file.path("SS_proj", "status-quo", "SS_Fval_proj.rds"))
# Select desired fleets: PSLS and PSLSBB_Ghana, fleets 4 and 5 for all stocks:
fdat = fdat %>% filter(Fleet %in% 4:5, Yr %in% 2015:last_yr_plot) %>%
  mutate(Seas = as.character(Seas), Fleet = as.character(Fleet))
# # Calculate annual F:
# ann_fdat = fdat %>% group_by(Yr, Fleet, model, stock) %>% 
#   summarise(Fval = sum(Fval), .groups = "drop") %>%
#   mutate(Seas = "Annual", .after = "Yr")
# Merge with seasonal df:
fdat = fdat %>% 
  mutate(Fval = Fval*0.25, # because SS3 report seasonal F in annual scale
         Seas = factor(Seas, levels = c("1", "2", "3", "4")),
         Fleet = factor(Fleet, levels = c("4", "5"),
                        labels = c("PS_FAD", "BBPS_Ghana")))
# Polygon for projection area:
polydf = data.frame(
  stock = c("BET", "SKJ", "YFT"),
  xmin = c(9.5, 6.5, 8.5)
)

p1 = ggplot() +
  geom_rect(
    data = polydf,
    aes(
      xmin = xmin,
      xmax = 10.75,
      ymin = -Inf,
      ymax = Inf
    ),
    inherit.aes = FALSE,
    fill = "grey80",
    alpha = 0.4
  ) +
  # seasonal distributions
  geom_boxplot(
    data = fdat, aes(x = factor(Yr), y = Fval, fill = Seas),
    position = position_dodge(width = 0.65),
    width = 0.65,
    alpha = 0.6,
    outlier.shape = NA
  ) +
  facet_grid2(
    Fleet ~ stock,
    scales = "free_y",
    independent = "y"
  ) +
  scale_colour_brewer(palette = "Set1", guide = "none") +
  scale_fill_brewer(palette = "Set1", name = "Season") +
  labs(
    x = "Year",
    y = "Seasonal fishing mortality"
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    strip.background = element_blank(),
    axis.text.x = element_text(angle = 90, vjust = 0.5),
    panel.grid.minor = element_blank()
  )
ggsave(filename = file.path("figures", paste0("explore_Fval.", fig_file)), plot = p1, 
       width = width_mm, height = 130, units = "mm", dpi = res)

# Aggregated over seasons:
ann_fdat = fdat %>% group_by(Yr, Fleet, model, stock) %>% 
  summarise(Fval = sum(Fval)) 

p2 = ggplot(ann_fdat, aes(x = factor(Yr), y = Fval)) +
  geom_rect(
    data = polydf,
    aes(
      xmin = xmin,
      xmax = 10.75,
      ymin = -Inf,
      ymax = Inf
    ),
    inherit.aes = FALSE,
    fill = "grey80",
    alpha = 0.4
  ) +
  # seasonal points
  # geom_point(
  #   position = position_dodge(width = 0.6),
  #   size = 1.3,
  #   alpha = 0.5
  # ) +
  # seasonal distributions
  geom_boxplot(
    position = position_dodge(width = 0.6),
    width = 0.5,
    alpha = 0.6,
    outlier.shape = NA
  ) +
  facet_grid2(
    Fleet ~ stock,
    scales = "free_y",
    independent = "y"
  ) +
  labs(
    x = "Year",
    y = "Annual fishing mortality"
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    strip.background = element_blank(),
    axis.text.x = element_text(angle = 90, vjust = 0.5),
    panel.grid.minor = element_blank()
  )
ggsave(filename = file.path("figures", paste0("explore_Fval_ann.", fig_file)), plot = p2, 
       width = width_mm, height = 130, units = "mm", dpi = res)

# -------------------------------------------------------------------------
# Explore catch per SS fleet:
# IMPORTANT: SS_projections.R should be run before this

# Path where models are saved:
shr_path = "C:/Users/gmoron/OneDrive - AZTI/General - MSE_TROPIC_ICCAT/SS3_outputs/Grids3Species"

# Read SS data files:
bet_dat = SS_readdat(file = file.path(shr_path, "BET", vec_mod["BET"], "M0.32_h0.8_PS", "data.ss"), verbose = FALSE)
yft_dat = SS_readdat(file = file.path(shr_path, "YFT", vec_mod["YFT"], "22_ref_case_midM_h08", "_data_YFT_2024.dat"), verbose = FALSE)
skj_dat = SS_readdat(file = file.path(shr_path, "SKJ", vec_mod["SKJ"], "noBuoy_50thGrowth_h0.8", "data.ss"), verbose = FALSE)

# Read Forecast files:
bet_fore = SS_readforecast(file = file.path("SS_proj", "status-quo", "BET", "M0.32_h0.8_PS", "forecast.ss"), verbose = FALSE)
yft_fore = SS_readforecast(file = file.path("SS_proj", "status-quo", "YFT", "22_ref_case_midM_h08", "forecast.ss"), verbose = FALSE) 
skj_fore = SS_readforecast(file = file.path("SS_proj", "status-quo", "SKJ", "noBuoy_50thGrowth_h0.8", "forecast.ss"), verbose = FALSE)

# Merge catch information:
merged_df = rbind(bet_dat$catch %>% select(-catch_se) %>% mutate(stock = "BET", fleet_gr = fleet_cat[["BET"]][fleet]),
                  bet_fore$ForeCatch %>% filter(year > bet_dat$endyr, year <= last_yr_plot) %>% rename(catch = catch_or_F) %>% mutate(stock = "BET", fleet_gr = fleet_cat[["BET"]][fleet]),
                  yft_dat$catch %>% select(-catch_se) %>% mutate(stock = "YFT", fleet_gr = fleet_cat[["YFT"]][fleet]),
                  yft_fore$ForeCatch %>% filter(year > yft_dat$endyr, year <= last_yr_plot) %>% rename(catch = catch_or_F) %>% mutate(stock = "YFT", fleet_gr = fleet_cat[["YFT"]][fleet]),
                  skj_dat$catch %>% select(-catch_se) %>% mutate(stock = "SKJ", fleet_gr = fleet_cat[["SKJ"]][fleet]),
                  skj_fore$ForeCatch %>% filter(year > skj_dat$endyr, year <= last_yr_plot) %>% rename(catch = catch_or_F) %>% mutate(stock = "SKJ", fleet_gr = fleet_cat[["SKJ"]][fleet])
)

# Plot Catch trends last years of assessment:
plot_df = merged_df %>% filter(year >= 1991) # remove PS fleet before 1990
# Aggregate by fleet gr:
plot_df = plot_df %>% group_by(year, fleet_gr, stock) %>%
  summarise(catch = sum(catch)/1000, .groups = "drop")
# Rename fleet names:
plot_df = plot_df |> mutate(fleet_gr = if_else(fleet_gr == "PSLS", "dFAD", fleet_gr))
plot_df = plot_df |> mutate(fleet_gr = if_else(fleet_gr == "PSFS", "FSC", fleet_gr))

# Make plot:
p1 = ggplot(data = plot_df, aes(x = factor(year), y = catch, fill = factor(fleet_gr))) +
  geom_col() +
  scale_fill_brewer(palette = "Set2") +
  xlab(NULL) + ylab("Catch (x1000 tonnes)") +
  guides(fill = guide_legend(title = "Fleet:")) +
  scale_x_discrete(breaks = seq(from = 1995, to = 2020, by = 5)) +
  theme_classic() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        strip.background = element_blank()) +
  facet_grid2( ~ stock, scales = "free_y", independent = "y")
ggsave(filename = file.path("figures", paste0("explore_obs_catch_fleet.", fig_file)), plot = p1,
       width = width_mm, height = 85, units = "mm", dpi = res)

# Continue filter:
merged_df2 = merged_df %>% filter(year >= 2015)
# Aggregate by fleet gr:
agg_df = merged_df2 %>% group_by(year, seas, fleet_gr, stock) %>%
  summarise(catch = sum(catch), .groups = "drop")
# Exclude OTH fleet:
agg_df = agg_df %>% filter_out(fleet_gr == "OTH")
# Catch x 1000 tons
agg_df = agg_df %>% mutate(catch2 = catch/1000)
# PSLS catch:
catch_fad_df = agg_df %>% filter(fleet_gr %in% c("PSLS"))
# PSFS catch:
catch_fsc_df = agg_df %>% filter(fleet_gr %in% c("PSFS"))

# Make plot:
# p1 = ggplot(data = agg_df, aes(x = factor(year), y = catch2, fill = factor(seas))) +
#   geom_col() +
#   scale_fill_brewer(palette = "Set1") +
#   xlab(NULL) + ylab("Catch (x1000 tonnes)") +
#   guides(fill = guide_legend(title = "Season:")) +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#         strip.background = element_blank()) +
#   facet_grid2( ~ stock, scales = "free_y", independent = "y")
# ggsave(filename = file.path("figures", "explore_catch.png"), plot = p1, 
#        width = 170, height = 130, units = "mm", dpi = 300)

# Make plot:
# p2 = ggplot(data = agg_df, aes(x = factor(year), y = catch2, fill = factor(seas))) +
#   geom_col(position = "fill") +
#   scale_fill_brewer(palette = "Set1") +
#   xlab(NULL) + ylab("Catch (%)") +
#   scale_y_continuous(
#     labels = scales::label_percent(),
#     expand = c(0, 0)
#   )+
#   guides(fill = guide_legend(title = "Season:")) +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#         strip.background = element_blank()) +
#   facet_grid2(fleet_gr ~ stock, scales = "free_y")
# ggsave(filename = file.path("figures", "explore_catch2.png"), plot = p2, 
#        width = 170, height = 130, units = "mm", dpi = 300)


# -------------------------------------------------------------------------
# Explore effort data (ICCAT database Task 2):
eff_df = read_excel("data/t2ce_ETRO-PS1991-2024_bySchool_v1.xlsx", sheet = "Data")

# Filter data >= 2018:
subdat = eff_df %>% filter(YearC >= 2015)
# Create Quarter column:
subdat = subdat %>% mutate(Quarter = if_else(TimePeriodID %in% 1:3, 1, 
                                             if_else(TimePeriodID %in% 4:6, 2, 
                                                     if_else(TimePeriodID %in% 7:9, 3, 4))))

table(subdat$TimePeriodID)
table(subdat$GearCode)
table(subdat$FlagName)
table(subdat$FishMode)
table(subdat$Eff1Type)
table(subdat$Eff1Type, subdat$FishMode)

# -------------------------------------------------------------------------
# Filter only FADs (No. Sets):
faddat = subdat %>% filter(FishMode == "FAD")
table(faddat$Eff1Type)
table(faddat$Eff2Type)

# Filter only No. Sets effort:
eff1_dat = faddat %>% filter(Eff1Type == "NO.SETS") %>% 
  select(FlagName, YearC, Quarter, Eff1) %>% rename(Eff = Eff1)
eff2_dat = faddat %>% filter(Eff2Type == "NO.SETS") %>% 
  select(FlagName, YearC, Quarter, Eff2) %>% rename(Eff = Eff2)
# Merge:
eff_dat = rbind(eff1_dat, eff2_dat)
# Aggregate over Year, Quarter:
agg_dat = eff_dat %>% group_by(FlagName, YearC, Quarter) %>% 
  summarise(Eff = sum(Eff), .groups = "drop")
# Fix Belize data (it seems there is an scale error):
agg_dat = agg_dat %>% mutate(Eff = if_else(FlagName == "Belize" & YearC %in% 2020:2022, Eff/1000, Eff))
# Save total for later
total_dat_fad_eff1 = agg_dat %>% group_by(YearC, Quarter) %>% 
  summarise(Eff = sum(Eff), .groups = "drop") %>% mutate(FlagName = "FAD", .before = "YearC")

# # Plot:
# p3 = ggplot(data = agg_dat, aes(x = factor(YearC), y = Eff, fill = factor(Quarter))) +
#   geom_bar(position="stack", stat="identity") +
#   scale_fill_brewer(palette = "Set1") +
#   xlab(NULL) + ylab("Effort (Number of FAD sets)") +
#   guides(fill = guide_legend(title = "Season:")) +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#         strip.background = element_blank()) +
#   facet_wrap(~ FlagName, scales = "free_y")
# ggsave(filename = file.path("figures", "explore_fad_abs_eff1.png"), plot = p3, 
#        width = 170, height = 130, units = "mm", dpi = 300)
# 
# # Plot:
# p4 = ggplot(data = agg_dat, aes(x = factor(YearC), y = Eff, fill = factor(Quarter))) +
#   geom_col(position = "fill") +
#   scale_fill_brewer(palette = "Set1") +
#   xlab(NULL) + ylab("Effort (Number of FAD sets %)") +
#   scale_y_continuous(
#     labels = scales::label_percent(),
#     expand = c(0, 0)
#   )+
#   guides(fill = guide_legend(title = "Season:")) +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#         strip.background = element_blank()) +
#   facet_wrap(~ FlagName, scales = "free_y")
# ggsave(filename = file.path("figures", "explore_fad_rel_eff1.png"), plot = p4, 
#        width = 170, height = 130, units = "mm", dpi = 300)

# # -------------------------------------------------------------------------
# # Filter only FADs (Fish hours):
# faddat = subdat %>% filter(FishMode == "FAD")
# table(faddat$Eff1Type)
# table(faddat$Eff2Type)
# 
# # Filter only No. Sets effort:
# eff1_dat = faddat %>% filter(Eff1Type == "FISH.HOUR") %>% 
#   select(FlagName, YearC, Quarter, Eff1) %>% rename(Eff = Eff1)
# eff2_dat = faddat %>% filter(Eff2Type == "FISH.HOUR") %>% 
#   select(FlagName, YearC, Quarter, Eff2) %>% rename(Eff = Eff2)
# # Merge:
# eff_dat = rbind(eff1_dat, eff2_dat)
# # Aggregate over Year, Quarter:
# agg_dat = eff_dat %>% group_by(FlagName, YearC, Quarter) %>% 
#   summarise(Eff = sum(Eff), .groups = "drop")
# # Fix EUSpain data (it seems there is an scale error):
# agg_dat = agg_dat %>% mutate(Eff = if_else(FlagName == "EU-España" & YearC %in% 2022, Eff/1000, Eff))
# # Save for later:
# total_dat_fad_eff2 = agg_dat %>% group_by(YearC, Quarter) %>% 
#   summarise(Eff = sum(Eff), .groups = "drop") %>% mutate(FlagName = "FAD", .before = "YearC")
# 
# # Plot:
# p5 = ggplot(data = agg_dat, aes(x = factor(YearC), y = Eff, fill = factor(Quarter))) +
#   geom_bar(position="stack", stat="identity") +
#   scale_fill_brewer(palette = "Set1") +
#   xlab(NULL) + ylab("Effort (Fishing hours FAD)") +
#   guides(fill = guide_legend(title = "Season:")) +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#         strip.background = element_blank()) +
#   facet_wrap(~ FlagName, scales = "free_y")
# ggsave(filename = file.path("figures", "explore_fad_abs_eff2.png"), plot = p5, 
#        width = 170, height = 130, units = "mm", dpi = 300)
# 
# # Plot:
# p6 = ggplot(data = agg_dat, aes(x = factor(YearC), y = Eff, fill = factor(Quarter))) +
#   geom_col(position = "fill") +
#   scale_fill_brewer(palette = "Set1") +
#   xlab(NULL) + ylab("Effort (Fishing hours FAD %)") +
#   scale_y_continuous(
#     labels = scales::label_percent(),
#     expand = c(0, 0)
#   )+
#   guides(fill = guide_legend(title = "Season:")) +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#         strip.background = element_blank()) +
#   facet_wrap(~ FlagName, scales = "free_y")
# ggsave(filename = file.path("figures", "explore_fad_rel_eff2.png"), plot = p6, 
#        width = 170, height = 130, units = "mm", dpi = 300)

# -------------------------------------------------------------------------
# Filter only FSCs (NO.SETS):
fscdat = subdat %>% filter(FishMode == "FSC")
table(fscdat$Eff1Type)
table(fscdat$Eff2Type)

# Filter only No. Sets effort:
eff1_dat = fscdat %>% filter(Eff1Type == "NO.SETS") %>% 
  select(FlagName, YearC, Quarter, Eff1) %>% rename(Eff = Eff1)
eff2_dat = fscdat %>% filter(Eff2Type == "NO.SETS") %>% 
  select(FlagName, YearC, Quarter, Eff2) %>% rename(Eff = Eff2)
# Merge:
eff_dat = rbind(eff1_dat, eff2_dat)
# Aggregate over Year, Quarter:
agg_dat = eff_dat %>% group_by(FlagName, YearC, Quarter) %>% 
  summarise(Eff = sum(Eff), .groups = "drop")
# Fix Belize data (it seems there is an scale error):
agg_dat = agg_dat %>% mutate(Eff = if_else(FlagName == "Belize" & YearC %in% 2020:2022, Eff/1000, Eff))
# Save total for later:
total_dat_fsc_eff1 = agg_dat %>% group_by(YearC, Quarter) %>% 
  summarise(Eff = sum(Eff), .groups = "drop") %>% mutate(FlagName = "FSC", .before = "YearC")

# # Plot:
# p7 = ggplot(data = agg_dat, aes(x = factor(YearC), y = Eff, fill = factor(Quarter))) +
#   geom_bar(position="stack", stat="identity") +
#   scale_fill_brewer(palette = "Set1") +
#   xlab(NULL) + ylab("Effort (Number of FSC sets)") +
#   guides(fill = guide_legend(title = "Season:")) +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#         strip.background = element_blank()) +
#   facet_wrap(~ FlagName, scales = "free_y")
# ggsave(filename = file.path("figures", "explore_fsc_abs_eff1.png"), plot = p7, 
#        width = 170, height = 130, units = "mm", dpi = 300)
# 
# # Plot:
# p8 = ggplot(data = agg_dat, aes(x = factor(YearC), y = Eff, fill = factor(Quarter))) +
#   geom_col(position = "fill") +
#   scale_fill_brewer(palette = "Set1") +
#   xlab(NULL) + ylab("Effort (Number of FSC sets %)") +
#   scale_y_continuous(
#     labels = scales::label_percent(),
#     expand = c(0, 0)
#   )+
#   guides(fill = guide_legend(title = "Season:")) +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#         strip.background = element_blank()) +
#   facet_wrap(~ FlagName, scales = "free_y")
# ggsave(filename = file.path("figures", "explore_fsc_rel_eff1.png"), plot = p8, 
#        width = 170, height = 130, units = "mm", dpi = 300)

# -------------------------------------------------------------------------
# Filter only FSCs (NO.SETS):
fscdat = subdat %>% filter(FishMode == "FSC")
table(fscdat$Eff1Type)
table(fscdat$Eff2Type)

# Filter only No. Sets effort:
eff1_dat = fscdat %>% filter(Eff1Type == "FISH.HOUR") %>% 
  select(FlagName, YearC, Quarter, Eff1) %>% rename(Eff = Eff1)
eff2_dat = fscdat %>% filter(Eff2Type == "FISH.HOUR") %>% 
  select(FlagName, YearC, Quarter, Eff2) %>% rename(Eff = Eff2)
# Merge:
eff_dat = rbind(eff1_dat, eff2_dat)
# Aggregate over Year, Quarter:
agg_dat = eff_dat %>% group_by(FlagName, YearC, Quarter) %>% 
  summarise(Eff = sum(Eff), .groups = "drop")
# Fix EUSpain data (it seems there is an scale error):
agg_dat = agg_dat %>% mutate(Eff = if_else(FlagName == "EU-España" & YearC %in% 2022, Eff/1000, Eff))
# Save total for later:
total_dat_fsc_eff2 = agg_dat %>% group_by(YearC, Quarter) %>% 
  summarise(Eff = sum(Eff), .groups = "drop") %>% mutate(FlagName = "FSC", .before = "YearC")

# # Plot:
# p9 = ggplot(data = agg_dat, aes(x = factor(YearC), y = Eff, fill = factor(Quarter))) +
#   geom_bar(position="stack", stat="identity") +
#   scale_fill_brewer(palette = "Set1") +
#   xlab(NULL) + ylab("Effort (Fishing hours FSC)") +
#   guides(fill = guide_legend(title = "Season:")) +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#         strip.background = element_blank()) +
#   facet_wrap(~ FlagName, scales = "free_y")
# ggsave(filename = file.path("figures", "explore_fsc_abs_eff2.png"), plot = p9, 
#        width = 170, height = 130, units = "mm", dpi = 300)
# 
# # Plot:
# p10 = ggplot(data = agg_dat, aes(x = factor(YearC), y = Eff, fill = factor(Quarter))) +
#   geom_col(position = "fill") +
#   scale_fill_brewer(palette = "Set1") +
#   xlab(NULL) + ylab("Effort (Fishing hours FSC %)") +
#   scale_y_continuous(
#     labels = scales::label_percent(),
#     expand = c(0, 0)
#   )+
#   guides(fill = guide_legend(title = "Season:")) +
#   theme(legend.position = "bottom",
#         axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#         strip.background = element_blank()) +
#   facet_wrap(~ FlagName, scales = "free_y")
# ggsave(filename = file.path("figures", "explore_fsc_rel_eff2.png"), plot = p10, 
#        width = 170, height = 130, units = "mm", dpi = 300)
# 


# -------------------------------------------------------------------------
# Plot FAD catch (three stocks) + Effort (FAD No. Sets)
plot_data = bind_rows(total_dat_fad_eff1 %>% select(YearC, Quarter, Eff) %>%
                    rename(year = YearC, seas = Quarter, value = Eff) %>% mutate(stock = "Effort"),
                  catch_fad_df %>% select(year, seas, stock, catch2) %>%
                    rename(value = catch2) )
plot_data = plot_data %>% mutate(stock = factor(stock, levels = c("BET", "SKJ", "YFT", "Effort"),
                                 labels = c("Catch BET", "Catch SKJ", "Catch YFT", "dFAD effort (No. Sets)")) )

p3 = ggplot(data = plot_data, aes(x = factor(year), y = value, fill = factor(seas))) +
  geom_bar(position="stack", stat="identity") +
  scale_fill_brewer(palette = "Set1") +
  xlab(NULL) + 
  guides(fill = guide_legend(title = "Season:")) +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 10),
        axis.text.y = element_text(size = 10),
        strip.text = element_text(size = 12, face = "bold"),
        strip.background = element_blank()) +
  facet_wrap(~ stock, scales = "free_y") +
  ylab(NULL)
ggsave(filename = file.path("figures", paste0("explore_catch_eff_fad.", fig_file)), plot = p3, 
       width = width_mm, height = 150, units = "mm", dpi = res)

# -------------------------------------------------------------------------
# Plot catch (three stocks) + Effort (FSC No. Sets)
plot_data = bind_rows(total_dat_fsc_eff1 %>% select(YearC, Quarter, Eff) %>%
                        rename(year = YearC, seas = Quarter, value = Eff) %>% mutate(stock = "Effort"),
                      catch_fsc_df %>% select(year, seas, stock, catch2) %>%
                        rename(value = catch2) )
plot_data = plot_data %>% mutate(stock = factor(stock, levels = c("BET", "SKJ", "YFT", "Effort"),
                                                labels = c("Catch BET", "Catch SKJ", "Catch YFT", "FSC effort (No. Sets)")) )

p4 = ggplot(data = plot_data, aes(x = factor(year), y = value, fill = factor(seas))) +
  geom_bar(position="stack", stat="identity") +
  scale_fill_brewer(palette = "Set1") +
  xlab(NULL) + 
  guides(fill = guide_legend(title = "Season:")) +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 10),
        axis.text.y = element_text(size = 10),
        strip.text = element_text(size = 12, face = "bold"),
        strip.background = element_blank()) +
  facet_wrap(~ stock, scales = "free_y") +
  ylab(NULL)
ggsave(filename = file.path("figures", paste0("explore_catch_eff_fsc.", fig_file)), plot = p4, 
       width = width_mm, height = 150, units = "mm", dpi = res)
