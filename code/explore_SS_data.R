
rm(list = ls())
require(dplyr)
require(r4ss)
require(tidyr)
require(ggh4x)
source("2_set_params.R") # Read simulation parameters
set_theme(theme_bw())

# Path where models are saved:
shr_path = "C:/Use/OneDrive - AZTI/General - MSE_TROPIC_ICCAT/SS3_outputs/Grids3Species"

# Read SS data files:
bet_dat = SS_readdat(file = file.path(shr_path, "BET", vec_mod["BET"], "M0.32_h0.8_PS", "data.ss"), verbose = FALSE)
yft_dat = SS_readdat(file = file.path(shr_path, "YFT", vec_mod["YFT"], "22_ref_case_midM_h08", "_data_YFT_2024.dat"), verbose = FALSE)
skj_dat = SS_readdat(file = file.path(shr_path, "SKJ", vec_mod["SKJ"], "noBuoy_50thGrowth_h0.8", "data.ss"), verbose = FALSE)

# Merge catch information:
merged_df = rbind(bet_dat$catch %>% mutate(stock = "BET", fleet_gr = fleet_cat[["BET"]][fleet]),
                  yft_dat$catch %>% mutate(stock = "YFT", fleet_gr = fleet_cat[["YFT"]][fleet]),
                  skj_dat$catch %>% mutate(stock = "SKJ", fleet_gr = fleet_cat[["SKJ"]][fleet]))

# Filter:
merged_df = merged_df %>% filter(year >= 2018)
# Aggregate by fleet gr:
agg_df = merged_df %>% group_by(year, seas, fleet_gr, stock) %>%
  summarise(catch = sum(catch), .groups = "drop")
# Exclude OTH fleet:
agg_df = agg_df %>% filter_out(fleet_gr == "OTH")
# Catch x 1000 tons
agg_df = agg_df %>% mutate(catch2 = catch/1000)

# Make plot:
p1 = ggplot(data = agg_df, aes(x = factor(year), y = catch2, fill = factor(seas))) +
  geom_col() +
  scale_fill_brewer(palette = "Set1") +
  xlab(NULL) + ylab("Catch (x1000 tons)") +
  guides(fill = guide_legend(title = "Season:")) +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        strip.background = element_blank()) +
  facet_grid2(stock ~ fleet_gr, scales = "free_y")
ggsave(filename = file.path("figures", "explore_catch.png"), plot = p1, 
       width = 170, height = 130, units = "mm", dpi = 300)

# Make plot:
p2 = ggplot(data = agg_df, aes(x = factor(year), y = catch2, fill = factor(seas))) +
  geom_col(position = "fill") +
  scale_fill_brewer(palette = "Set1") +
  xlab(NULL) + ylab("Catch (%)") +
  scale_y_continuous(
    labels = scales::label_percent(),
    expand = c(0, 0)
  )+
  guides(fill = guide_legend(title = "Season:")) +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        strip.background = element_blank()) +
  facet_grid2(stock ~ fleet_gr, scales = "free_y")
ggsave(filename = file.path("figures", "explore_catch2.png"), plot = p2, 
       width = 170, height = 130, units = "mm", dpi = 300)
