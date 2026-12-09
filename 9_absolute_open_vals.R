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
juvF_df = readRDS(file.path(dir_output, "juvF_merged.RDS"))

# Read output
MSY_df = readRDS(file.path(dir_output, "MSY_merged.RDS"))

# Read output
Catch_df = readRDS(file.path(dir_output, "predC_merged.RDS"))


# -------------------------------------------------------------------------
# SSB: last year/quarter
plot_df = SSB_df %>% filter(Year == n_yrs, 
                            Quarter == n_qtrs)
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")

# Filter passed:
plot_df = plot_df %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))

# First, create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None")
plot_ssb_open = plot_df1 # saved for later

# Save No closure in table:
tab1 = plot_df1 %>% group_by(stock, ann_catch) %>% 
           summarise(Q50 = format(round(median(Value)), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
                     Q05 = format(round(quantile(Value, probs = 0.05)), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
                     Q95 = format(round(quantile(Value, probs = 0.95)), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
                     .groups = "drop") %>%
           mutate(Variable = "SSB (end of projection)", 
                  "Fleet group" = "-",
                  Quant = paste0(Q50, " (", Q05, " - ", Q95, ")")) %>% 
  select(c("stock", "ann_catch", "Variable", "Fleet group", "Quant"))

# -------------------------------------------------------------------------
# Mean R

# Calculate mean recruitment:
plot_df = R_df %>% group_by(scen, model) %>% 
  summarise(Value = mean(Value), .groups = "drop")
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")

# Filter passed:
plot_df = plot_df %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))

# First, create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None")

# Save No closure in table:
tab2 = plot_df1 %>% group_by(stock, ann_catch) %>% 
  summarise(Q50 = format(round(median(Value)), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
            Q05 = format(round(quantile(Value, probs = 0.05)), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
            Q95 = format(round(quantile(Value, probs = 0.95)), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
            .groups = "drop") %>%
  mutate(Variable = "Average recruitment", 
         "Fleet group" = "-",
         Quant = paste0(Q50, " (", Q05, " - ", Q95, ")")) %>% 
  select(c("stock", "ann_catch", "Variable", "Fleet group", "Quant"))

# -------------------------------------------------------------------------
# SSB_msy and MSY (end of projection)

# Add scenario information:
plot_df = MSY_df %>% left_join(scen_df, by = "scen")

# Filter passed:
plot_df = plot_df %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))

# First, create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None")

tab3 = plot_df1 %>% filter(type == "MSY") %>% group_by(stock, ann_catch) %>% 
  summarise(Q50 = format(round(median(value)), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
            Q05 = format(round(quantile(value, probs = 0.05)), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
            Q95 = format(round(quantile(value, probs = 0.95)), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
            .groups = "drop") %>%
  mutate(Variable = "MSY (end of projection)", 
         "Fleet group" = "-",
         Quant = paste0(Q50, " (", Q05, " - ", Q95, ")")) %>% 
  select(c("stock", "ann_catch", "Variable", "Fleet group", "Quant"))


tab4 = plot_df1 %>% filter(type == "SSB_MSY") %>% group_by(stock, ann_catch) %>% 
  summarise(Q50 = format(round(median(value)), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
            Q05 = format(round(quantile(value, probs = 0.05)), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
            Q95 = format(round(quantile(value, probs = 0.95)), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
            .groups = "drop") %>%
  mutate(Variable = "SSB_MSY (end of projection)", 
         "Fleet group" = "-",
         Quant = paste0(Q50, " (", Q05, " - ", Q95, ")")) %>% 
  select(c("stock", "ann_catch", "Variable", "Fleet group", "Quant"))


# -------------------------------------------------------------------------
# SSB/SSB_msy (end of projection)

# Add scenario information:
plot_df = MSY_df %>% filter(type == "SSB_MSY") %>% left_join(scen_df, by = "scen")

# Filter passed:
plot_df = plot_df %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))

# First, create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None")
plot_df1 = left_join(plot_df1, plot_ssb_open)
plot_df1 = plot_df1 %>% mutate(Value = Value/value) %>% select(-value)

tab5 = plot_df1 %>% group_by(stock, ann_catch) %>% 
  summarise(Q50 = round(median(Value), digits = 2),
            Q05 = round(quantile(Value, probs = 0.05), digits = 2),
            Q95 = round(quantile(Value, probs = 0.95), digits = 2),
            .groups = "drop") %>%
  mutate(Variable = "SSB/SSB_MSY (end of projection)", 
         "Fleet group" = "-",
         Quant = paste0(Q50, " (", Q05, " - ", Q95, ")")) %>% 
  select(c("stock", "ann_catch",  "Variable", "Fleet group", "Quant"))

# -------------------------------------------------------------------------
# F: last year
plot_df = juvF_df %>% filter(Year == n_yrs)
# Add scenario information:
plot_df = plot_df %>% left_join(scen_df, by = "scen")

# Filter passed:
plot_df = plot_df %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))

# First, create data frame for "None" fishery closed:
plot_df1 = plot_df %>% filter(closed_flt == "None")

# Save No closure in table:
tab6 = plot_df1 %>% group_by(stock, ann_catch) %>% 
  summarise(Q50 = format(round(median(Value), digits = 2), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
            Q05 = format(round(quantile(Value, probs = 0.05), digits = 2), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
            Q95 = format(round(quantile(Value, probs = 0.95), digits = 2), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
            .groups = "drop") %>%
  mutate(Variable = "Juvenile F (end of projection)", 
         "Fleet group" = "-",
         Quant = paste0(Q50, " (", Q05, " - ", Q95, ")")) %>% 
  select(c("stock", "ann_catch", "Variable", "Fleet group", "Quant"))
# Remove SKJ:
tab6 = tab6 |> filter(stock != "SKJ")

# -------------------------------------------------------------------------
# Annual Catch (Closed Fleet)
Catch_df = Catch_df %>% left_join(scen_df, by = "scen")
# Filter passed:
Catch_df = Catch_df %>% semi_join(pass_df %>% filter(pass), by = c("model", "stock"))

# Fleet specific:
none_scen = scen_df |> filter(closed_flt == "None") |> pull(scen)
Catch_df1 = Catch_df %>% filter(scen %in% none_scen, 
                                Year == n_yrs,
                                Fleet_Gr %in% c("LL", "PSLS")) %>% 
  group_by(Fleet_Gr, scen, model) %>%
  summarise(Value = sum(Value), .groups = "drop")
# All Fleet:
Catch_df2 = Catch_df %>% filter(scen %in% none_scen, Year == n_yrs) %>% 
  group_by(scen, model) %>%
  summarise(Value = sum(Value), .groups = "drop") %>% mutate(Fleet_Gr = "All")
# Merge:
Catch_merged = bind_rows(Catch_df1, Catch_df2)
Catch_merged = Catch_merged %>% left_join(scen_df, by = "scen")
# Over model configs:
Catch_merged = Catch_merged %>% group_by(stock, ann_catch, Fleet_Gr) %>%
  summarise(Value = round(median(Value)), .groups = "drop")

# Rename fleet labels
Catch_merged = Catch_merged |> mutate(Fleet_Gr = if_else(Fleet_Gr == "All", "All fleets", Fleet_Gr))
Catch_merged = Catch_merged |> mutate(Fleet_Gr = if_else(Fleet_Gr == "PSLS", "dFAD", Fleet_Gr))

# Rename:
tab7 = Catch_merged %>% rename("Fleet group" = Fleet_Gr) %>% 
  mutate(Variable = "Average annual Catch",
         Quant = format(round(Value), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE)) %>% 
  select(c("stock", "ann_catch", "Variable", "Fleet group", "Quant"))

# -------------------------------------------------------------------------
# Annual Catch (excluding PSLS)

# Fleet specific:
Catch_df1 = Catch_df %>% filter(scen %in% none_scen, 
                                Year == n_yrs,
                                Fleet_Gr != c("PSLS")) %>% 
  group_by(scen, model) %>%
  summarise(Value = sum(Value), .groups = "drop")
# Merge:
Catch_merged = Catch_df1 %>% left_join(scen_df, by = "scen")
# Over model configs:
Catch_merged = Catch_merged %>% group_by(stock, ann_catch) %>%
  summarise(Value = round(median(Value)), .groups = "drop")
# Rename:
tab8 = Catch_merged %>% mutate(Variable = "Average annual Catch",
                               "Fleet group" = "All fleets excluding dFAD",
                               Quant = format(round(Value), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE)) %>% 
  select(c("stock", "ann_catch", "Variable", "Fleet group", "Quant"))

# -------------------------------------------------------------------------
# Merge tables:
merged_tab = bind_rows(tab1, tab2, tab3, tab4, tab5, tab6, tab7, tab8)
# Wider:
merged_tab = merged_tab %>% pivot_wider(names_from = "ann_catch", values_from = "Quant")
# Arrange:
merged_tab = merged_tab |> arrange(stock)
# Rename:
merged_tab = merged_tab |> rename(Stock = stock,
                                  "Status-quo" = "status-quo",
                                  TAC = tac)

# Save:
options(knitr.kable.NA = '-')
tab_txt = knitr::kable(merged_tab,
                       align = rep("c", times = 5))
writeLines(tab_txt, "tables/absolute_open_scen.txt")
