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

# -------------------------------------------------------------------------
# Make BET fleet tables:

mydat = SS_readdat(file = "SS_proj/status-quo/BET/M0.26_h0.7_BAI/data.ss", verbose = FALSE)
mytab = data.frame(Fleet = mydat$fleetinfo %>% filter(type == 1) %>% pull(fleetname),
                   Fleet_Group = fleet_cat[["BET"]] )
mytab = mytab %>% mutate(Description = c("Purse seine fishery from 1964 to 1985",
                                         "Purse seine fishery from 1986 to 1990",
                                         "Purse seine fishery targeting free-schools from 1991",
                                         "Purse seine fishery operating on FADs from 1991",
                                         "Ghana purse seine or baitboat fisheries operating on FADs",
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
                                         "Purse seine fishery West Atlantic (USA, Venezuela)",
                                         "Other longline fishery North",
                                         "Other longline fishery Tropical",
                                         "Other longline fishery South",
                                         "Brazil handline fishery",
                                         "Other fisheries"),
                         .after = "Fleet")
# Rename fleet names:
mytab = mytab |> mutate(Fleet_Group = if_else(Fleet_Group == "PSLS", "dFAD", Fleet_Group))
mytab = mytab |> mutate(Fleet_Group = if_else(Fleet_Group == "PSFS", "FSC", Fleet_Group))
colnames(mytab) = c("SS3 Fleet", "Description", "Fleet Group")
tab_txt = knitr::kable(mytab,
                       align = c("c", "c", "c"),)
writeLines(tab_txt, "tables/fleet_table_bet.txt")

# -------------------------------------------------------------------------
# Make SKJ fleet tables:

mydat = SS_readdat(file = "SS_proj/status-quo/SKJ/noBuoy_25thGrowth_h0.7/data.ss_new", verbose = FALSE)
mytab = data.frame(Fleet = mydat$fleetinfo %>% filter(type == 1) %>% pull(fleetname),
                   Fleet_Group = fleet_cat[["SKJ"]] )
mytab = mytab %>% mutate(Description = c("Purse seine fishery from 1964 to 1985",
                                         "Purse seine fishery from 1986 to 1990",
                                         "Purse seine fishery targeting free-schools from 1991",
                                         "Purse seine fishery operating on FADs from 1991",
                                         "Ghana purse seine or baitboat fisheries operating on FADs",
                                         "Baitboat fishery South Dakar",
                                         "Baitboat fishery North Dakar from 1962 to 1980",
                                         "Baitboat fishery North Dakar from 1981",
                                         "Baitboat fishery North Azores",
                                         "Longline fishery"),
                         .after = "Fleet")
# Rename fleet names:
mytab = mytab |> mutate(Fleet_Group = if_else(Fleet_Group == "PSLS", "dFAD", Fleet_Group))
mytab = mytab |> mutate(Fleet_Group = if_else(Fleet_Group == "PSFS", "FSC", Fleet_Group))
colnames(mytab) = c("SS3 Fleet", "Description", "Fleet Group")
tab_txt = knitr::kable(mytab,
                       align = c("c", "c", "c"),)
writeLines(tab_txt, "tables/fleet_table_skj.txt")

# -------------------------------------------------------------------------
# Make YFT fleet tables:

mydat = SS_readdat(file = "SS_proj/status-quo/YFT/22_ref_case_highM_h07/_data_YFT_2024.dat", verbose = FALSE)
mytab = data.frame(Fleet = mydat$fleetinfo %>% filter(type == 1) %>% pull(fleetname),
                   Fleet_Group = fleet_cat[["YFT"]] )
mytab = mytab %>% mutate(Description = c("Purse seine fishery from 1964 to 1985",
                                         "Purse seine fishery from 1986 to 1990",
                                         "Purse seine fishery targeting free-schools from 1991",
                                         "Purse seine fishery operating on FADs from 1991",
                                         "Ghana purse seine or baitboat fisheries operating on FADs",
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
                                         "Purse seine fishery West Atlantic (USA, Venezuela)",
                                         "Other fisheries"),
                         .after = "Fleet")
# Rename fleet names:
mytab = mytab |> mutate(Fleet_Group = if_else(Fleet_Group == "PSLS", "dFAD", Fleet_Group))
mytab = mytab |> mutate(Fleet_Group = if_else(Fleet_Group == "PSFS", "FSC", Fleet_Group))
colnames(mytab) = c("SS3 Fleet", "Description", "Fleet Group")
tab_txt = knitr::kable(mytab,
                       align = c("c", "c", "c"),)
writeLines(tab_txt, "tables/fleet_table_yft.txt")

# -------------------------------------------------------------------------


