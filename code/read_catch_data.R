require(readxl)
require(dplyr)

# -------------------------------------------------------------------------
# Read catch data for last years (from last assessment year to 2024)
# Data sent by Ai Kimoto on 27/07/2026
lst_c_yr = 2024 # last year with catch data in Excel sent by Ai
catch_list = list()
catch_list[["BET"]] = read_excel("data/TT_catch_helpGiancarlo_2026July.xlsx", 
                                 range = "C37:G4092") %>% filter(year <= lst_c_yr) %>% # make sure <= 2024
  `colnames<-`(c("Yr", "Seas", "Fleet", "Obs", "SE"))
catch_list[["YFT"]] = read_excel("data/TT_catch_helpGiancarlo_2026July.xlsx", 
                                 range = "J37:N3818") %>% filter(year <= lst_c_yr) %>% # make sure <= 2024
  `colnames<-`(c("Yr", "Seas", "Fleet", "Obs", "SE"))
catch_list[["SKJ"]] = read_excel("data/TT_catch_helpGiancarlo_2026July.xlsx", 
                                 range = "Q37:U1704") %>% filter(year <= lst_c_yr) %>% # make sure <= 2024
  `colnames<-`(c("Yr", "Seas", "Fleet", "Obs", "SE"))
