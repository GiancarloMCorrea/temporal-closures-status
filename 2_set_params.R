library(readxl)
library(dplyr)

# Define simulation parameters:

flt_prop_yrs = 2024 # years to get catch-per-fleet prop in projection and status-quo annual catch, 
# considering 2024 and before
seas_prop_yrs = 2019 # years to calculate seasonal prop of fleet-specific annual catch, make sure all stocks have these years
n_yrs = 10 # number of projection years after 2024: 2025, 2026, 2027, ... 
n_days_yr = 364 # number of days in a year for the simulation
n_qtrs = 4 # number of quarters (or whatever) in a year
n_days_qtr = n_days_yr/n_qtrs # should be integer
dt = 1/n_days_yr # time step as frac year in proj period
# IMPORTANT: selex pattern always come from last assessment year

# All stocks:
stock_vec = c("BET", "SKJ", "YFT")
# Dir path for model grid:
vec_mod = c('BET' = '2025/grid', 
            'SKJ' = 'ESKJ_SS3_project_detailed', 
            'YFT' = 'update/grid')
# TAC vector for projections:
tac_vec = c('BET' = 73000, # this is TAC
            'SKJ' = 170000, # this is recommendation. the value should be 220,000, but it crashes the stock when recruitment is not rescaled
            'YFT' = 125000) # this is recommendation


# -------------------------------------------------------------------------

# Recruitment rescaling?
# IMPORTANT: if using rescaling for SKJ, it will cause larger recruitment in the last model year,
# and validation may not match. leave all FALSE for now.
rescale_rec = c('BET' = FALSE, 'SKJ' = FALSE, 'YFT' = FALSE)
# Last N years for recruitment rescaling (main era):
Nyrs_rec = 10


# -------------------------------------------------------------------------

# fleet categories (check data.ss file in each model)
fleet_cat = list("BET" = c(rep("PS", times = 2),
                           "PSFS", "PSLS", "PSLS",
                           rep("BB", times = 4),
                           rep("LL", times = 6),
                           "OTH", 
                           "OTH", # This is PS_West
                           rep("LL", times = 3),
                           rep("OTH", times = 2)),
                 "YFT" = c(rep("PS", times = 2),
                           "PSFS", "PSLS", "PSLS",
                           rep("BB", times = 4),
                           rep("LL", times = 6),
                           rep("OTH", times = 2), 
                           "OTH", # This is PS_West
                           "OTH"),
                 "SKJ" = c(rep("PS", times = 2),
                           "PSFS", "PSLS", "PSLS",
                           rep("BB", times = 4), "LL"))


# -------------------------------------------------------------------------
# Select model config to run per stock (NULL if all configs will be run):
mod_config = c("BET" = "M0.32_h0.8_PS",
               "YFT" = "22_ref_case_midM_h08",
               "SKJ" = "noBuoy_50thGrowth_h0.8")
# mod_config = NULL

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
