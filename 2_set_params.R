
# Folder where SS3 outputs are saved:
SS3_folder = "C:/Users/gmoron/OneDrive - AZTI/General - MSE_TROPIC_ICCAT/SS3_outputs/Grids3Species"

# -------------------------------------------------------------------------

# Define simulation parameters:
flt_prop_yrs = 2024 # years to get catch-per-fleet and season prop in projection and status-quo annual catch
fad_prop_yrs = 2019 # years to calculate seasonal prop of fleet-specific annual catch
# only applies to FAD (PSLS) fleets 
n_yrs = 10 # number of projection years: 2025, 2026, 2027, ... 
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
tac_vec = c('BET' = 73011, # this is TAC
            'SKJ' = 220000, # this comes from average values from recent years
            'YFT' = 110000) # this is TAC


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
# mod_config = c("BET" = "M0.32_h0.8_PS",
#                "YFT" = "22_ref_case_midM_h08",
#                "SKJ" = "noBuoy_50thGrowth_h0.8")
mod_config = NULL
