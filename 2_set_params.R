
# Folder where SS3 outputs are saved:
SS3_folder = "C:/Users/gmoron/OneDrive - AZTI/General - MSE_TROPIC_ICCAT/SS3_outputs/Grids3Species"

# -------------------------------------------------------------------------

# Define simulation parameters:
flt_prop_yrs = 2019 # years to get catch-per-fleet and season prop in projection (other than PSLS)
fad_prop_yrs = 2019 # years to calculate seasonal prop of fleet-specific annual catch
# only applies to FAD (PSLS) fleets 
n_yrs = 10 # number of projection years: 2026, 2027, ... 
n_days_yr = 364 # number of days in a year for the simulation
n_qtrs = 4 # number of quarters (or whatever) in a year
n_days_qtr = n_days_yr/n_qtrs # should be integer
dt = 1/n_days_yr # time step as frac year in proj period
# IMPORTANT: selex pattern always come from last assessment year

# -------------------------------------------------------------------------
lst_c_yr = 2025 # last year with observed annual catch, projections start in 2026
# 2024 is last year with catch data fleet/season in Excel sent by Ai

# Observed annual catches for 2025 (aggregated), used same catch pattern as in 2024
# eventually, the data sent by Ai will be updated up to 2025 and this will not be needed
c2025_vec = list('BET' = 51042, 
                 'SKJ' = 237859, 
                 'YFT' = 109526)

# -------------------------------------------------------------------------

# All stocks:
stock_vec = c("BET", "SKJ", "YFT")
# Dir path for model grid:
vec_mod = c('BET' = '2025/grid', 
            'SKJ' = 'ESKJ_SS3_project_detailed', 
            'YFT' = 'update/grid')

# TAC vector for projections:
tac_vec = list('BET' = data.frame(Yr = (lst_c_yr + 1):(lst_c_yr + n_yrs),
                               Catch = c(73011, rep(85000, times = n_yrs - 1)) ), 
                'SKJ' = NULL, # Note that this is not used in sims, but needed
                'YFT' = data.frame(Yr = (lst_c_yr + 1):(lst_c_yr + n_yrs),
                                   Catch = 110000 )
               )
# Status-quo vector for projections (average 2023-2025):
sq_vec = list('BET' = data.frame(Yr = (lst_c_yr + 1):(lst_c_yr + n_yrs),
                                 Catch = 55000 ), 
               'SKJ' = data.frame(Yr = (lst_c_yr + 1):(lst_c_yr + n_yrs),
                                  Catch = 212800 ), 
               'YFT' = data.frame(Yr = (lst_c_yr + 1):(lst_c_yr + n_yrs),
                                  Catch = 130000 ))


# -------------------------------------------------------------------------
# Range of ages to calculate juvenile mortality (apply for all species):
juv_ages = as.character(seq(from = 0.25, to = 1.5, by = 0.25))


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

# -------------------------------------------------------------------------
# Parameters to save plots:
width_mm = 190
res = 300
fig_file = "png"
