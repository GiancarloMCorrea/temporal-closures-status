rm(list = ls())

# Load libraries
require(r4ss)
require(dplyr)
require(ggplot2)
require(tidyr)
source("aux_functions.R")

# Select stock:
stock_name = "YFT"

# Dir path for model grid:
vec_mod = c('BET' = '2025/grid', 'SKJ' = 'ESKJ_SS3_project_detailed', 'YFT' = 'update/grid')

# Path where models are saved:
mod_path = file.path("C:/Use/OneDrive - AZTI/General - MSE_TROPIC_ICCAT/SS3_outputs/Grids3Species", stock_name, 
                     vec_mod[stock_name])
all_mods = list.dirs(path = mod_path, full.names = TRUE, recursive = FALSE)

# Read SS outputs:
i = 1
mymod = SS_output(dir = all_mods[i], verbose = FALSE, printstats = FALSE, warn = FALSE)
mydat = SS_readdat(file = file.path(all_mods[i], 
                                    if(stock_name == "YFT") "_data_YFT_2024.dat" else "data.ss"), 
                   verbose = FALSE)

# Define parameters:
last_yrs = 3 # last N years for status quo and ref point estimation
n_yrs = 10 # number of projection years
n_days_yr = 364 # number of days in a year for the simulation
n_qtrs = 4 # number of quarters (or whatever) in a year
n_days_qtr = n_days_yr/n_qtrs # should be integer
dt = 1/n_days_yr # time step as frac year in proj period

# fleet categories (check data.ss file in each model)
fleet_cat = list("BET" = c(rep("PS", times = 4),
                           rep("BB", times = 5),
                           rep("LL", times = 6),
                           "OTH", "PS",
                           rep("LL", times = 3),
                           rep("OTH", times = 2)),
                 "YFT" = c(rep("PS", times = 4),
                           rep("BB", times = 5),
                           rep("LL", times = 6),
                           rep("OTH", times = 2), "PS", "OTH"),
                 "SKJ" = c(rep("PS", times = 4),
                           rep("BB", times = 5), "LL"))

# Extract base information:
ages = 0:mydat$Nages # fish ages
n_ages = length(ages)
fleet_info = mydat$fleetinfo %>% filter(type == 1)
n_fleets = nrow(fleet_info)
fleet_names = fleet_info %>% pull(fleetname)
names(fleet_names) = fleet_cat[[stock_name]]

# Define annual catch
ann_catch_type = "status-quo" # 'status-quo' or 'msy'

# Define closure parameters:
c_fleet = "all" # closed fleet ('all', 'none', or any category in fleet_cat)
c_qtr = 1 # closed quarter (ignored if c_fleet == 'none'). only one quarter can be closed by now
c_days = c(start = 1, end = 60) # start and end closure day (ignored if c_fleet == 'none')
c_dist_prop = 1 # catch redistribution proportion: 0-1 (ignored if c_fleet == 'none')
c_dist_type = "year" # catch redistribution type: 'quarter' or 'year' (ignored if c_fleet == 'none')

# Add stop to avoid errors:
if(length(c_days['start']:c_days['end']) > n_days_qtr) {
  stop("Number of closed days in a quarter cannot be larger than the total number of days in a quarter.")
}

# Extract growth parameters:
Linf = mymod$parameters["L_at_Amax_Fem_GP_1", "Value"]
K = mymod$parameters["VonBert_K_Fem_GP_1", "Value"]
Rich = if(stock_name == "SKJ") 1 else mymod$parameters["Richards_Fem_GP_1", "Value"]
L1 = mymod$parameters["L_at_Amin_Fem_GP_1", "Value"]
refAge = mymod$Growth_Parameters[1, "A1"]
# Make sure all models use the CV approach: CV ~ f(LAA)
# ATL tropicals do, check!
CV_1 = mymod$parameters["CV_young_Fem_GP_1", "Value"]
CV_A = mymod$parameters["CV_old_Fem_GP_1", "Value"]
# Biology:
bin_breaks = mymod$biology$Len_lo
bin_mids = mymod$biology$Len_mean
n_lenbins = length(bin_breaks)
mat_l50 = mymod$parameters["Mat50%_Fem_GP_1", "Value"] # note that BET used age-based vector in SS3
mat_k = mymod$parameters["Mat_slope_Fem_GP_1", "Value"] # note that BET used age-based vector in SS3
wtatlen = mymod$biology$Wt_F
matatlen = 1/(1 + exp(mat_k*(bin_mids - mat_l50))) # note that BET used age-based vector in SS3
# SR parameters:
R0 = exp(mymod$parameters["SR_LN(R0)", "Value"])
h_par = if(stock_name == "YFT") mymod$parameters["SR_BH_flat_steep", "Value"] else mymod$parameters["SR_BH_steep", "Value"]
SSB0 = mymod$derived_quants$Value[mymod$derived_quants$Label=="SSB_Virgin"]
ann_catch_msy = mymod$derived_quants$Value[mymod$derived_quants$Label=="Dead_Catch_MSY"]
# BH_alpha = (SSB0/R0)*(1-h_par)/(4*h_par) # annual
# BH_beta = (5*h_par-1)/(4*h_par*R0)
# Recruitment prop by season
rec_qtr = mymod$recruitment_dist$recruit_dist$recr_dist_F
names(rec_qtr) = paste0("Q", 1:n_qtrs)

# Extract selectivity-at-length (n_fleets x n_length_bins):
# All tropicals used this, check!
selmat = mymod$sizeselex %>% filter(Yr == mymod$endyr, Factor == "Lsel") %>%
  filter(Fleet %in% 1:n_fleets) %>% arrange(Fleet) %>% select(as.character(bin_mids)) %>% as.matrix

# Get catch per fleet portion annual:
tmp_dat = mymod$catch %>% filter(Yr %in% (mymod$endyr-last_yrs+1):(mymod$endyr)) %>%
  group_by(Fleet, Yr) %>% summarise(Obs = sum(Obs), .groups = "drop") %>% 
  group_by(Fleet) %>% summarise(Obs = mean(Obs)) %>% pull(Obs)
# Status quo annual catch:
ann_catch_sq = sum(tmp_dat)
# Proportion by fleet:
catch_flt_prop = tmp_dat/sum(tmp_dat)

# Get catch per season per fleet portion:
catch_flt_seas_prop = mymod$catch %>% filter(Yr %in% (mymod$endyr-last_yrs+1):(mymod$endyr)) %>%
  group_by(Fleet, Seas) %>% summarise(Obs = mean(Obs), .groups = "drop") %>% 
  pivot_wider(values_from = "Obs", names_from = "Fleet") %>% 
  arrange(Seas) %>% select(as.character(1:n_fleets)) %>% as.matrix
catch_flt_seas_prop = sweep(catch_flt_seas_prop, 2, colSums(catch_flt_seas_prop), FUN = "/")
catch_flt_seas_prop[is.nan(catch_flt_seas_prop)] = 0

# Construct projected catch (tons) matrix: per fleet, quarter, day
# No need to do it year-specific since catch patterns will be the same over years
fleet_proj = array(NA, dim = c(n_fleets, n_qtrs, n_days_qtr),
                   dimnames = list(fleet_names,
                                   paste0("Q", 1:n_qtrs), 
                                   paste0("D", 1:n_days_qtr)) )
# Select starting annual catch:
if(ann_catch_type == 'status-quo') ann_catch = ann_catch_sq
if(ann_catch_type == 'msy') ann_catch = ann_catch_msy

for(f in 1:n_fleets) {
  # Calculate catch per quarter:
  quarter_catch = ann_catch*catch_flt_prop[f]*catch_flt_seas_prop[,f] 
  # Calculate catch per quarter per day
  tmp_mat = matrix(NA, ncol = n_days_qtr, nrow = n_qtrs)
  for(q in 1:n_qtrs) {
    daily_catch = rep(quarter_catch[q]*(1/n_days_qtr), times = n_days_qtr)
    
    if(c_fleet == 'none') { # no closure
      tmp_mat[q,] = daily_catch
    } else { # some type of closure
      
      if(q == c_qtr) { # quarter closed
        if(c_fleet == 'all' | c_fleet == fleet_cat[[stock_name]][f]) { # close all or any fleet
          closed_days = c_days['start']:c_days['end']
          open_days = (1:n_days_qtr)[-closed_days] # open days in quarter
          n_open_days = length(open_days) 
          closed_catch = sum(daily_catch[closed_days]) # aggregated
          daily_catch[c_days['start']:c_days['end']] = 0 # zero catch for closed days
        }
        tmp_mat[q,] = daily_catch
      } else {
        tmp_mat[q,] = daily_catch
      }
      
    } # some type closure cond
  } # quarter loop
  
  # Redistribute closed catch:
  if(c_fleet == 'all' | c_fleet == fleet_cat[[stock_name]][f]) {
    redist_catch = closed_catch * c_dist_prop # proportion of catch that will be redistributed
    if(c_dist_type == 'quarter') tmp_mat[c_qtr, open_days] = tmp_mat[c_qtr, open_days] + redist_catch/n_open_days
    if(c_dist_type == 'year') {
      redist_daily_catch = redist_catch/(n_open_days + (n_qtrs - 1)*n_days_qtr)
      for(q in 1:n_qtrs) {
        if(q == c_qtr) tmp_mat[q, open_days] = tmp_mat[q, open_days] + redist_daily_catch
        else tmp_mat[q, ] = tmp_mat[q, ] + redist_daily_catch
      }
    }
  }
  
  # Save it:
  fleet_proj[f,,] = tmp_mat
  
} # fleet loop

# -------------------------------------------------------------------------
# Derive numbers at age to start projection
# Use mid-values from season 4 in last years of model period and then apply mortality 
# to get N-at-age at the end of the year (i.e., start of next year)
Nmat = mymod$natage %>% filter(`Beg/Mid` == "M", Yr == mymod$endyr, Seas == 4) %>% 
  arrange(Morph) %>% select(as.character(ages)) %>% as.matrix
Mmat = mymod$endgrowth %>% select(Seas, Morph, int_Age, M) %>% 
  filter(Seas == 4) %>% pivot_wider(values_from = "M", names_from = "int_Age") %>% 
  arrange(Morph) %>% select(as.character(ages)) %>% as.matrix
Fmat = mymod$fatage %>% filter(Yr %in% mymod$endyr, Seas == 4) %>% group_by(Morph, Yr) %>%
  summarise_at(as.character(ages), sum) %>% ungroup() %>% arrange(Morph) %>%
  select(as.character(ages)) %>% as.matrix
N_init = Nmat*exp(-(Mmat + Fmat)/8) # half of quarter
# N_init contains number at age at the end of the year per morph (i.e., beginning of next year before recruitment)

# Mean length at age per morph:
# Make them grow half a quarter
Lmat = mymod$endgrowth %>% select(Seas, Morph, int_Age, Len_Mid) %>% 
  filter(Seas == 4) %>% pivot_wider(values_from = "Len_Mid", names_from = "int_Age") %>% 
  arrange(Morph) %>% select(as.character(ages)) %>% as.matrix
Agemat = mymod$endgrowth %>% select(Seas, Morph, int_Age, Real_Age) %>% 
  filter(Seas == 4) %>% pivot_wider(values_from = "Real_Age", names_from = "int_Age") %>% 
  arrange(Morph) %>% select(as.character(ages)) %>% as.matrix

L_init = matrix(NA, nrow = n_qtrs, ncol = n_ages)
for(k in 1:n_qtrs) {
  L_init[k,] = richards_growth(init_LAA = Lmat[k,], agesfrac = Agemat[k,] + 0.125, # Add half quarter to match with mid_len
                               fracyr = 0.125,
                               L1 = L1, K = K, Linf = Linf, 
                               shape = Rich, age_L1 = refAge, fish_sizes = bin_breaks)
}

# SD init (variability lengths at age):
# IMPORTANT: Note that this will produce slightly different values when compared to SS3
# Do not understand how SS3 calculate SD at age for different morphs
SD_init = mymod$endgrowth %>% select(Seas, Morph, int_Age, SD_Beg) %>% 
  filter(Seas == 4) %>% pivot_wider(values_from = "SD_Beg", names_from = "int_Age") %>% 
  arrange(Morph) %>% select(as.character(ages)) %>% as.matrix

# -------------------------------------------------------------------------
all_new_ages = seq(from = 0, to = n_ages, by = 0.25) # pseudo-ages
n_sages = length(all_new_ages)

# -------------------------------------------------------------------------
# Construct matrix to track L and SD (same for every quarter and year):
L_track = array(NA, dim = c(n_days_qtr, n_sages),
                dimnames = list(paste0("D", 1:n_days_qtr),  
                                paste0("A", all_new_ages)) )
SD_track = L_track

# Construct vectors to track M (same for every day, quarter and year):
M_track = rep(NA, times = n_sages)
names(M_track) = paste0("A", all_new_ages)

# -------------------------------------------------------------------------
# L dynamics:

# Fill in first day for L:
for(k in 1:n_ages) { 
  L_track[1,(4*(k-1)+2):(4*(k-1)+5)] = rev(L_init[,k])
}
# Fill in first day and first age for L:
L_track[1,1] = bin_breaks[1] # min len bin

# Now create dynamics for every day in quarter:
# TODO: improve estimation for plus group
for(d in 1:n_days_qtr){
    
  # Calculate next L vector:
  next_l = richards_growth(init_LAA = L_track[d,], 
                           agesfrac = all_new_ages + dt*(d-1), 
                           fracyr = dt,
                           L1 = L1, K = K, Linf = Linf, 
                           shape = Rich, age_L1 = refAge, fish_sizes = bin_breaks)
  # Save it in L array:
  if(d == n_days_qtr) { # stop if last day of quarter
    break
  } else { # move it to next day
    L_track[d+1,] = next_l
  }

}

# -------------------------------------------------------------------------
# M dynamics:
# Note that this is time-invariant, change it if really needed in the future (as function of mean length following Lorenzen)
for(k in 1:n_ages) { 
  M_track[(4*(k-1)+1):(4*(k-1)+4)] = rev(Mmat[,k]) 
}
# Last M value will be the same as previous value:
M_track[length(M_track)] = M_track[length(M_track) - 1] # TODO: improve M value for plus group

# -------------------------------------------------------------------------
# SD dynamics:
for(k in 1:n_ages) { 
  SD_track[1,(4*(k-1)+1):(4*(k-1)+4)] = rev(SD_init[,k]) 
}
# Last M value will be the same as previous value:
SD_track[1,ncol(SD_track)] = SD_track[1,ncol(SD_track) - 1] # TODO: improve SD value for plus group

# Fill values for all days:
pos_ref = which(paste0("A", refAge) == colnames(L_track)) # find col position ref age
Slope = (CV_A - CV_1)/(L_track[1,ncol(L_track)]-L1)
for(d in 2:n_days_qtr){
  for(a in 1:n_sages) {
    if(a <= pos_ref){
      SD_track[d,a] = L_track[d,a]*CV_1
    } else {
      SD_track[d,a] = L_track[d,a]*(CV_1 + Slope*(L_track[d,a] - L1))
    }
  }
}

# -------------------------------------------------------------------------
# Age-length transition matrix construction:
ALK = array(NA, dim = c(n_days_qtr, n_lenbins, n_sages),
            dimnames = list(paste0("D", 1:n_days_qtr),
                            paste0("L", bin_breaks),
                            paste0("A", all_new_ages)))
for(d in 1:n_days_qtr) {
  ALK[d,,] = construct_phi_matrix(lengths = bin_breaks, mLAA = L_track[d,], SDatA = SD_track[d,])
}


# -------------------------------------------------------------------------
# Transform selectivity-at-length to selectivity-at-age:
sel_at_age = array(NA, dim = c(n_fleets, n_days_qtr, n_sages),
                  dimnames = list(fleet_names,
                                  paste0("D", 1:n_days_qtr),
                                  paste0("A", all_new_ages)))

for(f in 1:n_fleets) {
  for(d in 1:n_days_qtr) {
    sel_at_age[f,d,] = t(ALK[d,,]) %*% selmat[f,]
  }
}

# -------------------------------------------------------------------------
# Transform weight-at-length to weight-at-age (population):
wt_at_age = array(NA, dim = c(n_days_qtr, n_sages),
                   dimnames = list(paste0("D", 1:n_days_qtr),
                                   paste0("A", all_new_ages)))

for(d in 1:n_days_qtr) {
  wt_at_age[d,] = t(ALK[d,,]) %*% wtatlen
}

# -------------------------------------------------------------------------
# Transform mat-at-length to mat-at-age (population):
mat_at_age = array(NA, dim = c(n_days_qtr, n_sages),
                  dimnames = list(paste0("D", 1:n_days_qtr),
                                  paste0("A", all_new_ages)))

for(d in 1:n_days_qtr) {
  mat_at_age[d,] = t(ALK[d,,]) %*% matatlen
}

# -------------------------------------------------------------------------
# Transform weight-at-length to weight-at-age (per fleet, to total catch calculation):
wt_at_age_flt = array(NA, dim = c(n_fleets, n_days_qtr, n_sages),
                  dimnames = list(fleet_names,
                                  paste0("D", 1:n_days_qtr),
                                  paste0("A", all_new_ages)))
for(f in 1:n_fleets) {
  for(d in 1:n_days_qtr) {
    for(a in 1:n_sages) {
      wt_at_age_flt[f,d,a] = sum(ALK[d,,a] * selmat[f,] * wtatlen)/sum(ALK[d,,a] * selmat[f,])
    }
  }
}


# -------------------------------------------------------------------------
# Construct array to track N:
N_track = array(NA, dim = c(n_yrs, n_qtrs, n_days_qtr, n_sages),
                dimnames = list(paste0("Y", 1:n_yrs), 
                                paste0("Q", 1:n_qtrs), 
                                paste0("D", 1:n_days_qtr),  
                                paste0("A", all_new_ages)) )

# Initizalize N_track array (first day, quarter, year:
for(k in 1:n_ages) { 
  N_track[1,1,1,(4*(k-1)+2):(4*(k-1)+5)] = rev(N_init[,k])
}
# Calculate SSB at start of quarter:
SSB_start = sum(N_track[1,1,1,] * wt_at_age[1, ] * mat_at_age[1, ], na.rm = TRUE) # note that first age == NA
# Calculate recruitment (rec quarter factor applied) and fill first day and first age in N_track:
N_track[1,1,1,1] = rec_qtr[1] * BH_fun(R0, SSB0, h_par, SSB_start) 


# -------------------------------------------------------------------------
# Start N and F dynamics:

# Create array to track daily F:
F_track = array(NA, dim = c(n_fleets, n_yrs, n_qtrs, n_days_qtr),
                dimnames = list(fleet_names,
                                paste0("Y", 1:n_yrs), 
                                paste0("Q", 1:n_qtrs), 
                                paste0("D", 1:n_days_qtr)) )

# Create array to track predicted Catch:
predC_track = array(0, dim = c(n_fleets, n_yrs, n_qtrs, n_days_qtr),
                   dimnames = list(fleet_names,
                                   paste0("Y", 1:n_yrs), 
                                   paste0("Q", 1:n_qtrs), 
                                   paste0("D", 1:n_days_qtr)) )

for(y in 1:n_yrs) {
  for(q in 1:n_qtrs) {
    for(d in 1:n_days_qtr) {
      
      track_faa = numeric(n_sages)
      for(f in 1:n_fleets) {
        
        sel_f <- sel_at_age[f,d,] # sel at age for fleet
        target_catch <- fleet_proj[f,q,d] # daily catch in tonnes
        N_curr = N_track[y,q,d,] # N at age
        wt_f = wt_at_age_flt[f,d,]
        
        if (target_catch <= 0) {
          F_track[f,y,q,d] = 0 # zero F if zero catch (due to closure or whatever)
        } else { # if positive catch
          f_lo <- 0; f_hi <- 0.1 # daily F, should be small since daily
          for (iter in 1:60) { # find F iteratively
            f_mid <- (f_lo + f_hi) / 2
            F_d   <- f_mid * sel_f   # daily F-at-age (scaled to year)
            Z_d   <- F_d + M_track*dt # daily M and F
            C_est <- sum((F_d / Z_d) * N_curr * (1 - exp(-Z_d)) * wt_f) 
            if (C_est < target_catch) f_lo <- f_mid else f_hi <- f_mid
          }
          F_track[f,y,q,d] <- (f_lo + f_hi) / 2
          predC_track[f,y,q,d] = C_est
        }
        # Aggregate Fs to get track_faa:
        track_faa = track_faa + F_track[f,y,q,d]*sel_f
      } # fleet loop
      
      # Calculate n-at-age for next step:
      next_n = N_track[y,q,d,]*exp(-( track_faa + M_track*dt ))
      if(d == n_days_qtr){  # if last day of quarter
        plus_n = next_n[n_sages] + next_n[n_sages-1] # calculate plus group
        next_n = next_n[-c(n_sages-1, n_sages)] # remove last two ages
        next_n = c(next_n, plus_n) # add plus group
        next_n = c(NA, next_n) # add NA to match dimensions
        SSB_d = sum(next_n * wt_at_age[d, ] * mat_at_age[d, ], na.rm = TRUE) # note that first age == NA
        if(q == n_qtrs) { # use Q1 fraction 
          rec_d = rec_qtr[1] * BH_fun(R0, SSB0, h_par, SSB_d)  # calculate recruitment
          next_n[1] = rec_d # add recruitment
          if(y == n_yrs) {
            break # stop loop
          } else {
            N_track[y+1,1,1,] = next_n # put it in first day first quarter
          }
        } else { # use fraction next quarter
          rec_d = rec_qtr[q+1] * BH_fun(R0, SSB0, h_par, SSB_d)  # calculate recruitment
          next_n[1] = rec_d # add recruitment
          N_track[y,q+1,1,] = next_n # put it in first day
        }
      } else { # same quarter
        N_track[y,q,d+1,] = next_n
      }
      
    } # day loop
    
    cat("Year_", y, "and Quarter_", q, "ready.", "\n")
    
  } # quarter loop
} # year loop


# -------------------------------------------------------------------------
# Extract SSB at every time step:

# Create array :
SSB_track = array(NA, dim = c(n_yrs, n_qtrs, n_days_qtr),
                dimnames = list(paste0("Y", 1:n_yrs), 
                                paste0("Q", 1:n_qtrs),
                                paste0("D", 1:n_days_qtr)) )

for(y in 1:n_yrs) {
  for(q in 1:n_qtrs) {
    for(d in 1:n_days_qtr) {
      SSB_track[y,q,d] = sum(N_track[y,q,d,] * wt_at_age[d, ] * mat_at_age[d, ]) 
    }
  }
}

# -------------------------------------------------------------------------
# Extract R every year/quarter:

# Create array :
R_track = array(NA, dim = c(n_yrs, n_qtrs),
                  dimnames = list(paste0("Y", 1:n_yrs), 
                                  paste0("Q", 1:n_qtrs)) )

for(y in 1:n_yrs) {
  for(q in 1:n_qtrs) {
    R_track[y,q] = N_track[y,q,1,1] # first age, first day of every quarter
  }
}


# -------------------------------------------------------------------------
# Format SSB, R for plotting:

# SSB format:
SSB_df = as.data.frame(as.table(SSB_track))
colnames(SSB_df) = c("Year", "Quarter", "Day", "Value")
SSB_df = SSB_df %>% mutate(Year = as.numeric(gsub(pattern = "Y", replacement = "", Year)),
                           Quarter = as.numeric(gsub(pattern = "Q", replacement = "", Quarter)),
                           Day = as.numeric(gsub(pattern = "D", replacement = "", Day)))
SSB_df = SSB_df %>%
  mutate(Yr = (Year - 1)*n_days_yr + (Quarter - 1)*n_days_qtr + Day) %>% arrange(Yr)

# R format:
R_df = data.frame(Value = as.vector(R_track),
                  Year = rep(1:n_yrs, times = n_qtrs),
                  Quarter = rep(1:n_qtrs, each = n_yrs)) %>% 
  mutate(Yr = Year + (Quarter-1)/n_qtrs) %>% arrange(Yr)

ggplot(data = SSB_df, aes(x = Yr, y = Value)) +
  geom_line()

ggplot(data = R_df, aes(x = Yr, y = Value)) +
  geom_line()
