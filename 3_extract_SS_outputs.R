# IMPORTANT: This script should only be run ONCE
# It generates the inputs needed for the closure simulations

rm(list = ls())
require(dplyr)
require(r4ss)
require(tidyr)
source("code/aux_functions.R")
source("2_set_params.R") # Read simulation parameters

mod_info = list()
for(s in seq_along(stock_vec)) {
  
  # Select stock name:
  stock_name = stock_vec[s]
  
  # Path where models are saved:
  mod_path = file.path("C:/Use/OneDrive - AZTI/General - MSE_TROPIC_ICCAT/SS3_outputs/Grids3Species", stock_name, 
                       vec_mod[stock_name])
  all_mods = list.dirs(path = mod_path, full.names = TRUE, recursive = FALSE)
  
  # Save model names and index:
  mod_info[[s]] = data.frame(mod_i = 1:length(all_mods),
                              mod_name = basename(all_mods),
                              stock = stock_name)
  
  # Create list to save needed info:
  save_ss_input = list()
  for(m in seq_along(all_mods)) {
    
    # Read SS outputs:
    mymod = SS_output(dir = all_mods[m], verbose = FALSE, printstats = FALSE, warn = FALSE)
    mydat = SS_readdat(file = file.path(all_mods[m], 
                                        if(stock_name == "YFT") "_data_YFT_2024.dat" else "data.ss"), 
                       verbose = FALSE)
    
    # Make a list again:
    save_ss_input[[m]] = list()
    
    # Extract base information:
    save_ss_input[[m]]$mod_name = basename(all_mods[m]) # config name
    save_ss_input[[m]]$ages = 0:mydat$Nages # fish ages
    save_ss_input[[m]]$n_ages = length(save_ss_input[[m]]$ages)
    save_ss_input[[m]]$fleet_info = mydat$fleetinfo %>% filter(type == 1)
    save_ss_input[[m]]$n_fleets = nrow(save_ss_input[[m]]$fleet_info)
    save_ss_input[[m]]$fleet_names = save_ss_input[[m]]$fleet_info %>% pull(fleetname)
    # Extract growth parameters:
    save_ss_input[[m]]$Linf = mymod$parameters["L_at_Amax_Fem_GP_1", "Value"]
    save_ss_input[[m]]$K = mymod$parameters["VonBert_K_Fem_GP_1", "Value"]
    save_ss_input[[m]]$Rich = if(stock_name == "SKJ") 1 else mymod$parameters["Richards_Fem_GP_1", "Value"]
    save_ss_input[[m]]$L1 = mymod$parameters["L_at_Amin_Fem_GP_1", "Value"]
    save_ss_input[[m]]$refAge = mymod$Growth_Parameters[1, "A1"]
    # Make sure all models use the CV approach: CV ~ f(LAA)
    # ATL tropicals do, check!
    save_ss_input[[m]]$CV_1 = mymod$parameters["CV_young_Fem_GP_1", "Value"]
    save_ss_input[[m]]$CV_A = mymod$parameters["CV_old_Fem_GP_1", "Value"]
    # Biology:
    save_ss_input[[m]]$bin_breaks = mymod$biology$Len_lo
    save_ss_input[[m]]$bin_mids = mymod$biology$Len_mean
    save_ss_input[[m]]$n_lenbins = length(save_ss_input[[m]]$bin_breaks)
    save_ss_input[[m]]$mat_l50 = mymod$parameters["Mat50%_Fem_GP_1", "Value"] # note that BET used age-based vector in SS3
    save_ss_input[[m]]$mat_k = mymod$parameters["Mat_slope_Fem_GP_1", "Value"] # note that BET used age-based vector in SS3
    save_ss_input[[m]]$wtatlen = mymod$biology$Wt_F
    save_ss_input[[m]]$matatlen = 1/(1 + exp(save_ss_input[[m]]$mat_k*(save_ss_input[[m]]$bin_mids - save_ss_input[[m]]$mat_l50))) # note that BET used age-based vector in SS3
    # SR parameters:
    save_ss_input[[m]]$R0 = exp(mymod$parameters["SR_LN(R0)", "Value"])
    save_ss_input[[m]]$h_par = if(stock_name == "YFT") mymod$parameters["SR_BH_flat_steep", "Value"] else mymod$parameters["SR_BH_steep", "Value"]
    save_ss_input[[m]]$SSB0 = mymod$derived_quants$Value[mymod$derived_quants$Label=="SSB_Virgin"]
    save_ss_input[[m]]$MSY = mymod$derived_quants$Value[mymod$derived_quants$Label=="Dead_Catch_MSY"]
    save_ss_input[[m]]$SSB_MSY = mymod$derived_quants$Value[mymod$derived_quants$Label=="SSB_MSY"]
    # Recruitment prop by season
    save_ss_input[[m]]$rec_qtr = mymod$recruitment_dist$recruit_dist$recr_dist_F
    # Recruitment rescaling factor:
    if(rescale_rec[stock_name]) {
      dev_rec = mymod$recruit %>% filter(era == "Main") %>% arrange(Yr) %>% pull(dev)
      save_ss_input[[m]]$rec_factor = mean(exp(tail(dev_rec, n = Nyrs_rec)))
    } else {
      save_ss_input[[m]]$rec_factor = 1 # for YFT and BET
    }
    
    # Extract selectivity-at-length (n_fleets x n_length_bins):
    # All tropicals used this, check!
    save_ss_input[[m]]$selmat = mymod$sizeselex %>% filter(Yr == mymod$endyr, Factor == "Lsel") %>%
      filter(Fleet %in% 1:save_ss_input[[m]]$n_fleets) %>% arrange(Fleet) %>% 
      select(as.character(save_ss_input[[m]]$bin_mids)) %>% as.matrix
    
    # Get catch per fleet portion annual:
    tmp_dat = mymod$catch %>% filter(Yr %in% (mymod$endyr-last_yrs+1):(mymod$endyr)) %>%
      group_by(Fleet, Yr) %>% summarise(Obs = sum(Obs), .groups = "drop") %>% 
      group_by(Fleet) %>% summarise(Obs = mean(Obs)) %>% pull(Obs)
    # Status quo annual catch:
    save_ss_input[[m]]$ann_catch_sq = sum(tmp_dat)
    # Proportion by fleet:
    save_ss_input[[m]]$catch_flt_prop = tmp_dat/sum(tmp_dat)
    
    # Get catch per season per fleet portion:
    catch_flt_seas_prop = mymod$catch %>% filter(Yr %in% seas_prop_yrs) %>%
      group_by(Fleet, Seas) %>% summarise(Obs = mean(Obs), .groups = "drop") %>% 
      pivot_wider(values_from = "Obs", names_from = "Fleet") %>% 
      arrange(Seas) %>% select(as.character(1:save_ss_input[[m]]$n_fleets)) %>% as.matrix
    catch_flt_seas_prop = sweep(catch_flt_seas_prop, 2, colSums(catch_flt_seas_prop), FUN = "/")
    catch_flt_seas_prop[is.nan(catch_flt_seas_prop)] = 0
    save_ss_input[[m]]$catch_flt_seas_prop = catch_flt_seas_prop
    
    # Extract quantities last day of last model year:
    # Derive numbers at age to start projection
    # Use mid-values from season 4 in last years of model period and then apply mortality 
    # to get N-at-age at the end of the year (i.e., start of next year)
    Nmat = mymod$natage %>% filter(`Beg/Mid` == "M", Yr == mymod$endyr, Seas == 4) %>% 
      arrange(Morph) %>% select(as.character(save_ss_input[[m]]$ages)) %>% as.matrix
    Mmat = mymod$endgrowth %>% select(Seas, Morph, int_Age, M) %>% 
      filter(Seas == 4) %>% pivot_wider(values_from = "M", names_from = "int_Age") %>% 
      arrange(Morph) %>% select(as.character(save_ss_input[[m]]$ages)) %>% as.matrix
    Fmat = mymod$fatage %>% filter(Yr %in% mymod$endyr, Seas == 4) %>% group_by(Morph, Yr) %>%
      summarise_at(as.character(save_ss_input[[m]]$ages), sum) %>% ungroup() %>% arrange(Morph) %>%
      select(as.character(save_ss_input[[m]]$ages)) %>% as.matrix
    N_init = Nmat*exp(-(Mmat + Fmat)/8) # half of quarter
    save_ss_input[[m]]$N_init = N_init
      
    # Mean length at age per morph:
    # Make them grow half a quarter
    Lmat = mymod$endgrowth %>% select(Seas, Morph, int_Age, Len_Mid) %>% 
      filter(Seas == 4) %>% pivot_wider(values_from = "Len_Mid", names_from = "int_Age") %>% 
      arrange(Morph) %>% select(as.character(save_ss_input[[m]]$ages)) %>% as.matrix
    Agemat = mymod$endgrowth %>% select(Seas, Morph, int_Age, Real_Age) %>% 
      filter(Seas == 4) %>% pivot_wider(values_from = "Real_Age", names_from = "int_Age") %>% 
      arrange(Morph) %>% select(as.character(save_ss_input[[m]]$ages)) %>% as.matrix
    
    L_init = matrix(NA, nrow = n_qtrs, ncol = save_ss_input[[m]]$n_ages)
    for(k in 1:n_qtrs) {
      L_init[k,] = richards_growth(init_LAA = Lmat[k,], agesfrac = Agemat[k,] + 0.125, # Add half quarter to match with mid_len
                                   fracyr = 0.125,
                                   L1 = save_ss_input[[m]]$L1, K = save_ss_input[[m]]$K, 
                                   Linf = save_ss_input[[m]]$Linf, shape = save_ss_input[[m]]$Rich, 
                                   age_L1 = save_ss_input[[m]]$refAge, fish_sizes = save_ss_input[[m]]$bin_breaks)
    }

    # SD init (variability lengths at age):
    # IMPORTANT: Note that this will produce slightly different values when compared to SS3
    # Do not understand how SS3 calculate SD at age for different morphs
    SD_init = mymod$endgrowth %>% select(Seas, Morph, int_Age, SD_Beg) %>% 
      filter(Seas == 4) %>% pivot_wider(values_from = "SD_Beg", names_from = "int_Age") %>% 
      arrange(Morph) %>% select(as.character(save_ss_input[[m]]$ages)) %>% as.matrix

    # Now create some track objects since they do not depend on closure scenario:
    save_ss_input[[m]]$all_new_ages = seq(from = 0, to = save_ss_input[[m]]$n_ages, by = 0.25) # pseudo-ages
    save_ss_input[[m]]$n_sages = length(save_ss_input[[m]]$all_new_ages)
    
    # -------------------------------------------------------------------------
    # Construct matrix to track L and SD (same for every quarter and year):
    L_track = array(NA, dim = c(n_days_qtr, save_ss_input[[m]]$n_sages),
                    dimnames = list(paste0("D", 1:n_days_qtr),  
                                    paste0("A", save_ss_input[[m]]$all_new_ages)) )
    SD_track = L_track
    
    # Construct matrix to track M (same for every day within quarter):
    M_track = array(NA, dim = c(n_qtrs, save_ss_input[[m]]$n_sages),
                    dimnames = list(paste0("Q", 1:n_qtrs),  
                                    paste0("A", save_ss_input[[m]]$all_new_ages)) )

    # -------------------------------------------------------------------------
    # L dynamics:
    
    # Fill in first day for L:
    for(k in 1:save_ss_input[[m]]$n_ages) { 
      L_track[1,(4*(k-1)+2):(4*(k-1)+5)] = rev(L_init[,k])
    }
    # Fill in first day and first age for L:
    L_track[1,1] = save_ss_input[[m]]$bin_breaks[1] # min len bin
    
    # Now create dynamics for every day in quarter:
    # TODO: improve estimation for plus group
    for(d in 1:n_days_qtr){
      
      # Calculate next L vector:
      next_l = richards_growth(init_LAA = L_track[d,], 
                               agesfrac = save_ss_input[[m]]$all_new_ages + dt*(d-1), 
                               fracyr = dt,
                               L1 = save_ss_input[[m]]$L1, K = save_ss_input[[m]]$K, 
                               Linf = save_ss_input[[m]]$Linf, shape = save_ss_input[[m]]$Rich, 
                               age_L1 = save_ss_input[[m]]$refAge, fish_sizes = save_ss_input[[m]]$bin_breaks)
      # Save it in L array:
      if(d == n_days_qtr) { # stop if last day of quarter
        break
      } else { # move it to next day
        L_track[d+1,] = next_l
      }
      
    }
    
    # -------------------------------------------------------------------------
    # M dynamics:
    # Note that this changes by quarter (not sure why)
    for(k in 1:(length(save_ss_input[[m]]$all_new_ages) - 1)) {
      this_age = save_ss_input[[m]]$all_new_ages[k]
      age_M = mymod$endgrowth %>% filter(Real_Age == this_age) %>% arrange(Seas)
      if(this_age == 0) { # M is constant for age == 0
        M_track[,k] = age_M %>% slice(1) %>% pull(M)
      } else {
        if(this_age <= mydat$Nages) M_track[,k] = age_M %>% pull(M)
        else M_track[,k] = age_M %>% slice(1) %>% pull(M) # same for older ages > plusgroup
      }
    }
    # Last M value will be the same as previous value:
    M_track[,ncol(M_track)] = M_track[,(ncol(M_track) - 1)] # TODO: improve M value for plus group
    
    # -------------------------------------------------------------------------
    # SD dynamics:
    for(k in 1:save_ss_input[[m]]$n_ages) { 
      SD_track[1,(4*(k-1)+1):(4*(k-1)+4)] = rev(SD_init[,k]) 
    }
    # Last M value will be the same as previous value:
    SD_track[1,ncol(SD_track)] = SD_track[1,ncol(SD_track) - 1] # TODO: improve SD value for plus group
    
    # Fill values for all days:
    pos_ref = which(paste0("A", save_ss_input[[m]]$refAge) == colnames(L_track)) # find col position ref age
    Slope = (save_ss_input[[m]]$CV_A - save_ss_input[[m]]$CV_1)/(L_track[1,ncol(L_track)]-save_ss_input[[m]]$L1)
    for(d in 2:n_days_qtr){
      for(a in 1:save_ss_input[[m]]$n_sages) {
        if(a <= pos_ref){
          SD_track[d,a] = L_track[d,a]*save_ss_input[[m]]$CV_1
        } else {
          SD_track[d,a] = L_track[d,a]*(save_ss_input[[m]]$CV_1 + Slope*(L_track[d,a] - save_ss_input[[m]]$L1))
        }
      }
    }
    
    # -------------------------------------------------------------------------
    # Age-length transition matrix construction:
    ALK = array(NA, dim = c(n_days_qtr, save_ss_input[[m]]$n_lenbins, save_ss_input[[m]]$n_sages),
                dimnames = list(paste0("D", 1:n_days_qtr),
                                paste0("L", save_ss_input[[m]]$bin_breaks),
                                paste0("A", save_ss_input[[m]]$all_new_ages)))
    for(d in 1:n_days_qtr) {
      ALK[d,,] = construct_phi_matrix(lengths = save_ss_input[[m]]$bin_breaks, 
                                      mLAA = L_track[d,], 
                                      SDatA = SD_track[d,])
    }
    
    
    # -------------------------------------------------------------------------
    # Transform selectivity-at-length to selectivity-at-age:
    sel_at_age = array(NA, dim = c(save_ss_input[[m]]$n_fleets, n_days_qtr, save_ss_input[[m]]$n_sages),
                       dimnames = list(save_ss_input[[m]]$fleet_names,
                                       paste0("D", 1:n_days_qtr),
                                       paste0("A", save_ss_input[[m]]$all_new_ages)))
    
    for(f in 1:save_ss_input[[m]]$n_fleets) {
      for(d in 1:n_days_qtr) {
        sel_at_age[f,d,] = t(ALK[d,,]) %*% save_ss_input[[m]]$selmat[f,]
      }
    }
    
    # -------------------------------------------------------------------------
    # Transform weight-at-length to weight-at-age (population):
    wt_at_age = array(NA, dim = c(n_days_qtr, save_ss_input[[m]]$n_sages),
                      dimnames = list(paste0("D", 1:n_days_qtr),
                                      paste0("A", save_ss_input[[m]]$all_new_ages)))
    
    for(d in 1:n_days_qtr) {
      wt_at_age[d,] = t(ALK[d,,]) %*% save_ss_input[[m]]$wtatlen
    }
    
    # -------------------------------------------------------------------------
    # Get fecundity at age for SSB calculation:
    fec_at_age = array(NA, dim = c(n_days_qtr, save_ss_input[[m]]$n_sages),
                      dimnames = list(paste0("D", 1:n_days_qtr),
                                      paste0("A", save_ss_input[[m]]$all_new_ages)))
    
    for(d in 1:n_days_qtr) {
      fec_at_age[d,] = t(ALK[d,,]) %*% (save_ss_input[[m]]$wtatlen * save_ss_input[[m]]$matatlen)
    }
    
    # -------------------------------------------------------------------------
    # Transform mat-at-length to mat-at-age (population):
    mat_at_age = array(NA, dim = c(n_days_qtr, save_ss_input[[m]]$n_sages),
                       dimnames = list(paste0("D", 1:n_days_qtr),
                                       paste0("A", save_ss_input[[m]]$all_new_ages)))
    
    for(d in 1:n_days_qtr) {
      mat_at_age[d,] = t(ALK[d,,]) %*% save_ss_input[[m]]$matatlen
    }
    
    # -------------------------------------------------------------------------
    # Transform weight-at-length to weight-at-age (per fleet, to total catch calculation):
    wt_at_age_flt = array(NA, dim = c(save_ss_input[[m]]$n_fleets, n_days_qtr, save_ss_input[[m]]$n_sages),
                          dimnames = list(save_ss_input[[m]]$fleet_names,
                                          paste0("D", 1:n_days_qtr),
                                          paste0("A", save_ss_input[[m]]$all_new_ages)))
    for(f in 1:save_ss_input[[m]]$n_fleets) {
      for(d in 1:n_days_qtr) {
        for(a in 1:save_ss_input[[m]]$n_sages) {
          wt_at_age_flt[f,d,a] = sum(ALK[d,,a] * save_ss_input[[m]]$selmat[f,] * save_ss_input[[m]]$wtatlen)/sum(ALK[d,,a] * save_ss_input[[m]]$selmat[f,])
        }
      }
    }
    
    # Save relevant objects:
    save_ss_input[[m]]$L_track = L_track
    save_ss_input[[m]]$SD_track = SD_track
    save_ss_input[[m]]$M_track = M_track
    save_ss_input[[m]]$ALK = ALK
    save_ss_input[[m]]$sel_at_age = sel_at_age
    save_ss_input[[m]]$wt_at_age = wt_at_age
    save_ss_input[[m]]$fec_at_age = fec_at_age
    save_ss_input[[m]]$mat_at_age = mat_at_age
    save_ss_input[[m]]$wt_at_age_flt = wt_at_age_flt
    
    # Progress indicator:
    cat(stock_name, "Model", save_ss_input[[m]]$mod_name, "(", m, "out of", length(all_mods), ") done.", "\n")
    
  }

  # Save object with SS inputs for simulation:
  save(save_ss_input, file = file.path("inputs", paste0("SS_input_", stock_name, ".RData")))
  
}

# Save model name info:
write.csv(bind_rows(mod_info), file = file.path("inputs", "model_info.csv"), row.names = FALSE)
