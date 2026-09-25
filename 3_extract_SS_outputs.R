# IMPORTANT: This script should only be run ONCE
# It generates the inputs needed for the closure simulations

rm(list = ls())
require(dplyr)
require(r4ss)
require(tidyr)
source("code/aux_functions.R")
source("code/read_catch_data.R")
source("2_set_params.R") # Read simulation parameters

mod_info = list()
for(s in seq_along(stock_vec)) {
  
  # Select stock name:
  stock_name = stock_vec[s]
  
  # Create folder to save inputs:
  dir.create(file.path("inputs", stock_name), showWarnings = FALSE)
  
  # Path where models are saved:
  mod_path = file.path("C:/Use/OneDrive - AZTI/General - MSE_TROPIC_ICCAT/SS3_outputs/Grids3Species", stock_name, 
                       vec_mod[stock_name])
  all_mods = list.dirs(path = mod_path, full.names = TRUE, recursive = FALSE)
  
  # Save model names and index:
  mod_info[[s]] = data.frame(mod_i = 1:length(all_mods),
                              mod_name = basename(all_mods),
                              stock = stock_name)
  
  # Loop over model configs
  for(m in seq_along(all_mods)) {
    
    # Create folder to save inputs:
    dir.create(file.path("inputs", stock_name, basename(all_mods[m])), showWarnings = FALSE)
    
    # Read SS outputs:
    mymod = SS_output(dir = all_mods[m], verbose = FALSE, printstats = FALSE, warn = FALSE)
    mydat = SS_readdat(file = file.path(all_mods[m], 
                                        if(stock_name == "YFT") "_data_YFT_2024.dat" else "data.ss"), 
                       verbose = FALSE)
    myctl = SS_readctl(file = file.path(all_mods[m], 
                                        if(stock_name == "YFT") "_control_YFT_2024.ctl" else "control.ss"), 
                       datlist = mydat,
                       verbose = FALSE)
    
    # Object to save inputs:
    save_ss_input = list()
    
    # Extract base information:
    save_ss_input$mod_name = basename(all_mods[m]) # config name
    save_ss_input$ages = 0:mydat$Nages # fish ages
    save_ss_input$n_ages = length(save_ss_input$ages)
    save_ss_input$fleet_info = mydat$fleetinfo %>% filter(type == 1)
    save_ss_input$n_fleets = nrow(save_ss_input$fleet_info)
    save_ss_input$fleet_names = save_ss_input$fleet_info %>% pull(fleetname)
    # Extract growth parameters:
    save_ss_input$Linf = mymod$parameters["L_at_Amax_Fem_GP_1", "Value"]
    save_ss_input$K = mymod$parameters["VonBert_K_Fem_GP_1", "Value"]
    save_ss_input$Rich = if(stock_name == "SKJ") 1 else mymod$parameters["Richards_Fem_GP_1", "Value"]
    save_ss_input$L1 = mymod$parameters["L_at_Amin_Fem_GP_1", "Value"]
    save_ss_input$refAge = mymod$Growth_Parameters[1, "A1"]
    # Make sure all models use the CV approach: CV ~ f(LAA)
    # ATL tropicals do, check!
    save_ss_input$CV_1 = mymod$parameters["CV_young_Fem_GP_1", "Value"]
    save_ss_input$CV_A = mymod$parameters["CV_old_Fem_GP_1", "Value"]
    # Natural mortality (for daily M modelling):
    save_ss_input$M_par = mymod$parameters[grep(pattern = "NatM_", x = mymod$parameters$Label), "Value"]
    save_ss_input$M_type = myctl$natM_type
    save_ss_input$M_ages = if(save_ss_input$M_type == 6) c(myctl$Lorenzen_minage, myctl$Lorenzen_maxage) else myctl$Lorenzen_refage
    # Biology:
    save_ss_input$bin_breaks = mymod$biology$Len_lo
    save_ss_input$bin_mids = mymod$biology$Len_mean
    save_ss_input$n_lenbins = length(save_ss_input$bin_breaks)
    save_ss_input$mat_l50 = mymod$parameters["Mat50%_Fem_GP_1", "Value"] # note that BET used age-based vector in SS3
    save_ss_input$mat_k = mymod$parameters["Mat_slope_Fem_GP_1", "Value"] # note that BET used age-based vector in SS3
    save_ss_input$wtatlen = mymod$biology$Wt_F
    save_ss_input$matatlen = 1/(1 + exp(save_ss_input$mat_k*(save_ss_input$bin_mids - save_ss_input$mat_l50))) # note that BET used age-based vector in SS3
    # SR parameters:
    save_ss_input$R0 = exp(mymod$parameters["SR_LN(R0)", "Value"])
    save_ss_input$h_par = if(stock_name == "YFT") mymod$parameters["SR_BH_flat_steep", "Value"] else mymod$parameters["SR_BH_steep", "Value"]
    save_ss_input$SSB0 = mymod$derived_quants$Value[mymod$derived_quants$Label=="SSB_Virgin"]
    save_ss_input$MSY = mymod$derived_quants$Value[mymod$derived_quants$Label=="Dead_Catch_MSY"]
    save_ss_input$SSB_MSY = mymod$derived_quants$Value[mymod$derived_quants$Label=="SSB_MSY"]
    # Recruitment prop by season
    save_ss_input$rec_qtr = mymod$recruitment_dist$recruit_dist$recr_dist_F
    # Recruitment rescaling factor:
    if(rescale_rec[stock_name]) {
      dev_rec = mymod$recruit %>% filter(era == "Main") %>% arrange(Yr) %>% pull(dev)
      save_ss_input$rec_factor = mean(exp(tail(dev_rec, n = Nyrs_rec)))
    } else {
      save_ss_input$rec_factor = 1 # for YFT and BET
    }
    
    # Extract selectivity-at-length (n_fleets x n_length_bins):
    # All tropicals used this, check!
    save_ss_input$selmat = mymod$sizeselex %>% filter(Yr == mymod$endyr, Factor == "Lsel") %>%
      filter(Fleet %in% 1:save_ss_input$n_fleets) %>% arrange(Fleet) %>% 
      select(as.character(save_ss_input$bin_mids)) %>% as.matrix
    
    # Get catch per fleet portion annual:
    catch_df = bind_rows(mymod$catch,
                         catch_list[[stock_name]] %>% filter(Yr > mymod$endyr))
    tmp_dat = catch_df %>% filter(Yr %in% flt_prop_yrs) %>%
      group_by(Fleet, Yr) %>% summarise(Obs = sum(Obs), .groups = "drop") %>% 
      group_by(Fleet) %>% summarise(Obs = mean(Obs)) 
    # Make sure all fleets are included:
    tmp_dat = left_join(data.frame(Fleet = 1:mymod$nfishfleets), tmp_dat, by = "Fleet") %>% 
      mutate(Obs = if_else(is.na(Obs), 0, Obs)) %>% arrange(Fleet)
    tmp_vec = tmp_dat %>% pull(Obs)
    # Status quo annual catch:
    save_ss_input$ann_catch_sq = sum(tmp_vec)
    # Proportion by fleet:
    save_ss_input$catch_flt_prop = tmp_vec/sum(tmp_vec)
    
    # Get catch per season per fleet portion:
    tmp_dat = catch_df %>% filter(Yr %in% flt_prop_yrs) %>%
      group_by(Fleet, Seas) %>% summarise(Obs = mean(Obs), .groups = "drop")
    tmp_dat = left_join(expand_grid(Fleet = 1:mymod$nfishfleets, Seas = 1:mymod$nseasons), tmp_dat, by = c("Fleet", "Seas")) %>% 
      mutate(Obs = if_else(is.na(Obs), 0, Obs)) %>% arrange(Fleet)
    catch_flt_seas_prop = tmp_dat %>% 
      pivot_wider(values_from = "Obs", names_from = "Fleet") %>% 
      arrange(Seas) %>% select(as.character(1:save_ss_input$n_fleets)) %>% as.matrix
    catch_flt_seas_prop = sweep(catch_flt_seas_prop, 2, colSums(catch_flt_seas_prop), FUN = "/")
    catch_flt_seas_prop[is.nan(catch_flt_seas_prop)] = 0
    
    # Now replace seasonal prop for FAD fleets only:
    tmp_dat2 = catch_df %>% filter(Yr %in% fad_prop_yrs) %>%
      group_by(Fleet, Seas) %>% summarise(Obs = mean(Obs), .groups = "drop")
    tmp_dat2 = left_join(expand_grid(Fleet = 1:mymod$nfishfleets, Seas = 1:mymod$nseasons), tmp_dat2, by = c("Fleet", "Seas")) %>% 
      mutate(Obs = if_else(is.na(Obs), 0, Obs)) %>% arrange(Fleet)
    fad_seas_prop = tmp_dat2 %>% 
      pivot_wider(values_from = "Obs", names_from = "Fleet") %>% 
      arrange(Seas) %>% select(as.character(1:save_ss_input$n_fleets)) %>% as.matrix
    fad_seas_prop = sweep(fad_seas_prop, 2, colSums(fad_seas_prop), FUN = "/")
    fad_seas_prop[is.nan(fad_seas_prop)] = 0
    flt_col_pos = which(fleet_cat[[stock_name]] %in% "PSLS")
    # Now replace:
    catch_flt_seas_prop[,flt_col_pos] = fad_seas_prop[,flt_col_pos]
    
    # Save seasonal catch prop:
    save_ss_input$catch_flt_seas_prop = catch_flt_seas_prop
    
    # -------------------------------------------------------------------------
    # Derive quantities used for MSY estimation:
    N_fleets = save_ss_input$n_fleets
    N_seas = n_qtrs
    N_morph = n_qtrs
    N_ages = save_ss_input$n_ages
    agePlus = max(save_ss_input$ages)
      
    # Weight-at-age for fleets (use last year):
    wt_dat = mymod$wtatage %>% filter(year %in% mymod$endyr, fleet %in% 1:N_fleets)
    wtatage_flt = array(NA, dim = c(N_fleets, N_seas, N_morph, N_ages))
    for(i in 1:N_seas) {
      for(j in 1:N_morph) {
        wtatage_flt[,i,j,] = wt_dat %>% filter(seas == i, birthseas == j) %>% arrange(fleet) %>% 
          select(as.character(0:agePlus)) %>% as.matrix
      }
    }
    
    # Fecundity at age for SSB:
    fec_dat = mymod$wtatage %>% filter(year %in% mymod$endyr, fleet == -2)
    fecatage = fec_dat %>% filter(fleet == -2) %>% arrange(birthseas) %>% 
      select(as.character(0:agePlus)) %>% as.matrix
    
    # Selectivity at age:
    sel_dat = mymod$ageselex %>% filter(Yr %in% mymod$endyr, Factor == "Asel2",
                                        Fleet %in% 1:N_fleets)
    selatage_flt = array(NA, dim = c(N_fleets, N_seas, N_morph, N_ages))
    for(i in 1:N_seas) {
      for(j in 1:N_morph) {
        selatage_flt[,i,j,] = sel_dat %>% filter(Seas == i, Morph == j) %>% arrange(Fleet) %>% 
          select(as.character(0:agePlus)) %>% as.matrix
      }
    }
    
    # M at age (only used if daily M not modelled):
    Matage = array(NA, dim = c(N_seas, N_morph, N_ages))
    for(i in 1:N_seas) {
      for(j in 1:N_morph) {
        Matage[i,j,] = mymod$endgrowth %>% filter(Seas == i, Morph == j) %>% arrange(int_Age) %>% pull(M)
      }
    }
    
    # Save it:
    save_ss_input$msy_wtatage = wtatage_flt
    save_ss_input$msy_fecatage = fecatage
    save_ss_input$msy_selatage = selatage_flt
    save_ss_input$msy_Matage = Matage
    
    # -------------------------------------------------------------------------
    # Derive quantities used in the closure simulation:
    
    # Mean length at age per morph:
    # Make them grow half a quarter
    Lmat = mymod$endgrowth %>% select(Seas, Morph, int_Age, Len_Mid) %>% 
      filter(Seas == 4) %>% pivot_wider(values_from = "Len_Mid", names_from = "int_Age") %>% 
      arrange(Morph) %>% select(as.character(save_ss_input$ages)) %>% as.matrix
    Agemat = mymod$endgrowth %>% select(Seas, Morph, int_Age, Real_Age) %>% 
      filter(Seas == 4) %>% pivot_wider(values_from = "Real_Age", names_from = "int_Age") %>% 
      arrange(Morph) %>% select(as.character(save_ss_input$ages)) %>% as.matrix
    
    L_init = matrix(NA, nrow = n_qtrs, ncol = save_ss_input$n_ages)
    for(k in 1:n_qtrs) {
      L_init[k,] = richards_growth(init_LAA = Lmat[k,], agesfrac = Agemat[k,] + 0.125, # Add half quarter to match with mid_len
                                   fracyr = 0.125,
                                   L1 = save_ss_input$L1, K = save_ss_input$K, 
                                   Linf = save_ss_input$Linf, shape = save_ss_input$Rich, 
                                   age_L1 = save_ss_input$refAge, fish_sizes = save_ss_input$bin_breaks)
    }

    # SD init (variability lengths at age):
    # IMPORTANT: Note that this will produce slightly different values when compared to SS3
    # Do not understand how SS3 calculate SD at age for different morphs
    SD_init = mymod$endgrowth %>% select(Seas, Morph, int_Age, SD_Beg) %>% 
      filter(Seas == 4) %>% pivot_wider(values_from = "SD_Beg", names_from = "int_Age") %>% 
      arrange(Morph) %>% select(as.character(save_ss_input$ages)) %>% as.matrix

    # Now create some track objects since they do not depend on closure scenario:
    save_ss_input$all_new_ages = seq(from = 0, to = save_ss_input$n_ages, by = 0.25) # pseudo-ages
    save_ss_input$n_sages = length(save_ss_input$all_new_ages)
    
    # -------------------------------------------------------------------------
    # Construct matrix to track L and SD (same for every quarter and year):
    L_track = array(NA, dim = c(n_days_qtr, save_ss_input$n_sages),
                    dimnames = list(paste0("D", 1:n_days_qtr),  
                                    paste0("A", save_ss_input$all_new_ages)) )
    SD_track = L_track
    
    # Construct matrix to track M (daily):
    M_track = L_track

    # -------------------------------------------------------------------------
    # L dynamics:
    
    # Fill in first day for L:
    for(k in 1:save_ss_input$n_ages) { 
      L_track[1,(4*(k-1)+2):(4*(k-1)+5)] = rev(L_init[,k])
    }
    # Fill in first day and first age for L:
    L_track[1,1] = save_ss_input$bin_breaks[1] # min len bin
    
    # Now create dynamics for every day in quarter:
    # TODO: improve estimation for plus group
    for(d in 1:n_days_qtr){
      
      # Calculate next L vector:
      next_l = richards_growth(init_LAA = L_track[d,], 
                               agesfrac = save_ss_input$all_new_ages + dt*(d-1), 
                               fracyr = dt,
                               L1 = save_ss_input$L1, K = save_ss_input$K, 
                               Linf = save_ss_input$Linf, shape = save_ss_input$Rich, 
                               age_L1 = save_ss_input$refAge, fish_sizes = save_ss_input$bin_breaks)
      # Save it in L array:
      if(d == n_days_qtr) { # stop if last day of quarter
        break
      } else { # move it to next day
        L_track[d+1,] = next_l
      }
      
    }
    
    # # -------------------------------------------------------------------------
    # # M dynamics (quarterly from SS3):
    # # Note that this changes by quarter (not sure why)
    # for(k in 1:(length(save_ss_input$all_new_ages) - 1)) {
    #   this_age = save_ss_input$all_new_ages[k]
    #   age_M = mymod$endgrowth %>% filter(Real_Age == this_age) %>% arrange(Seas)
    #   if(this_age == 0) { # M is constant for age == 0
    #     M_track[,k] = age_M %>% slice(1) %>% pull(M)
    #   } else {
    #     if(this_age <= mydat$Nages) M_track[,k] = age_M %>% pull(M)
    #     else M_track[,k] = age_M %>% slice(1) %>% pull(M) # same for older ages > plusgroup
    #   }
    # }
    # # Last M value will be the same as previous value:
    # M_track[,ncol(M_track)] = M_track[,(ncol(M_track) - 1)] # TODO: improve M value for plus group
    # 
    
    # -------------------------------------------------------------------------
    # M dynamics (daily):
    for(d in 1:n_days_qtr) { 
      M_track[d, ] = lorenzen_M(Ave_Size = L_track[d, ], 
                                L_inf = save_ss_input$Linf, 
                                VBK = save_ss_input$K, 
                                natM_type = save_ss_input$M_type,
                                all_ages = save_ss_input$all_new_ages, 
                                natM_M1 = save_ss_input$M_par, 
                                natM_ages = save_ss_input$M_ages # IMPORTANT: should always be integers
                                )
    }
    # Last M value will be the same as previous value:
    M_track[,ncol(M_track)] = M_track[,(ncol(M_track) - 1)] # TODO: improve M value for plus group

    
    # -------------------------------------------------------------------------
    # SD dynamics:
    for(k in 1:save_ss_input$n_ages) { 
      SD_track[1,(4*(k-1)+1):(4*(k-1)+4)] = rev(SD_init[,k]) 
    }
    # Last M value will be the same as previous value:
    SD_track[1,ncol(SD_track)] = SD_track[1,ncol(SD_track) - 1] # TODO: improve SD value for plus group
    
    # Fill values for all days:
    pos_ref = which(paste0("A", save_ss_input$refAge) == colnames(L_track)) # find col position ref age
    Slope = (save_ss_input$CV_A - save_ss_input$CV_1)/(L_track[1,ncol(L_track)]-save_ss_input$L1)
    for(d in 2:n_days_qtr){
      for(a in 1:save_ss_input$n_sages) {
        if(a <= pos_ref){
          SD_track[d,a] = L_track[d,a]*save_ss_input$CV_1
        } else {
          SD_track[d,a] = L_track[d,a]*(save_ss_input$CV_1 + Slope*(L_track[d,a] - save_ss_input$L1))
        }
      }
    }
    
    # -------------------------------------------------------------------------
    # Age-length transition matrix construction:
    ALK = array(NA, dim = c(n_days_qtr, save_ss_input$n_lenbins, save_ss_input$n_sages),
                dimnames = list(paste0("D", 1:n_days_qtr),
                                paste0("L", save_ss_input$bin_breaks),
                                paste0("A", save_ss_input$all_new_ages)))
    for(d in 1:n_days_qtr) {
      ALK[d,,] = construct_phi_matrix(lengths = save_ss_input$bin_breaks, 
                                      mLAA = L_track[d,], 
                                      SDatA = SD_track[d,])
    }
    
    
    # -------------------------------------------------------------------------
    # Transform selectivity-at-length to selectivity-at-age:
    sel_at_age = array(NA, dim = c(save_ss_input$n_fleets, n_days_qtr, save_ss_input$n_sages),
                       dimnames = list(save_ss_input$fleet_names,
                                       paste0("D", 1:n_days_qtr),
                                       paste0("A", save_ss_input$all_new_ages)))
    
    for(f in 1:save_ss_input$n_fleets) {
      for(d in 1:n_days_qtr) {
        sel_at_age[f,d,] = t(ALK[d,,]) %*% save_ss_input$selmat[f,]
      }
    }
    
    # -------------------------------------------------------------------------
    # Transform weight-at-length to weight-at-age (population):
    wt_at_age = array(NA, dim = c(n_days_qtr, save_ss_input$n_sages),
                      dimnames = list(paste0("D", 1:n_days_qtr),
                                      paste0("A", save_ss_input$all_new_ages)))
    
    for(d in 1:n_days_qtr) {
      wt_at_age[d,] = t(ALK[d,,]) %*% save_ss_input$wtatlen
    }
    
    # -------------------------------------------------------------------------
    # Get fecundity at age for SSB calculation:
    fec_at_age = array(NA, dim = c(n_days_qtr, save_ss_input$n_sages),
                      dimnames = list(paste0("D", 1:n_days_qtr),
                                      paste0("A", save_ss_input$all_new_ages)))
    
    for(d in 1:n_days_qtr) {
      fec_at_age[d,] = t(ALK[d,,]) %*% (save_ss_input$wtatlen * save_ss_input$matatlen)
    }
    
    # -------------------------------------------------------------------------
    # Transform mat-at-length to mat-at-age (population):
    mat_at_age = array(NA, dim = c(n_days_qtr, save_ss_input$n_sages),
                       dimnames = list(paste0("D", 1:n_days_qtr),
                                       paste0("A", save_ss_input$all_new_ages)))
    
    for(d in 1:n_days_qtr) {
      mat_at_age[d,] = t(ALK[d,,]) %*% save_ss_input$matatlen
    }
    
    # -------------------------------------------------------------------------
    # Transform weight-at-length to weight-at-age (per fleet, to total catch calculation):
    wt_at_age_flt = array(NA, dim = c(save_ss_input$n_fleets, n_days_qtr, save_ss_input$n_sages),
                          dimnames = list(save_ss_input$fleet_names,
                                          paste0("D", 1:n_days_qtr),
                                          paste0("A", save_ss_input$all_new_ages)))
    for(f in 1:save_ss_input$n_fleets) {
      for(d in 1:n_days_qtr) {
        for(a in 1:save_ss_input$n_sages) {
          wt_at_age_flt[f,d,a] = sum(ALK[d,,a] * save_ss_input$selmat[f,] * save_ss_input$wtatlen)/sum(ALK[d,,a] * save_ss_input$selmat[f,])
        }
      }
    }
    
    # Save relevant objects for sim closure:
    save_ss_input$L_track = L_track
    save_ss_input$SD_track = SD_track
    save_ss_input$M_track = M_track
    save_ss_input$ALK = ALK
    save_ss_input$sel_at_age = sel_at_age
    save_ss_input$wt_at_age = wt_at_age
    save_ss_input$fec_at_age = fec_at_age
    save_ss_input$mat_at_age = mat_at_age
    save_ss_input$wt_at_age_flt = wt_at_age_flt
    
    # Remove objects:
    rm(mymod, mydat)
    
    # Save object with SS inputs for simulation:
    save(save_ss_input, file = file.path("inputs", stock_name, save_ss_input$mod_name, "input.RData"))
    
    # Progress indicator:
    cat(stock_name, "Model", save_ss_input$mod_name, "(", m, "out of", length(all_mods), ") done.", "\n")
    
  }
  
}

# Save model name info:
write.csv(bind_rows(mod_info), file = file.path("inputs", "model_info.csv"), row.names = FALSE)
