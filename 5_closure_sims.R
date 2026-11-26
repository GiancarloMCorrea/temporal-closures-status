# Run simulations
rm(list = ls())
library(future.apply)
library(dplyr)
source("2_set_params.R")
source("code/aux_functions.R")

# -------------------------------------------------------------------------
# IMPORTANT: READ THIS BEFORE RUNNING THIS SCRIPT
# This script should be run in two steps: 
# 1) open scenarios: use daily catch patterns --> produce F per fleet/time step 
# 2) closure scenarios: use F per fleet/time step produced in step 1 and redistribute Fs based on scenario
scen_group = "closure" # 'open', 'closure'

# -------------------------------------------------------------------------

# Create folders to save results:
dir.create(file.path("sims", scen_group, "SSB"), showWarnings = FALSE, recursive = TRUE)
dir.create(file.path("sims", scen_group, "R"), showWarnings = FALSE)
dir.create(file.path("sims", scen_group, "TotB"), showWarnings = FALSE)
dir.create(file.path("sims", scen_group, "F"), showWarnings = FALSE)
dir.create(file.path("sims", scen_group, "juvF"), showWarnings = FALSE)
dir.create(file.path("sims", scen_group, "predC"), showWarnings = FALSE)
dir.create(file.path("sims", scen_group, "MSY"), showWarnings = FALSE)
dir.create(file.path("sims", scen_group, "pass"), showWarnings = FALSE)

# Read model config info:
mod_info = read.csv(file.path("inputs", "model_info.csv"))
# Read scenarios df:
scen_df = readRDS(file.path("inputs", "scen_df.rds"))
# Subset scenarios:
if(scen_group == "open") { 
  sub_scen_df = scen_df %>% filter(closed_flt == "None") 
  n_cores = 5 # parallel
}
if(scen_group == "closure") {
  sub_scen_df = scen_df %>% filter(closed_flt != "None")
  n_cores = 12 # depends on No. cores
}

# -------------------------------------------------------------------------
# Start running simulation in parallel:

future::plan(multisession, workers = n_cores)
trash = future_lapply(sub_scen_df$scen, function(i_scen) {

  # Load libraries:
  require(dplyr)
  
  # Filter chosen scenario:
  this_scen = sub_scen_df %>% filter(scen == i_scen)
  
  # Extract information:
  stock_name = this_scen$stock
  c_fleet = this_scen$closed_flt # closed fleet ('all', 'none', or any category in fleet_cat)
  c_qtr = this_scen$closed_qtr # closed quarter (ignored if c_fleet == 'none'). only one quarter can be closed by now
  c_days = c(start = this_scen$closed_str_day, end = this_scen$closed_end_day) # start and end closure day (ignored if c_fleet == 'none')
  c_dist_prop = this_scen$catch_dist_prop # catch redistribution proportion: 0-1 (ignored if c_fleet == 'none')
  c_dist_type = this_scen$catch_dist_type # catch redistribution type: 'quarter' or 'year' (ignored if c_fleet == 'none')
  ann_catch_type = this_scen$ann_catch # 'status-quo' or 'msy' or 'tac'
  
  # -------------------------------------------------------------------------
  # Load input data for selected stock:
  n_mods = length(list.files(file.path("inputs", stock_name)))
  
  # Find what configs to run:
  if(!is.null(mod_config)) {
    these_mods = mod_info %>% filter(stock == stock_name, mod_name == mod_config[stock_name]) %>% pull(mod_i)
  } else {
    these_mods = 1:n_mods
  }
  
  # Read F results (from No closure) for this stock:
  if(scen_group == "closure") {
    open_res = readRDS(file.path("sims", "open", "F",
                                paste0("sim_",
                                             scen_df %>% filter(stock == stock_name, 
                                                                ann_catch == ann_catch_type,
                                                                closed_flt == "None") %>% pull(scen),
                                             ".rds"
                                ) ) )
    pass_df = readRDS(file.path("sims", "open", "pass",
                                paste0("sim_",
                                       scen_df %>% filter(stock == stock_name, 
                                                          ann_catch == ann_catch_type,
                                                          closed_flt == "None") %>% pull(scen),
                                       ".rds"
                                ) ) )
  }
  
  # Create objects to save results:
  save_SSB = list()
  save_R = list()
  save_TotB = list()
  save_F = list()
  save_juvF = list()
  save_predC = list()
  save_MSY = list()
  save_pass = list()
  for(m in these_mods) {
    
    # Read model name:
    this_mod = mod_info %>% filter(stock == stock_name, mod_i == m) %>% pull(mod_name)
    
    # check if model passed for open scenarios
    if(scen_group == "closure") {
      if( !(pass_df %>% filter(model == this_mod) %>% pull(pass)) ) {
        next # move to next model if pass check failed
      }
    }
    
    # Continue...
    load(file.path("inputs", stock_name, this_mod, "input.RData"))
    
    if(scen_group == "closure") {
      # Subset open results:
      open_res_mod = open_res %>% filter(model == this_mod)
      array_F = xtabs(Value ~ Fleet + Year + Quarter + Day, data = open_res_mod)
    }
    
    # Select starting annual catch:
    if(ann_catch_type == 'status-quo') ann_catch = sq_vec[[stock_name]]
    if(ann_catch_type == 'tac') ann_catch = tac_vec[[stock_name]]
    
    # Find index year:
    ann_catch = ann_catch |> mutate(Yr_i = Yr - min(Yr) + 1)
    
    # For testing:
    # list2env(save_ss_input, envir = .GlobalEnv)
    
    # Do processing
    with(save_ss_input, {

      # Construct projected catch (tons) matrix: per fleet, quarter, day
      # No need to do it year-specific since catch patterns will be the same over years
      # Only used for No-closure scenarios
      fleet_catch_proj = array(NA, dim = c(n_fleets, n_qtrs, n_days_qtr),
                         dimnames = list(1:n_fleets,
                                         1:n_qtrs, 
                                         1:n_days_qtr) )
      # For no-closure scenarios (catch based):
      if(c_fleet == 'None') { # no closure
        for(f in 1:n_fleets) {
          quarter_catch = catch_flt_prop[f]*catch_flt_seas_prop[,f] 
          for(q in 1:n_qtrs) {
        
              # Calculate catch per quarter:
              daily_catch = rep(quarter_catch[q]*(1/n_days_qtr), times = n_days_qtr)
              fleet_catch_proj[f,q,] = daily_catch
              
          }
        }
      }
      
      
      # Construct projected F matrix
      # Only used for Closure scenarios
      fleet_F_proj = array(NA, dim = c(n_fleets, n_yrs, n_qtrs, n_days_qtr),
                         dimnames = list(1:n_fleets,
                                         1:n_yrs,
                                         1:n_qtrs, 
                                         1:n_days_qtr) )
      # For closure scenarios (F based)
      if(c_fleet != 'None') { # closure
        
        for(f in 1:n_fleets) {
          for(y in 1:n_yrs) {
            for(q in 1:n_qtrs) {
              
              # Fleet F and year and quarter:
              daily_F = array_F[f,y,q,]
              
              if(q == c_qtr) { # quarter closed
                if(c_fleet == 'All' | c_fleet == fleet_cat[[stock_name]][f]) { # close all or any fleet
                  closed_days = c_days['start']:c_days['end']
                  open_days = (1:n_days_qtr)[-closed_days] # open days in quarter
                  n_open_days = length(open_days) 
                  closed_F = sum(daily_F[closed_days]) # aggregated
                  daily_F[c_days['start']:c_days['end']] = 0 # zero F for closed days
                }
                fleet_F_proj[f,y,q,] = daily_F
              } else {
                fleet_F_proj[f,y,q,] = daily_F
              }
                
            } # quarter loop
            
            # Redistribute closed catch:
            if( (c_fleet == 'All' | c_fleet == fleet_cat[[stock_name]][f]) & c_dist_prop > 0)  {
              # only do it when dist_prop is greater than 0
              redist_F = closed_F * c_dist_prop # proportion of catch that will be redistributed
              if(c_dist_type == 'quarter') fleet_F_proj[f,y,c_qtr,open_days] = fleet_F_proj[f,y,c_qtr,open_days] + redist_F/n_open_days
              if(c_dist_type == 'year') {
                  redist_daily_F = redist_F/(n_open_days + (n_qtrs - 1)*n_days_qtr)
                  for(q in 1:n_qtrs) {
                    if(q == c_qtr) fleet_F_proj[f,y,q,open_days] = fleet_F_proj[f,y,q,open_days] + redist_daily_F
                    else fleet_F_proj[f,y,q,] = fleet_F_proj[f,y,q,] + redist_daily_F
                  }
              }
            } # redistribution conditional
            
          } # year loop
        } # fleet loop
        
      } # Closure conditional
      
      # -------------------------------------------------------------------------
    
      # Construct array to track N:
      N_track = array(NA, dim = c(n_yrs, n_qtrs, n_days_qtr, n_sages),
                      dimnames = list(1:n_yrs, 
                                      1:n_qtrs, 
                                      1:n_days_qtr,  
                                      all_new_ages) )
      
      # Initizalize N_track array (first day, quarter, year:
      for(k in 1:n_ages) { 
        N_track[1,1,1,(4*(k-1)+2):(4*(k-1)+5)] = rev(N_init[,k])
      }
      # Calculate SSB at start of quarter:
      SSB_start = sum(N_track[1,1,1,] * fec_at_age[1, ], na.rm = TRUE) # note that first age == NA
      # Calculate recruitment (rec quarter factor applied) and fill first day and first age in N_track:
      N_track[1,1,1,1] = rec_qtr[1] * rec_factor * BH_fun(R0, SSB0, h_par, SSB_start) # calculate quarter recruitment
      
      # -------------------------------------------------------------------------
      # Start N and F dynamics:
      # TODO: include method to avoid possible errors when N <= 0
      
      # Create array to track daily F:
      F_track = array(0, dim = c(n_fleets, n_yrs, n_qtrs, n_days_qtr),
                        dimnames = list(1:n_fleets,
                                        1:n_yrs, 
                                        1:n_qtrs, 
                                        1:n_days_qtr) )
      
      # Create array to track FAA per day (aggregated over fleets):
      FAA_track = array(0, dim = c(n_yrs, n_qtrs, n_days_qtr, n_sages),
                      dimnames = list(1:n_yrs, 
                                      1:n_qtrs, 
                                      1:n_days_qtr,
                                      all_new_ages) )
      
      # Create array to track predicted Catch:
      predC_track = array(0, dim = c(n_fleets, n_yrs, n_qtrs, n_days_qtr),
                          dimnames = list(1:n_fleets,
                                          1:n_yrs, 
                                          1:n_qtrs, 
                                          1:n_days_qtr) )
      
      # Daily M:
      M_d <- M_track * dt
      
      # Convergence F check:
      max_outer <- 25      # upper cap so it can't loop forever
      tol_outer <- 1e-7    # convergence tolerance on F-at-age (absolute)
      
      for(y in 1:n_yrs) {
        yr_ann_catch = ann_catch |> filter(Yr_i == y) |> pull(Catch)
        
        for(q in 1:n_qtrs) {
          for(d in 1:n_days_qtr) {
            
            # N current
            N_curr <- N_track[y,q,d,]
            
            # initialize daily F-at-age for all fleets to zero
            F_d_mat <- matrix(0, n_fleets, n_sages)
            
            # No closure scenarios: catch-based:
            if(c_fleet == "None") {
              
              for (outer in 1:max_outer) { # a few outer passes for convergence across fleets
                F_d_mat_prev <- F_d_mat   # snapshot BEFORE this pass updates anything
                for (f in 1:n_fleets) {
                  sel_f <- sel_at_age[f,d,]
                  target_catch <- fleet_catch_proj[f,q,d] * yr_ann_catch
                  wt_f <- wt_at_age_flt[f,d,]
                  if (target_catch > 0) {
                    f_lo <- 0; f_hi <- 0.1
                    # Z uses ALL fleets' current F-at-age + M
                    totF <- colSums(F_d_mat)
                    F_d_other <- totF - F_d_mat[f,]
                    for (iter in 1:60) {
                      f_mid <- (f_lo + f_hi) / 2
                      F_d_f <- f_mid * sel_f
                      Z_d <- F_d_f + F_d_other + M_d[d,]
                      C_est <- sum((F_d_f / Z_d) * N_curr * (1 - exp(-Z_d)) * wt_f)
                      if (C_est < target_catch) f_lo <- f_mid else f_hi <- f_mid
                      if(f_hi - f_lo < 1e-9) break # tolerance
                    }
                    F_track[f,y,q,d] <- f_mid
                    predC_track[f,y,q,d] = C_est
                    F_d_mat[f,] <- f_mid * sel_f
                  } # cond catch > 0
                  
                } # fleet loop
                # --- Convergence check ---
                max_delta <- max(abs(F_d_mat - F_d_mat_prev))
                if (max_delta < tol_outer) break
              } # outer loop
              
            } # cond No closure

            # Closure scenarios: F-based:
            if(c_fleet != "None") {
              
              F_d_all = colSums(fleet_F_proj[,y,q,d] * sel_at_age[,d,])
              for (f in 1:n_fleets) {
                wt_f <- wt_at_age_flt[f,d,]
                sel_f <- sel_at_age[f,d,]
                F_d_f <- fleet_F_proj[f,y,q,d] * sel_f
                Z_d <- F_d_all + M_d[d,]
                C_est <- sum((F_d_f / Z_d) * N_curr * (1 - exp(-Z_d)) * wt_f)
                F_track[f,y,q,d] <- fleet_F_proj[f,y,q,d]
                predC_track[f,y,q,d] = C_est
                F_d_mat[f,] <- fleet_F_proj[f,y,q,d] * sel_f
              }
              
            } # cond Closure
            
            # FAA over fleets:
            track_faa = colSums(F_d_mat)
            # Save FAA:
            FAA_track[y,q,d,] = track_faa
            
            # Calculate n-at-age for next step:
            next_n = N_track[y,q,d,]*exp(-( track_faa + M_d[d,] ))
            if(d == n_days_qtr){  # if last day of quarter
              plus_n = next_n[n_sages] + next_n[n_sages-1] # calculate plus group
              next_n = next_n[-c(n_sages-1, n_sages)] # remove last two ages
              next_n = c(next_n, plus_n) # add plus group
              next_n = c(NA, next_n) # add NA to match dimensions
              SSB_d = sum(next_n * fec_at_age[1, ], na.rm = TRUE) # note that first age == NA
              if(q == n_qtrs) { # use Q1 fraction 
                rec_d = rec_qtr[1] * rec_factor * BH_fun(R0, SSB0, h_par, SSB_d)  # calculate quarter recruitment
                next_n[1] = rec_d # add recruitment
                if(y == n_yrs) {
                  break # stop loop
                } else {
                  N_track[y+1,1,1,] = next_n # put it in first day first quarter
                }
              } else { # use fraction next quarter
                rec_d = rec_qtr[q+1] * rec_factor * BH_fun(R0, SSB0, h_par, SSB_d)  # calculate quarter recruitment
                next_n[1] = rec_d # add recruitment
                N_track[y,q+1,1,] = next_n # put it in first day
              }
            } else { # same quarter
              N_track[y,q,d+1,] = next_n
            }
            
          } # day loop
          
          # cat("Year_", y, "and Quarter_", q, "ready.", "\n")
          
        } # quarter loop
      } # year loop
      
      # Determine if last year catch is equal to specified TAC:
      pred_TAC = apply(predC_track, 2, sum)
      vec_ann_catch = ann_catch |> pull(Catch)
      
      # Return inside with:
      list(N_track = N_track,
           F_track = F_track, # fleet x years x quarters x days
           FAA_track = FAA_track,
           predC_track = predC_track,
           pass_check = if_else(max(abs(vec_ann_catch - pred_TAC)) < 1, TRUE, FALSE) # ann catch should be equal or larger than pred TAC
           )
      
    }) -> results_m # with
  
    # -------------------------------------------------------------------------
    # Extract SSB at first day of every quarter:
    
    # Create array :
    SSB_track = array(NA, dim = c(n_yrs, n_qtrs),
                      dimnames = list(1:n_yrs, 
                                      1:n_qtrs) )
    
    for(y in 1:n_yrs) {
      for(q in 1:n_qtrs) {
          SSB_track[y,q] = sum(results_m$N_track[y,q,1,] * save_ss_input$fec_at_age[1, ]) 
      }
    }
    
    # Extract R every year/quarter:
    
    # Create array :
    R_track = array(NA, dim = c(n_yrs, n_qtrs),
                    dimnames = list(1:n_yrs, 
                                    1:n_qtrs) )
    
    for(y in 1:n_yrs) {
      for(q in 1:n_qtrs) {
        R_track[y,q] = results_m$N_track[y,q,1,1] # first age, first day of every quarter
      }
    }
    
    # Extract TotB total biomass every day:
    
    # Create array :
    TotB_track = array(NA, dim = c(n_yrs, n_qtrs, n_days_qtr),
                      dimnames = list(1:n_yrs, 
                                      1:n_qtrs,
                                      1:n_days_qtr) )
    
    for(y in 1:n_yrs) {
      for(q in 1:n_qtrs) {
        for(d in 1:n_days_qtr) {
          TotB_track[y,q,d] = sum(results_m$N_track[y,q,d,] * save_ss_input$wt_at_age[d, ]) 
        }
      }
    }
    
    # -------------------------------------------------------------------------
    # Calculate MSY ref points for last projection year:
    F_rel = t(apply(results_m$F_track[, n_yrs, , ], c(1,2), sum))
    F_rel = F_rel/sum(F_rel)
    
    # Calculate MSY:
    msy_out = calc_SS_MSY(
      N_fleets = save_ss_input$n_fleets, 
      N_seas = n_qtrs, 
      N_morph = n_qtrs,
      N_ages = save_ss_input$n_ages,
      wtatage_flt = save_ss_input$msy_wtatage, 
      selatage_flt = save_ss_input$msy_selatage,
      Matage = save_ss_input$msy_Matage, 
      fecatage = save_ss_input$msy_fecatage,
      F_rel = F_rel, 
      Rseas_prop = save_ss_input$rec_qtr, # TODO: use rec prop from last year 
      birth_season = 1:n_qtrs,
      h = save_ss_input$h_par, 
      R0 = save_ss_input$R0, 
      Fmult_range = c(0.001, 15)
    )
    save_MSY[[m]] = data.frame(scen = i_scen, 
                        model = save_ss_input$mod_name,
                        type = c("SSB_MSY", "MSY"),
                        value = round(c(msy_out$SSBmsy, msy_out$MSY), digits = 0) )
    
    # -------------------------------------------------------------------------
    # Format input Catch, pred Catch, SSB, F, R for plotting:
    # TODO: try saving objects as arrays to save some storage
    
    # SSB format:
    SSB_df = as.data.frame(as.table(SSB_track), stringsAsFactors = FALSE) %>% 
      mutate(across(where(is.character), as.integer),
             Freq = round(Freq, digits = 0)) # to save some storage space
    colnames(SSB_df) = c("Year", "Quarter", "Value")
    save_SSB[[m]] = SSB_df %>% mutate(scen = i_scen, model = save_ss_input$mod_name)
    
    # R format:
    R_df = as.data.frame(as.table(R_track), stringsAsFactors = FALSE) %>% 
      mutate(across(where(is.character), as.integer),
             Freq = round(Freq, digits = 0)) # to save some storage space
    colnames(R_df) = c("Year", "Quarter", "Value")
    save_R[[m]] = R_df %>% mutate(scen = i_scen, model = save_ss_input$mod_name) 
    
    # TotB format:
    TotB_df = as.data.frame(as.table(TotB_track), stringsAsFactors = FALSE) %>% 
      mutate(across(where(is.character), as.integer),
             Freq = round(Freq, digits = 0)) # to save some storage space
    colnames(TotB_df) = c("Year", "Quarter", "Day", "Value")
    save_TotB[[m]] = TotB_df %>% mutate(scen = i_scen, model = save_ss_input$mod_name)
    
    # F format:
    F_df = as.data.frame(as.table(results_m$F_track), stringsAsFactors = FALSE) %>% 
       mutate(across(where(is.character), as.integer)) 
    colnames(F_df) = c("Fleet", "Year", "Quarter", "Day", "Value")
    save_F[[m]] = F_df %>% mutate(scen = i_scen, model = save_ss_input$mod_name) 
    
    # juvenile F (selected in set params script):
    juvF_df = as.data.frame(as.table(apply(results_m$FAA_track, c(1, 4), sum), stringsAsFactors = FALSE))
    colnames(juvF_df) = c("Year", "Age", "Value")
    juvF_df = juvF_df |> filter(Age %in% juv_ages) |> group_by(Year) |> 
      summarise(Value = sum(Value), .groups = "drop")
    save_juvF[[m]] = juvF_df %>% mutate(scen = i_scen, model = save_ss_input$mod_name) 
    
    # pred Catch format:
    predC_df = as.data.frame(as.table(results_m$predC_track), stringsAsFactors = FALSE) %>% 
      mutate(across(where(is.character), as.integer)) 
    colnames(predC_df) = c("Fleet", "Year", "Quarter", "Day", "Value")
    # Add fleet grouping:
    predC_df$Fleet_Gr = fleet_cat[[stock_name]][ predC_df$Fleet ]
    # Aggregate:
    predC_df = predC_df %>% group_by(Fleet_Gr, Year, Quarter) %>% summarise(Value = sum(Value), .groups = "drop")
    # to save some storage:
    predC_df = predC_df %>% mutate(Value = round(Value, digits = 1)) 
    save_predC[[m]] = predC_df %>% mutate(scen = i_scen, model = save_ss_input$mod_name)
    
    # save pass check
    save_pass[[m]] = data.frame(pass = results_m$pass_check) %>% mutate(scen = i_scen, model = save_ss_input$mod_name)
    
    # Remove:
    rm(save_ss_input)
    
    # cat("Model_", m, "ready.", "\n")
    
  } # mod config loop
  
  # Merge output df:
  save_SSB = bind_rows(save_SSB)
  save_R = bind_rows(save_R)
  save_TotB = bind_rows(save_TotB)
  save_F = bind_rows(save_F)
  save_juvF = bind_rows(save_juvF)
  save_predC = bind_rows(save_predC)
  save_MSY = bind_rows(save_MSY)
  save_pass = bind_rows(save_pass)
  
  # Save outputs (F only saved for open scenarios)
  saveRDS(save_SSB, file = file.path("sims", scen_group, "SSB", paste0("sim_", i_scen, ".RDS")), compress = "xz")
  saveRDS(save_R, file = file.path("sims", scen_group, "R", paste0("sim_", i_scen, ".RDS")), compress = "xz")
  saveRDS(save_TotB, file = file.path("sims", scen_group, "TotB", paste0("sim_", i_scen, ".RDS")), compress = "xz")
  if(scen_group == "open") saveRDS(save_F, file = file.path("sims", scen_group, "F", paste0("sim_", i_scen, ".RDS")), compress = "xz")
  saveRDS(save_juvF, file = file.path("sims", scen_group, "juvF", paste0("sim_", i_scen, ".RDS")), compress = "xz")
  saveRDS(save_predC, file = file.path("sims", scen_group, "predC", paste0("sim_", i_scen, ".RDS")), compress = "xz")
  saveRDS(save_MSY, file = file.path("sims", scen_group, "MSY", paste0("sim_", i_scen, ".RDS")), compress = "xz")
  if(scen_group == "open") saveRDS(save_pass, file = file.path("sims", scen_group, "pass", paste0("sim_", i_scen, ".RDS")))
  
} )# parallel loop over sims

plan(sequential)
