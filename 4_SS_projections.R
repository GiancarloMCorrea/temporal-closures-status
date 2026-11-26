# Code to make projections with no closures in order to compare with daily model

require(dplyr)
require(r4ss)
require(tidyr)
source("2_set_params.R") # Read simulation parameters
source("code/read_catch_data.R")
options(max.print=1000000) # important for forecast file

# Copy SS input files to folder
dir.create("SS_proj", showWarnings = FALSE)

# Select annual catch types to make projections:
ann_catch_type = c("tac", "status-quo") # tac, status-quo

for(k in seq_along(ann_catch_type)) {

  save_fore = NULL
  save_bio = NULL
  save_Fval = NULL
  # Loop over stocks:
  for(s in seq_along(stock_vec)) {
    
    # Select stock name:
    stock_name = stock_vec[s]
    
    # Create folder:
    dir.create(file.path("SS_proj", ann_catch_type[k], stock_name), showWarnings = FALSE, recursive = TRUE)
    
    # Path where models are saved:
    mod_path = file.path(SS3_folder, stock_name, vec_mod[stock_name])
    all_mods = list.dirs(path = mod_path, full.names = TRUE, recursive = FALSE)
    
    # Define annual catch:
    if(ann_catch_type[k] == 'status-quo') ann_catch = sq_vec[[stock_name]]
    if(ann_catch_type[k] == 'tac') ann_catch = tac_vec[[stock_name]]
    
    # Only run assuming annual catch is different from NA
    if(!is.null(ann_catch)) {
    
      # Loop over model configs:
      df_bio = list()
      df_Fval = list()
      for(m in seq_along(all_mods)) {
        
        # Load SS inputs used in closure scenarios:
        load(file.path("inputs", stock_name, basename(all_mods[m]), "input.RData"))
        
        # Copy SS inputs:
        copy_SS_inputs(dir.old = all_mods[m], 
                       dir.new = file.path("SS_proj", ann_catch_type[k], stock_name, basename(all_mods[m])), 
                       create.dir = TRUE, overwrite = TRUE, copy_par = TRUE, verbose = FALSE)
        
        # Make sure we are dealing with same model:
        if(!identical(basename(all_mods[m]), save_ss_input$mod_name)) stop("Read model and input model data do not come from the same model.")
        
        # Read data:
        data_file = if(stock_name == "YFT") {
          "_data_YFT_2024.dat"
        } else {
          if(stock_name == "SKJ") "data.ss_new" else "data.ss"
        }
        mydata = SS_readdat(file = file.path(file.path("SS_proj", ann_catch_type[k], stock_name, basename(all_mods[m])), data_file), 
                            verbose = FALSE)
        
        # Forecast years: in two parts: with catch data and projections
        fore_yrs_1 = (mydata$endyr + 1):lst_c_yr
        fore_yrs_2 = (lst_c_yr+1):(lst_c_yr + n_yrs)
        fore_yrs = c(fore_yrs_1, fore_yrs_2)
        n_fore_yrs = length(fore_yrs)
        
        # Read ctl:
        myctl = SS_readctl(file = file.path(file.path("SS_proj", ann_catch_type[k], stock_name, basename(all_mods[m])),
                                             if(stock_name == "YFT") "_control_YFT_2024.ctl" else "control.ss"),
                           datlist = mydata,
                           verbose = FALSE)
    
        # Par file:
        mypar = SS_readpar_3.30(parfile = file.path("SS_proj", ann_catch_type[k], stock_name, basename(all_mods[m]), "ss3.par"),
                                datsource = mydata,
                                ctlsource = myctl, verbose = FALSE)
        # Modify rec dev forecast years:
        f_yr = myctl$MainRdevYrLast+1
        l_yr = max(fore_yrs)
        mypar$recdev_forecast = matrix(0, ncol = 2, nrow = length(f_yr:l_yr))
        mypar$recdev_forecast[,1] = f_yr:l_yr # years
        SS_writepar_3.30(parlist = mypar, outfile = file.path("SS_proj", ann_catch_type[k], stock_name, basename(all_mods[m]), "ss3.par"),
                         overwrite = TRUE, verbose = FALSE)
        
        # Change starter:
        mystarter = SS_readstarter(file = file.path("SS_proj", ann_catch_type[k], stock_name, basename(all_mods[m]), "starter.ss"), verbose = FALSE)
        mystarter$init_values_src = 1 # use ss.par
        SS_writestarter(mystarter, dir = file.path("SS_proj", ann_catch_type[k], stock_name, basename(all_mods[m])), 
                        file = "starter.ss", 
                        overwrite=TRUE, verbose = FALSE)
        
        # Change forecast:
        myfore = SS_readforecast(file.path("SS_proj", ann_catch_type[k], stock_name, basename(all_mods[m]), "forecast.ss"), verbose = FALSE)
        myfore$Nforecastyrs = n_fore_yrs # number of forecast years
        myfore$Fcast_years[1:4] = c(mydata$endyr, mydata$endyr, mydata$endyr, mydata$endyr) # IMPORTANT: note that last year selex pattern is used
        myfore$fcast_rec_option = 1 # apply rec scalar
        myfore$fcast_rec_val = round(save_ss_input$rec_factor, digits = 4) # rec scalar
        myfore$Bmark_years[1:6] = mydata$endyr # just for validation, not really needed
        myfore$InputBasis = 2
        
        # Create projection catch data frame
        # First, create forecast df with data
        fore_df_1 = catch_list[[stock_name]] %>% filter(Yr > mydata$endyr) %>% select(-SE) %>%
          rename(Catch = Obs) %>% as.data.frame
        
        # Subset catch info from last year (2024) 
        # IMPORTANT this will not be needed when catch data is complete until 2025
        fore_df_1a = fore_df_1 |> filter(Yr == (lst_c_yr - 1)) |> 
          mutate(prop = Catch/sum(Catch))
        fore_df_1a = fore_df_1a |> mutate(Catch = prop*c2025_vec[[stock_name]],
                                          Yr = lst_c_yr) |> select(-prop)
        
        # Create second part forecast df:
        catch_per_fleet = save_ss_input$catch_flt_prop
        catch_flt_seas = sweep(save_ss_input$catch_flt_seas_prop, 2, catch_per_fleet, `*`)
        colnames(catch_flt_seas) = 1:save_ss_input$n_fleets
        rownames(catch_flt_seas) = 1:n_qtrs
        catch_long = as.data.frame(as.table(catch_flt_seas), stringsAsFactors = FALSE) %>% 
          rename(Seas = Var1, Fleet = Var2, Prop = Freq)
        # Repeat data.frame for every projection year:
        fore_df_2 = crossing(Yr = fore_yrs_2, catch_long) 
        fore_df_2 = left_join(fore_df_2, ann_catch, by = "Yr") |> 
          mutate(Catch = Catch*Prop) |> select(-Prop) |> 
          arrange(Yr, Fleet, Seas) %>% as.data.frame
        
        # Merge:
        myfore$ForeCatch = rbind(fore_df_1, fore_df_1a, fore_df_2)
        # Save it:
        SS_writeforecast(mylist = myfore, dir = file.path("SS_proj", ann_catch_type[k], stock_name, basename(all_mods[m])), file = "forecast.ss", 
                         overwrite = TRUE, verbose = FALSE)
        
        # Run projection:
        r4ss::run(dir = file.path("SS_proj", ann_catch_type[k], stock_name, basename(all_mods[m])), 
                  exe = file.path(getwd(), "ss.exe"), verbose = FALSE,
                  extras = '-maxfn 0 -phase 50 -nohess') # without estimation
        
        # Extract relevant information
        mymod = SS_output(dir = file.path("SS_proj", ann_catch_type[k], stock_name, basename(all_mods[m])), verbose = FALSE, printstats = FALSE)
        df_bio[[m]] = mymod$timeseries %>% filter(Yr >= 1990) %>% select(Yr, Seas, SpawnBio, Recruit_0) %>%
          mutate(model = basename(all_mods[m]))
        
        # Now find Numbers at age for end of lst_c_yr, which will be initial value in daily model:
        
        # Use mid-values from season 4 in last years of model period and then apply mortality 
        # to get N-at-age at the end of the year (i.e., start of next year)
        Nmat = mymod$natage %>% filter(`Beg/Mid` == "M", Yr == lst_c_yr, Seas == 4) %>% 
          arrange(Morph) %>% select(as.character(save_ss_input$ages)) %>% as.matrix
        Mmat = mymod$endgrowth %>% select(Seas, Morph, int_Age, M) %>% 
          filter(Seas == 4) %>% pivot_wider(values_from = "M", names_from = "int_Age") %>% 
          arrange(Morph) %>% select(as.character(save_ss_input$ages)) %>% as.matrix
        Fmat = mymod$fatage %>% filter(Yr == lst_c_yr, Seas == 4) %>% group_by(Morph, Yr) %>%
          summarise_at(as.character(save_ss_input$ages), sum) %>% ungroup() %>% arrange(Morph) %>%
          select(as.character(save_ss_input$ages)) %>% as.matrix
        N_init = Nmat*exp(-(Mmat + Fmat)/8) # half of quarter
        save_ss_input$N_init = N_init
        # Save ss input again:
        save(save_ss_input, file = file.path("inputs", stock_name, save_ss_input$mod_name, "input.RData"))
        
        # Get F pattern by fleet for exploratory analysis
        df_Fval[[m]] = mymod$timeseries %>% filter(Yr >= 1990) %>% select(Yr, Seas, starts_with("F:_")) %>%
          pivot_longer(cols = starts_with("F:_"), names_to = "Fleet", values_to = "Fval") %>%
          mutate(Fleet = as.integer(gsub(pattern = "F:_", replacement = "", x = Fleet)),
                 model = basename(all_mods[m]))
        
        # Progress indicator:
        cat(ann_catch_type[k], "catch type,", 
            stock_name, "Model", save_ss_input$mod_name, "(", m, "out of", length(all_mods), ") done.", "\n")
        
        # Remove to save storage:
        rm(mymod, save_ss_input)
        
      } # model config loop
  
      # Merge:
      save_fore = rbind(save_fore,
                        myfore$ForeCatch %>% mutate(stock = stock_name, ann_catch = ann_catch_type[k]) # same for every model config
      )
      save_bio = rbind(save_bio,
                       bind_rows(df_bio) %>% mutate(stock = stock_name, ann_catch = ann_catch_type[k])
      )
      save_Fval = rbind(save_Fval,
                        bind_rows(df_Fval) %>% mutate(stock = stock_name, ann_catch = ann_catch_type[k])
      )
      
    } # conditional if annual catch is different from NA
    
  } # stock loop

  # Save it:
  saveRDS(save_fore, file = file.path("SS_proj", ann_catch_type[k], "SS_catch_proj.rds"))
  saveRDS(save_bio, file = file.path("SS_proj", ann_catch_type[k], "SS_bio_proj.rds"))
  saveRDS(save_Fval, file = file.path("SS_proj", ann_catch_type[k], "SS_Fval_proj.rds"))
  
} # annual catch loop