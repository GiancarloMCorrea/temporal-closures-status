richards_growth <- function(# Initial mean length at age
                            init_LAA,
                            # Growth parameters
                            L1,
                            K,
                            Linf,
                            shape,
                            # Reference age:
                            age_L1,
                            # Length bins:
                            fish_sizes,
                            # Year fraction to grow:
                            fracyr,
                            # Ages (could be fraction):
                            agesfrac) {
  Lminp <- min(fish_sizes)
  n_ages <- length(init_LAA)
  n_lengths <- length(fish_sizes)
  
  out <- rep(NA, times = n_ages)
  mLAA  <- numeric(n_ages)
  b_len <- (L1 - Lminp) / age_L1
  
  for (a in seq_len(n_ages)) {
      
      if ((agesfrac[a] + fracyr) <= age_L1) {
        # linear growth before age_L1
        mLAA[a] <- Lminp + b_len * (agesfrac[a] + fracyr)
      } else {
        if (agesfrac[a] >= age_L1) {
          # only Richards growth curve
          if (a == n_ages) {
            # no growth for age plus group
            mLAA[a] <- init_LAA[a]
          } else {
            mLAA[a] <-
              ( init_LAA[a]^shape + (init_LAA[a]^shape - Linf^shape) * (exp(-K * fracyr) - 1) )^(1 / shape)
          }
        } else {
          # mixed linear + Richards growth
          last_linear <- Lminp + b_len * age_L1
          mLAA[a] <-
            ( last_linear^shape + (last_linear^shape - Linf^shape) * (exp(-K * (agesfrac[a] + fracyr - age_L1)) - 1) )^(1 / shape)
        }
      }
  }
  
  return(mLAA)
    
}

# -------------------------------------------------------------------------

lorenzen_M <- function(Ave_Size, L_inf, VBK, all_ages, 
                       natM_type, natM_M1, natM_ages) {
  
  if(natM_type == 2) {
    
    ref_age = natM_ages
    pos_ref = which(all_ages == natM_ages) # natM_ages should be integer
    L_ref = Ave_Size[pos_ref]
    L_M1 = natM_M1/log(L_ref/(L_ref + L_inf*(exp(VBK) - 1)))
    out_M = log(Ave_Size/(Ave_Size + L_inf*(exp(VBK) - 1))) * L_M1
    
  }
  
  if(natM_type == 6) {
    
    out_M = numeric(length(all_ages))
    natM_amin = natM_ages[1]
    natM_amax = natM_ages[2]
    
    # To match the SS3 style, we need to calculate M by groups: .00, .25, .50, .75
    round_ages = floor(all_ages)
    group_ages = all_ages %% 1
    unique_group = unique(group_ages)
    
    for(a in seq_along(unique_group)) {
    
      pos_sub_ages = which(group_ages == unique_group[a])
      sub_ages = round_ages[pos_sub_ages]
      pos_amin = which(sub_ages == natM_amin)
      pos_amax = which(sub_ages == natM_amax)
  
      Loren_temp2 <- L_inf * (exp(VBK) - 1)
      Loren_M1 <- natM_M1                   # target average M over the age range
      
      lr <- function(L) log(L / (L + Loren_temp2))
      L <- Ave_Size[pos_sub_ages]               # mean size at age, this season
      
      ## Scaler that makes mean M over natM_amin..natM_amax equal Loren_M1.
      ## Note: the numerator uses the UNCAPPED natM_amax, matching the C++.
      denom <- sum(lr(L[pos_amin:pos_amax]))
      Loren_temp <- (Loren_M1 * (natM_amax - natM_amin + 1)) / denom
      
      ## M at age 0..nages. lr() is negative and Loren_temp is negative, so M > 0.
      out_M[pos_sub_ages] <- lr(L) * Loren_temp
    
    } # loop age groups
    
  }
  
  return(out_M)
  
}

# -------------------------------------------------------------------------

construct_phi_matrix <- function(lengths, mLAA, SDatA) {
  
  Lminp <- min(lengths)
  Lmaxp <- max(lengths)
  n_lengths <- length(lengths)
  n_ages <- length(mLAA)
  
  # Initialize matrix
  phiMat <- matrix(0, nrow = n_lengths, ncol = n_ages)
  
  for (a in seq_len(n_ages)) {
    for (l in seq_len(n_lengths)) {
      
      if (l == 1) {
        # First length bin
        len_bin <- lengths[l+1] - lengths[l]
        Fac1 <- (Lminp + len_bin - mLAA[a]) / SDatA[a]
        phiMat[l, a] <- pnorm(Fac1)
        
      } else if (l == n_lengths) {
        # Last length bin
        Fac1 <- (Lmaxp - mLAA[a]) / SDatA[a]
        phiMat[l, a] <- 1 - pnorm(Fac1)
        
      } else {
        # Intermediate bins
        Ll1p <- lengths[l + 1]
        Llp  <- lengths[l]
        
        Fac1 <- (Ll1p - mLAA[a]) / SDatA[a]
        Fac2 <- (Llp  - mLAA[a]) / SDatA[a]
        
        phiMat[l, a] <- pnorm(Fac1) - pnorm(Fac2)
      }
    }
  }
  
  return(phiMat)
}


# -------------------------------------------------------------------------
# Recruitment function:
BH_fun = function(R_0, SSB_0, h_par, SSB_val) {
  annual_R <- 4*h_par*R_0*SSB_val/(SSB_0*(1-h_par) + SSB_val*(5*h_par - 1))
  return(annual_R)
}


# -------------------------------------------------------------------------
# Format DF for plotting:
format_df = function(my_df) {
  
  # Rename PSLS to FAD:
  my_df = my_df |> mutate(closed_flt = if_else(closed_flt == "PSLS", "dFAD", closed_flt))
  # Levels fleets:
  my_df = my_df |> mutate(closed_flt = factor(closed_flt, levels = c("dFAD", "All", "LL")))
  # Stocks:
  my_df = my_df |> mutate(stock = factor(stock, levels = c("BET", "YFT", "SKJ")))
  # Annual catch:
  my_df = my_df |> mutate(ann_catch = factor(ann_catch, levels = c("status-quo", "tac"), labels = c("Status-quo", "TAC")))
  # Redistribution as percentage:
  my_df = my_df %>% mutate(catch_dist_prop = catch_dist_prop*100)
  # Filter redistribution type:
  my_df = my_df %>% filter(catch_dist_type %in% c(NA, "year"))
  # Make factor variables:
  my_df = my_df %>% mutate(closed_flt = factor(closed_flt),
                           closed_end_day = factor(closed_end_day),
                           stock = factor(stock),
                           catch_dist_prop = factor(catch_dist_prop, levels = c("0", "50", "100")),
                           closed_qtr = factor(closed_qtr, 
                                                   levels = 1:n_qtrs,
                                                   labels = paste0("Season ", 1:n_qtrs)))
  # Return:
  return(my_df)
  
}

# -------------------------------------------------------------------------
# Format model config names
format_modname = function(my_df) {
  
  # YFT names:
  my_df = my_df %>% mutate(model = gsub(pattern = "22_ref_case_", replacement = "", x = model))
  # SKJ names:
  my_df = my_df %>% mutate(model = gsub(pattern = "rowth", replacement = "", x = model))

  # Return:
  return(my_df)
  
}


#=============================================================================
# calc_MSY.R
#
# Equilibrium MSY reference point calculation replicating the approach used
# internally by Stock Synthesis (SS3), for a seasonal/multi-morph model:
#   11 ages (0:10, age 10 = plus group), 22 fleets, 4 seasons, 4 morphs.
#
# ASSUMPTIONS (check these against your model before trusting results):
#  1. Morphs correspond 1:1 to birth seasons, i.e. morph m is only "born"
#     (recruited at age-0) during season m of each year. This is the
#     standard SS3 seasonal platoon setup when N_morph == N_seas. If your
#     morphs mean something else (e.g. sex, growth-pattern only), change
#     'birth_season' and the recruitment-entry logic below.
#  2. All fish age together at the start of season 1 each year (age
#     increments once per year, not once per season), regardless of which
#     season the fish were actually born in.
#  3. Spawning (SSB) is measured at the start of season 1, i.e. immediately
#     after the annual age increment and before any within-year mortality
#     or recruitment is applied.
#  4. Seasons are of equal duration (1/N_seas of a year).
#  5. Natural mortality M in mymod$endgrowth is already expressed as an
#     instantaneous rate PER SEASON (i.e. per 1/N_seas of a year) -- this
#     is how SS3 stores M in endgrowth for seasonal models. If your M is
#     annual, divide by N_seas before use, or adjust dt below.
#
# This script:
#   (A) extends prepare_for_MSY.R with the extra inputs needed for the SRR
#       and seasonal recruitment apportionment (best-effort extraction --
#       please verify field names against your r4ss version/model);
#   (B) defines build_SS_MSY_engine(), which builds the per-recruit
#       projection machinery (SPR/YPR for a given F-multiplier, plus the
#       stock-recruit relationship) for one set of model inputs;
#   (C) defines calc_SS_MSY(), which uses that engine to search over the
#       F-multiplier that maximizes equilibrium yield (MSY);
#   (D) defines SS_yield_curve(), a helper to compute/plot the full
#       equilibrium yield-vs-F curve using the same engine;
#   (E) shows example usage at the bottom.
#=============================================================================

#-----------------------------------------------------------------------------
# (A) EXTEND prepare_for_MSY.R -- additional inputs needed for MSY
#-----------------------------------------------------------------------------
# Run all of prepare_for_MSY.R first to get N_fleets, N_seas, N_morph,
# N_ages, agePlus, wtatage_flt, fecatage, selatage_flt, Matage, F_rel.
# Then add the following:

# Stock-recruit parameters -----------------------------------------------
# R0 = exp(mymod$parameters$Value[mymod$parameters$Label == "SR_LN(R0)"])
# h  = mymod$parameters$Value[grepl("steep", mymod$parameters$Label,
#                                    ignore.case = TRUE)][1]
# SR_type = "BH"   # change to "Ricker" if your model uses a Ricker SRR
#
# Recruitment distribution among seasons/morphs --------------------------
# In many seasonal SS3 models this is stored in mymod$recruitment_dist
# (one row per season, with a column giving the fraction of recruits
# assigned to that season). Inspect str(mymod$recruitment_dist) and adjust
# the filter/column names below to match your model/r4ss version.
#
# rec_dist_dat = mymod$recruitment_dist
# if (!is.null(rec_dist_dat)) {
#   Rseas_prop = rec_dist_dat %>% filter(Yr == mymod$endyr) %>%
#     arrange(Seas) %>% pull(Value)
#   Rseas_prop = Rseas_prop / sum(Rseas_prop)
# } else {
#   Rseas_prop = rep(1 / N_seas, N_seas)   # PLACEHOLDER -- replace with the
#   warning("mymod$recruitment_dist not found -- using equal recruitment ",
#           "across seasons. Please supply the correct Rseas_prop vector.")
# }
#
# Mapping of morphs to birth season (default: morph m born in season m;
# change if your morph/season correspondence differs):
# birth_season = 1:N_morph


#-----------------------------------------------------------------------------
# (B) BUILD THE PER-RECRUIT / EQUILIBRIUM PROJECTION ENGINE
#-----------------------------------------------------------------------------
# build_SS_MSY_engine returns a list of functions (get_per_recruit, Req_fn,
# eq_yield) plus SPR0/SSB0, all closed over one fixed set of model inputs.
# This is shared by calc_SS_MSY() (which searches for MSY) and
# SS_yield_curve() (which just evaluates yield at a grid of F-multipliers),
# so the population-dynamics code is written and tested only once.
#
# Arguments:
#   N_fleets, N_seas, N_morph, N_ages, agePlus : integers as in
#       prepare_for_MSY.R
#   wtatage_flt   [N_fleets, N_seas, N_morph, N_ages] fishery weight-at-age
#   selatage_flt  [N_fleets, N_seas, N_morph, N_ages] selectivity-at-age
#   Matage        [N_seas, N_morph, N_ages]           M per season (rate)
#   fecatage      [N_morph, N_ages]                   fecundity-at-age
#   F_rel         [N_seas, N_fleets]                  relative F apportionment
#                                                      (sums to 1 overall)
#   Rseas_prop    [N_morph]  proportion of annual recruits entering per
#                             morph/birth-season (sums to 1)
#   birth_season  [N_morph]  season index in which each morph recruits
#                             (default 1:N_morph)
#   h, R0         steepness and virgin recruitment of the stock-recruit
#                 relationship
#   SR_type       "BH" (Beverton-Holt, default) or "Ricker"
#
# NOTE ON METHOD: SPR/YPR are computed exactly in closed form (a single
# recruit cohort traced season-by-season from birth to the plus group,
# with the plus group's infinite lifetime handled via a geometric-series
# formula) rather than by iterating an age-structured population to
# equilibrium. This is exact -- no burn-in/convergence approximation.
#-----------------------------------------------------------------------------

build_SS_MSY_engine = function(N_fleets, N_seas, N_morph, N_ages,
                               wtatage_flt, selatage_flt, Matage, fecatage,
                               F_rel, Rseas_prop, birth_season = 1:N_morph,
                               h, R0, SR_type = "BH") {
  
  dt = 1 / N_seas   # length of one season, in years
  
  # ---- exact (closed-form) per-recruit calculation for a given F-multiplier
  #
  # For fixed F (no density dependence), a single recruit cohort's
  # survivorship from birth to the plus group is a deterministic, finite
  # chain of season-by-season survivals -- no iteration/convergence needed.
  # The only part that is nominally infinite is the plus group (fish
  # accumulate there indefinitely), but because the same seasonal Z pattern
  # repeats every year once a fish reaches the plus group, that lifetime
  # tail is a geometric series with a closed-form sum: numbers settle to
  # N_enter / (1 - S_plus_annual), and the same factor scales the plus
  # group's lifetime contribution to SPR and YPR.
  get_per_recruit = function(Fmult) {
    
    # total mortality and survival for every age/season/morph, computed once
    Z = array(0, dim = c(N_ages, N_seas, N_morph))
    for (a in 1:N_ages) {
      for (s in 1:N_seas) {
        for (m in 1:N_morph) {
          Z[a, s, m] = Matage[s, m, a] +
            Fmult * sum(F_rel[s, ] * selatage_flt[, s, m, a])
        }
      }
    }
    Surv = exp(-Z * dt)
    
    # yield (in weight) generated in one season from a starting abundance n
    # at age index a, season s, morph m
    season_ypr = function(n, a, s, m) {
      if (n <= 0 || Z[a, s, m] <= 0) return(0)
      yield = 0
      for (f in 1:N_fleets) {
        Ff = Fmult * F_rel[s, f] * selatage_flt[f, s, m, a]
        Catch_n = (Ff / Z[a, s, m]) * n * (1 - Surv[a, s, m])
        yield = yield + Catch_n * wtatage_flt[f, s, m, a]
      }
      yield
    }
    
    SPR = 0
    YPR = 0
    
    for (m in 1:N_morph) {
      bs = birth_season[m]
      n = Rseas_prop[m]   # numbers entering at age 0, season bs
      
      # ---- partial birth year: age 0, from its birth season to year-end
      for (s in bs:N_seas) {
        YPR = YPR + season_ypr(n, a = 1, s = s, m = m)   # a index 1 = age 0
        n = n * Surv[1, s, m]
      }
      
      # ---- full years for ages 1 .. (agePlus - 1)
      if (N_ages > 2) {
        for (a_idx in 2:(N_ages - 1)) {
          SPR = SPR + n * fecatage[m, a_idx]   # measured at start of year
          for (s in 1:N_seas) {
            YPR = YPR + season_ypr(n, a = a_idx, s = s, m = m)
            n = n * Surv[a_idx, s, m]
          }
        }
      }
      
      # ---- plus group (age index N_ages == agePlus): infinite tail,
      #      collapsed via the geometric-series closed form
      a_idx = N_ages
      S_plus_annual = prod(Surv[a_idx, , m])   # one year's survival there
      tail_factor = 1 / (1 - S_plus_annual)
      
      SPR = SPR + n * fecatage[m, a_idx] * tail_factor
      
      n_unit = 1
      ypr_one_year_plus = 0
      for (s in 1:N_seas) {
        ypr_one_year_plus = ypr_one_year_plus + season_ypr(n_unit, a = a_idx, s = s, m = m)
        n_unit = n_unit * Surv[a_idx, s, m]
      }
      YPR = YPR + n * ypr_one_year_plus * tail_factor
    }
    
    list(SPR = SPR, YPR = YPR)
  }
  
  # ---- unfished reference (Fmult = 0)
  SPR0 = get_per_recruit(0)$SPR
  SSB0 = R0 * SPR0
  
  # ---- equilibrium recruitment implied by a given SPR, via the SRR
  Req_fn = function(SPR) {
    if (SR_type == "BH") {
      Req = (4 * h * R0 * SPR - (1 - h) * SSB0) / ((5 * h - 1) * SPR)
    } else if (SR_type == "Ricker") {
      # NOTE: verify this steepness parameterization against your SS3
      # version's manual before relying on it -- Ricker steepness forms
      # vary across implementations. Solved by root-finding since there is
      # no simple closed-form analog to the BH per-recruit formula here.
      f = function(R) {
        SSB = R * SPR
        (SSB / SSB0) * R0 * exp((1 / 0.8) * log(5 * h) * (1 - SSB / SSB0)) - R
      }
      Req = tryCatch(uniroot(f, lower = 1e-8, upper = 10 * R0)$root,
                     error = function(e) 0)
    } else {
      stop("SR_type must be 'BH' or 'Ricker'")
    }
    max(Req, 0)
  }
  
  # ---- equilibrium yield, SSB, recruitment as a function of F-multiplier
  eq_yield = function(Fmult) {
    pr = get_per_recruit(Fmult)
    Req = Req_fn(pr$SPR)
    list(Yield = Req * pr$YPR, Req = Req, SPR = pr$SPR, SSB = Req * pr$SPR)
  }
  
  list(get_per_recruit = get_per_recruit, Req_fn = Req_fn, eq_yield = eq_yield,
       SPR0 = SPR0, SSB0 = SSB0)
}


#-----------------------------------------------------------------------------
# (C) MSY SEARCH
#-----------------------------------------------------------------------------
# calc_SS_MSY builds the engine above and searches over the F-multiplier
# (applied uniformly to F_rel, i.e. all fleets/seasons scaled together, as
# SS3 does) to find the value that maximizes equilibrium yield.
#
# Extra argument beyond build_SS_MSY_engine():
#   Fmult_range  search range for the F-multiplier (default c(0.001, 5))
#
# Returns a list with MSY, the F-multiplier at MSY (and its breakdown by
# fleet/season), SSBmsy, SSB0, SPR at MSY, SPR0, Rmsy, R0.
#-----------------------------------------------------------------------------

calc_SS_MSY = function(N_fleets, N_seas, N_morph, N_ages, 
                       wtatage_flt, selatage_flt, Matage, fecatage,
                       F_rel, Rseas_prop, birth_season = 1:N_morph,
                       h, R0, SR_type = "BH",
                       Fmult_range = c(0.001, 5)) {
  
  eng = build_SS_MSY_engine(N_fleets, N_seas, N_morph, N_ages, 
                            wtatage_flt, selatage_flt, Matage, fecatage,
                            F_rel, Rseas_prop, birth_season,
                            h, R0, SR_type)
  
  obj_fn = function(Fmult) -eng$eq_yield(Fmult)$Yield
  opt = optimize(obj_fn, interval = Fmult_range, tol = 1e-6)
  Fmsy_mult = opt$minimum
  msy_res = eng$eq_yield(Fmsy_mult)
  
  list(
    MSY                = msy_res$Yield,
    Fmsy_mult          = Fmsy_mult,
    Fmsy_byfleetseason = Fmsy_mult * F_rel,   # absolute F per fleet/season
    SSBmsy             = msy_res$SSB,
    SSB0               = eng$SSB0,
    SSBmsy_SSB0        = msy_res$SSB / eng$SSB0,
    Rmsy               = msy_res$Req,
    R0                 = R0,
    SPR_at_Fmsy        = msy_res$SPR,
    SPR0               = eng$SPR0
  )
}


#-----------------------------------------------------------------------------
# (D) OPTIONAL: full equilibrium yield curve, for plotting/diagnostics
#-----------------------------------------------------------------------------
# Evaluates equilibrium yield (and SSB, recruitment) over a grid of
# F-multipliers, reusing a single engine build. Useful to visualize the
# yield curve around Fmsy, or to sanity-check calc_SS_MSY()'s optimizer.
#-----------------------------------------------------------------------------

SS_yield_curve = function(Fmult_vec = seq(0, 2, length.out = 40),
                          N_fleets, N_seas, N_morph, N_ages, 
                          wtatage_flt, selatage_flt, Matage, fecatage,
                          F_rel, Rseas_prop, birth_season = 1:N_morph,
                          h, R0, SR_type = "BH") {
  
  eng = build_SS_MSY_engine(N_fleets, N_seas, N_morph, N_ages, 
                            wtatage_flt, selatage_flt, Matage, fecatage,
                            F_rel, Rseas_prop, birth_season,
                            h, R0, SR_type)
  
  res = lapply(Fmult_vec, function(fm) {
    out = eng$eq_yield(fm)
    data.frame(Fmult = fm, Yield = out$Yield, SSB = out$SSB, Req = out$Req)
  })
  do.call(rbind, res)
}


#-----------------------------------------------------------------------------
# (E) EXAMPLE USAGE
#-----------------------------------------------------------------------------
# msy_out = calc_SS_MSY(
#   N_fleets = N_fleets, N_seas = N_seas, N_morph = N_morph,
#   N_ages = N_ages, agePlus = agePlus,
#   wtatage_flt = wtatage_flt, selatage_flt = selatage_flt,
#   Matage = Matage, fecatage = fecatage,
#   F_rel = F_rel, Rseas_prop = Rseas_prop, birth_season = birth_season,
#   h = h, R0 = R0, SR_type = SR_type,
#   Fmult_range = c(0.001, 5)
# )
#
# print(msy_out$MSY)
# print(msy_out$Fmsy_byfleetseason)
# print(msy_out$SSBmsy_SSB0)
#
# # Yield curve, e.g. to plot near Fmsy:
# yc = SS_yield_curve(
#   Fmult_vec = seq(0, 2 * msy_out$Fmsy_mult, length.out = 30),
#   N_fleets = N_fleets, N_seas = N_seas, N_morph = N_morph,
#   N_ages = N_ages, agePlus = agePlus,
#   wtatage_flt = wtatage_flt, selatage_flt = selatage_flt,
#   Matage = Matage, fecatage = fecatage,
#   F_rel = F_rel, Rseas_prop = Rseas_prop, birth_season = birth_season,
#   h = h, R0 = R0, SR_type = SR_type
# )
# plot(yc$Fmult, yc$Yield, type = "l", xlab = "F multiplier", ylab = "Equilibrium yield")
# abline(v = msy_out$Fmsy_mult, lty = 2)


# -------------------------------------------------------------------------
# Make plot difference with points, median, and quantiles:

my_summ_plot = function(my_data, var_label = "SSB", remove_shape = FALSE, width_1 = 0.5) {

  summary_dat <- my_data %>%
    group_by(
      stock,
      ann_catch,
      closed_qtr,
      closed_flt,
      closed_end_day,
      catch_dist_prop
    ) %>%
    summarise(
      median = median(perc_diff, na.rm = TRUE),
      q05 = quantile(perc_diff, 0.05, na.rm = TRUE),
      q95 = quantile(perc_diff, 0.95, na.rm = TRUE),
      .groups = "drop"
    )
  
  # y-limits per stock, based on what is actually plotted (q05 / q95),
  # with a small expansion
  stock_lims <- summary_dat %>%
    group_by(stock) %>%
    summarise(
      lo = min(q05, na.rm = TRUE),
      hi = max(q95, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      pad = 0.05 * (hi - lo),
      lo = lo - pad,
      hi = hi + pad
    )
  
  # Row order in facet_nested follows stock then ann_catch, so build one
  # scale per row (stock x ann_catch combination), in that order
  row_combos <- summary_dat %>%
    distinct(stock, ann_catch) %>%
    arrange(stock, ann_catch) %>%
    left_join(stock_lims, by = "stock")
  
  y_scales <- lapply(seq_len(nrow(row_combos)), function(i) {
    scale_y_continuous(
      limits = c(row_combos$lo[i], row_combos$hi[i]),
      breaks = \(x) pretty(x),
      expand = expansion(mult = 0)
    )
  })
  
  # Make plot:
  p1 = ggplot(
      data = my_data,
      aes(
        x = catch_dist_prop,
        y = perc_diff,
        colour = closed_end_day,
        shape = closed_flt,
        group = interaction(closed_flt, closed_end_day)
      )
    ) +
    # All assessment-grid models
    # geom_point(
    #   position = position_jitterdodge(
    #     jitter.width = 0.1,
    #     dodge.width = width_1
    #   ),
    #   alpha = 0.20,
    #   size = 1
    # ) +
    # 5th–95th percentile across models
    geom_errorbar(
      data = summary_dat,
      aes(
        x = catch_dist_prop,
        ymin = q05,
        ymax = q95,
        colour = closed_end_day,
        group = interaction(closed_flt, closed_end_day)
      ),
      position = position_dodge(width = width_1),
      width = 0,
      linewidth = 0.5,
      inherit.aes = FALSE
    ) +
    # Median across models
    geom_point(
      data = summary_dat,
      aes(
        x = catch_dist_prop,
        y = median,
        colour = closed_end_day,
        shape = closed_flt,
        group = interaction(closed_flt, closed_end_day)
      ),
      position = position_dodge(width = width_1),
      size = 2,
      inherit.aes = FALSE
    ) +
    scale_color_manual(values = c(
      "45" = "#30598a",
      "59" = "#72bfed",
      "72" = "#e27a37",
      "90" = "#f1b873"
    )) +    
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      colour = "grey40"
    ) +
    scale_y_continuous(breaks = \(x) pretty(x)) +
    # facet_grid2(stock ~ closed_qtr, scales = "free_y") +
    facet_nested(stock + ann_catch ~ closed_qtr,
                 scales = "free_y",
                 independent = "none") +
    facetted_pos_scales(y = y_scales) +
    labs(
      x = "F redistribution (%)",
      y = paste0("Change in ", var_label, " (%)"),
      shape = "Closed fleet group:",
      colour = "Number of closed days:"
    ) +
    theme_bw() +
    guides(
      colour = guide_legend(order = 1),
      shape  = guide_legend(order = 2)
    ) +
    theme(
      legend.position = "bottom",
      legend.box = "vertical",
      legend.spacing.y = unit(0, "pt"),
      legend.margin = margin(0, 0, 0, 0),
      strip.background = element_rect(
        fill = "transparent",
        colour = "black"
      ),
      panel.grid.minor = element_blank(),
      strip.text = element_text(size = 10, face = "bold"),
      axis.text.y = element_text(size = 9)
    )
  
  if(remove_shape) {
    p1 = p1 + 
      guides(shape = "none")
  }

  return(p1)
  
}
