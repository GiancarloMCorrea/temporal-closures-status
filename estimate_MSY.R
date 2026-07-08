# =============================================================================
# estimate_MSY.R
#
# Estimate MSY reference points (MSY, Fmsy, SSBmsy, SSB0) for a single Stock
# Synthesis model configuration ('my_input', i.e. one element of
# save_ss_input[[m]] as used in 4_closure_sims.R).
#
# LOGIC
# -----
# 4_closure_sims.R is a *catch-driven* engine: it takes an annual catch
# target, splits it across fleet/quarter/day using fixed proportions
# (catch_flt_prop, catch_flt_seas_prop), and solves daily F by bisection to
# hit that catch.
#
# MSY estimation needs the opposite: an *F-driven* engine. We:
#   1. Fix a relative fishing pattern across fleet x quarter x day
#      (rel_effort). By default this is derived from the SAME proportions
#      used for status-quo catch allocation (catch_flt_prop x
#      catch_flt_seas_prop), which is a standard simplifying assumption:
#      relative effort/catch shares across fleets and seasons stay constant
#      as overall fishing intensity scales up or down.
#   2. Scale rel_effort by a single scalar Fmult (the "fully-selected F"
#      multiplier) and project the population forward with NO closures,
#      using the same daily Baranov / M schedule, BH recruitment, and
#      plus-group logic as the main sim, until SSB reaches (approximate)
#      equilibrium.
#   3. Record the equilibrium annual yield and SSB for that Fmult.
#   4. Use optimize() over Fmult to find the value that maximizes
#      equilibrium annual yield. That yield is MSY; the SSB at that Fmult
#      is SSBmsy; the Fmult itself is Fmsy (relative to rel_effort).
#
# NOTE ON rel_effort: if you have a better estimate of the relative F-at-age
# pattern by fleet (e.g., averaged terminal-year F_track from a status-quo
# run), pass it in as `rel_effort` instead of relying on the default built
# from catch proportions. It must have dims (n_fleets, n_qtrs, n_days_qtr)
# and need not sum to 1 (it gets normalized internally).
#
# REQUIRED FIELDS IN my_input (same as used inside 4_closure_sims.R's with()):
#   n_fleets, n_qtrs, n_days_qtr, n_ages, n_sages, all_new_ages
#   N_init, sel_at_age, wt_at_age, wt_at_age_flt, mat_at_age
#   M_track, dt, rec_qtr, rec_factor, BH_fun, R0, SSB0, h_par
#   catch_flt_prop, catch_flt_seas_prop
# =============================================================================


# -----------------------------------------------------------------------
# Build the default relative fishing-effort pattern (fleet x quarter x day)
# from the same catch apportionment used for status-quo scenarios.
# Returned array is normalized to sum to 1, so Fmult ~ an overall
# fully-selected-F scalar.
# -----------------------------------------------------------------------
build_rel_effort = function(catch_flt_prop, catch_flt_seas_prop,
                             n_fleets, n_qtrs, n_days_qtr) {

  rel_effort = array(NA_real_, dim = c(n_fleets, n_qtrs, n_days_qtr))

  for (f in 1:n_fleets) {
    for (q in 1:n_qtrs) {
      # spread each fleet-quarter share evenly across the days in that quarter:
      rel_effort[f, q, ] = catch_flt_prop[f] * catch_flt_seas_prop[q, f] / n_days_qtr
    }
  }

  rel_effort = rel_effort / sum(rel_effort) # normalize
  return(rel_effort)
}


# -----------------------------------------------------------------------
# Deterministic daily/quarterly projection under a FIXED F multiplier
# (no closures). Runs until SSB stabilizes (or n_proj_yrs is reached) and
# returns the equilibrium annual yield + SSB.
#
# Mirrors the N-dynamics, plus-group aggregation, and BH recruitment logic
# in 4_closure_sims.R, but is F-driven (no daily bisection needed), and
# keeps only the current N-at-age state in memory (not a full N_track
# array), since this gets called many times inside optimize().
# -----------------------------------------------------------------------
project_dynamics = function(my_input, Fmult, rel_effort,
                             n_proj_yrs = 150, tol = 1e-5, min_yrs = 15) {

  with(my_input, {

    # --- Initialize N-at-age state (same seeding as 4_closure_sims.R) ------
    N_state = rep(NA_real_, n_sages)
    for (k in 1:n_ages) {
      N_state[(4 * (k - 1) + 2):(4 * (k - 1) + 5)] = rev(N_init[, k])
    }
    SSB_start = sum(N_state * wt_at_age[1, ] * mat_at_age[1, ], na.rm = TRUE)
    N_state[1] = rec_qtr[1] * rec_factor * BH_fun(R0, SSB0, h_par, SSB_start)

    M_d = M_track * dt

    SSB_prev   = NA_real_
    SSB_last   = NA_real_
    yield_last = NA_real_
    converged  = FALSE

    for (y in 1:n_proj_yrs) {

      yield_yr = 0

      for (q in 1:n_qtrs) {
        for (d in 1:n_days_qtr) {

          # Total F-at-age this day (sum across fleets):
          F_age = numeric(n_sages)
          for (f in 1:n_fleets) {
            F_age = F_age + Fmult * rel_effort[f, q, d] * sel_at_age[f, d, ]
          }
          Z_d = F_age + M_d

          # Catch (yield) by fleet via Baranov equation:
          for (f in 1:n_fleets) {
            F_f_age = Fmult * rel_effort[f, q, d] * sel_at_age[f, d, ]
            wt_f = wt_at_age_flt[f, d, ]
            C_f = sum((F_f_age / Z_d) * N_state * (1 - exp(-Z_d)) * wt_f, na.rm = TRUE)
            yield_yr = yield_yr + C_f
          }

          # Update N to next day/quarter/year:
          next_n = N_state * exp(-Z_d)

          if (d == n_days_qtr) { # last day of quarter -> age/quarter transition
            plus_n  = next_n[n_sages] + next_n[n_sages - 1]
            next_n  = next_n[-c(n_sages - 1, n_sages)]
            next_n  = c(next_n, plus_n)
            next_n  = c(NA, next_n) # re-pad first slot (recruits), matches original
            SSB_d   = sum(next_n * wt_at_age[d, ] * mat_at_age[d, ], na.rm = TRUE)

            rec_q_next = if (q == n_qtrs) 1 else q + 1
            rec_d = rec_qtr[rec_q_next] * rec_factor * BH_fun(R0, SSB0, h_par, SSB_d)
            next_n[1] = rec_d
            N_state = next_n
          } else {
            N_state = next_n
          }

        } # day
      } # quarter

      # SSB at the start of the following year -- equilibrium check:
      SSB_new    = sum(N_state * wt_at_age[1, ] * mat_at_age[1, ], na.rm = TRUE)
      yield_last = yield_yr
      SSB_last   = SSB_new

      if (!is.na(SSB_prev) && y > min_yrs) {
        rel_change = abs(SSB_new - SSB_prev) / SSB_prev
        if (rel_change < tol) {
          converged = TRUE
          break
        }
      }
      SSB_prev = SSB_new

    } # year

    list(SSB_last = SSB_last, yield_last = yield_last, converged = converged,
         n_yrs_run = y)
  })
}


# -----------------------------------------------------------------------
# Main user-facing function: estimate MSY reference points for one model
# configuration (my_input).
#
# Arguments:
#   my_input     - list, one element of save_ss_input (as in 4_closure_sims.R)
#   rel_effort   - optional custom array (n_fleets, n_qtrs, n_days_qtr) of
#                  relative fishing effort/F. Defaults to a pattern built
#                  from catch_flt_prop x catch_flt_seas_prop.
#   n_proj_yrs   - max years to project toward equilibrium (default 150)
#   F_range      - search range for the fully-selected F multiplier
#   tol          - relative SSB change (year over year) treated as converged
#   yield_curve  - if TRUE, also returns a data.frame of yield/SSB across a
#                  grid of F values, for diagnostic plotting
#   n_curve_points - number of points in the yield curve grid
#
# Returns a list: MSY, Fmsy, SSBmsy, SSB0 (unfished equilibrium SSB),
#                 converged (logical), rel_effort (the pattern used),
#                 and optionally yield_curve.
# -----------------------------------------------------------------------
estimate_MSY = function(my_input,
                         rel_effort = NULL,
                         n_proj_yrs = 150,
                         F_range = c(1e-4, 3),
                         tol = 1e-5,
                         yield_curve = FALSE,
                         n_curve_points = 25) {

  if (is.null(rel_effort)) {
    rel_effort = with(my_input, build_rel_effort(catch_flt_prop, catch_flt_seas_prop,
                                                  n_fleets, n_qtrs, n_days_qtr))
  }

  # Objective function: equilibrium annual yield given an F multiplier
  eq_yield = function(Fmult) {
    out = project_dynamics(my_input, Fmult = Fmult, rel_effort = rel_effort,
                            n_proj_yrs = n_proj_yrs, tol = tol)
    out$yield_last
  }

  opt = optimize(eq_yield, interval = F_range, maximum = TRUE, tol = tol)

  Fmsy = opt$maximum
  MSY  = opt$objective

  # Re-run at Fmsy to also grab equilibrium SSB + convergence flag:
  eq_at_Fmsy = project_dynamics(my_input, Fmult = Fmsy, rel_effort = rel_effort,
                                 n_proj_yrs = n_proj_yrs, tol = tol)

  # Unfished equilibrium (Fmult = 0), for context (SSB0 reference):
  eq_unfished = project_dynamics(my_input, Fmult = 0, rel_effort = rel_effort,
                                  n_proj_yrs = n_proj_yrs, tol = tol)

  out = list(
    MSY        = MSY,
    Fmsy       = Fmsy,
    SSBmsy     = eq_at_Fmsy$SSB_last,
    SSB0       = eq_unfished$SSB_last,
    converged  = eq_at_Fmsy$converged & eq_unfished$converged,
    rel_effort = rel_effort
  )

  if (yield_curve) {
    Fs = seq(F_range[1], F_range[2], length.out = n_curve_points)
    curve_list = lapply(Fs, function(FF) {
      r = project_dynamics(my_input, Fmult = FF, rel_effort = rel_effort,
                            n_proj_yrs = n_proj_yrs, tol = tol)
      data.frame(Fmult = FF, yield = r$yield_last, SSB = r$SSB_last,
                 converged = r$converged)
    })
    out$yield_curve = do.call(rbind, curve_list)
  }

  # Sanity warning if optimum sits at the edge of F_range (search range likely too narrow):
  if (isTRUE(all.equal(Fmsy, F_range[1])) || isTRUE(all.equal(Fmsy, F_range[2]))) {
    warning("Fmsy landed on the edge of F_range = c(", F_range[1], ", ", F_range[2],
            "). Widen F_range and re-run to make sure this is a true interior optimum.")
  }
  if (!out$converged) {
    warning("SSB did not converge within n_proj_yrs = ", n_proj_yrs,
            ". Increase n_proj_yrs and/or relax tol.")
  }

  return(out)
}


# -----------------------------------------------------------------------
# Convenience wrapper: estimate MSY for every model configuration of a
# given stock (i.e., every element of save_ss_input, or a subset of them),
# returning a tidy data.frame ready to merge back into your pipeline
# (e.g., to populate my_input$MSY, used by ann_catch_type == 'msy' in
# 4_closure_sims.R).
# -----------------------------------------------------------------------
estimate_MSY_stock = function(save_ss_input, these_mods = NULL, ...) {

  if (is.null(these_mods)) these_mods = seq_along(save_ss_input)

  res_list = lapply(these_mods, function(m) {
    my_input = save_ss_input[[m]]
    r = estimate_MSY(my_input, ...)
    data.frame(mod_i     = m,
               mod_name  = my_input$mod_name,
               MSY       = r$MSY,
               Fmsy      = r$Fmsy,
               SSBmsy    = r$SSBmsy,
               SSB0      = r$SSB0,
               depletion_msy = r$SSBmsy / r$SSB0,
               converged = r$converged)
  })

  do.call(rbind, res_list)
}


# =============================================================================
# EXAMPLE USAGE
# =============================================================================
# source("estimate_MSY.R")
#
# load(file.path("inputs", paste0("SS_input_", stock_name, ".RData")))
#
# # Single model config:
# res = estimate_MSY(save_ss_input[[1]], yield_curve = TRUE)
# res$MSY; res$Fmsy; res$SSBmsy; res$SSB0
#
# # Diagnostic yield curve:
# plot(res$yield_curve$Fmult, res$yield_curve$yield, type = "l",
#      xlab = "F multiplier", ylab = "Equilibrium yield (t)")
# abline(v = res$Fmsy, col = "red", lty = 2)
#
# # All model configs for a stock, ready to merge into mod_info / save as a
# # lookup table (e.g. saveRDS(msy_tab, file.path("inputs", paste0("MSY_", stock_name, ".rds")))):
# msy_tab = estimate_MSY_stock(save_ss_input)
#
# # Then, before running 4_closure_sims.R scenarios, attach MSY to each
# # my_input so `if(ann_catch_type == 'msy') ann_catch = MSY` works:
# for (m in seq_along(save_ss_input)) {
#   save_ss_input[[m]]$MSY = msy_tab$MSY[msy_tab$mod_i == m]
# }
# =============================================================================
