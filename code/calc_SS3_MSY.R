# =============================================================================
# calc_SS3_MSY.R
#
# Compute MSY-based reference points for a seasonal, multi-fleet, age-
# structured stock using the equilibrium per-recruit approach used
# internally by Stock Synthesis (SS3) for its "Benchmark" (MSY) calculations
# (https://github.com/nmfs-ost/ss3-source-code).
#
# Method summary (mirrors SS3's internal logic):
#   1. Fleet/season fishing mortality is expressed as an overall scalar
#      ("Fmult") applied to a fixed pattern of relative F by season and
#      fleet (relF) -- e.g. taken from a reference period. This is exactly
#      how SS3's benchmark/MSY module scales F: one multiplier times a
#      fixed fleet-apportionment pattern.
#   2. For a given Fmult, a single cohort (starting at 1 recruit) is grown
#      through the seasons within a year, accumulating natural and fishing
#      mortality season-by-season (Baranov catch equation per fleet), then
#      aged into the next year. The plus-group is closed with the standard
#      equilibrium geometric-series solution.
#   3. This gives equilibrium spawning biomass-per-recruit (SPR) and
#      yield-per-recruit (YPR, overall and by fleet).
#   4. A Beverton-Holt stock-recruit curve (parameterized with steepness h
#      and virgin recruitment R0) converts SPR into equilibrium recruitment,
#      which scales SPR/YPR into equilibrium SSB and equilibrium yield.
#   5. Fmult is searched (via 1-D optimization) to maximize equilibrium
#      yield -> MSY, Fmsy, SSBmsy, SPRmsy, and the corresponding fleet- and
#      season-specific F's and catches.
#
# Movement / areas are ignored (single-area model), as requested.
# =============================================================================

# ------------------------------------------------------------------------
# Helper: expand a scalar / vector-by-age / matrix input into a full
# [nages x nseasons] matrix.
# ------------------------------------------------------------------------
.expand_to_mat <- function(x, nages, nseasons, per_season_total = TRUE, name = "x") {
  # per_season_total = TRUE means: if x is given as a single annual value
  # (scalar or by-age vector), it is interpreted as an ANNUAL total and is
  # divided evenly across seasons (appropriate for natural mortality M).
  # Set to FALSE to instead repeat the same value in every season
  # (appropriate for weight-at-age, maturity, fecundity).
  if (is.matrix(x)) {
    if (!all(dim(x) == c(nages, nseasons))) {
      stop(sprintf("%s: matrix must be dim [nages x nseasons] = [%d x %d]",
                    name, nages, nseasons))
    }
    return(x)
  }
  if (length(x) == 1) {
    x <- rep(x, nages)
  }
  if (length(x) != nages) {
    stop(sprintf("%s: length must be 1, nages (%d), or a full [nages x nseasons] matrix",
                  name, nages))
  }
  if (per_season_total) {
    mat <- matrix(x / nseasons, nrow = nages, ncol = nseasons)
  } else {
    mat <- matrix(x, nrow = nages, ncol = nseasons)
  }
  mat
}

# ------------------------------------------------------------------------
# Core per-recruit equilibrium calculation for one value of Fmult.
# ------------------------------------------------------------------------
.equil_per_recruit <- function(Fmult, M_mat, waa_mat, fec_mat, sel_arr, relF_mat,
                                nages, nseasons, nfleets,
                                spawn_season, spawn_frac, plus_group) {

  # --- Season-specific total mortality Z[a, s] and fleet-specific F[a, s, f]
  Z_mat   <- matrix(0, nages, nseasons)
  F_arr   <- array(0, dim = c(nages, nseasons, nfleets))
  for (a in 1:nages) {
    for (s in 1:nseasons) {
      Fvec <- Fmult * relF_mat[s, ] * sel_arr[a, s, ]   # length nfleets
      F_arr[a, s, ] <- Fvec
      Z_mat[a, s] <- M_mat[a, s] + sum(Fvec)
    }
  }

  # --- Annual survival at age (product of within-year seasonal survivals)
  S_annual <- exp(-rowSums(Z_mat))

  # --- Equilibrium numbers-at-age per recruit (start of year), closing the
  #     plus group with the standard geometric-series equilibrium solution.
  N_eq <- numeric(nages)
  N_eq[1] <- 1
  if (nages > 1) {
    for (a in 2:nages) {
      if (a < nages) {
        N_eq[a] <- N_eq[a - 1] * S_annual[a - 1]
      } else {
        # last age class
        entering <- N_eq[a - 1] * S_annual[a - 1]
        if (plus_group) {
          if (S_annual[nages] >= 1) stop("Plus-group survival >= 1; check M/F inputs.")
          N_eq[a] <- entering / (1 - S_annual[nages])
        } else {
          N_eq[a] <- entering
        }
      }
    }
  }

  # --- Walk each age's cohort through its seasons to get SPR, YPR (total
  #     and by fleet), using N_eq[a] as the start-of-year abundance.
  SBPR      <- 0
  YPR_fleet <- numeric(nfleets)
  BPR_start <- 0  # biomass-per-recruit at start of year (season 1), for B0/Bmsy

  for (a in 1:nages) {
    Nseason <- N_eq[a]
    BPR_start <- BPR_start + Nseason * waa_mat[a, 1]

    for (s in 1:nseasons) {
      Z <- Z_mat[a, s]
      Fv <- F_arr[a, s, ]

      if (Z > 0) {
        catch_num_fleet <- Nseason * (Fv / Z) * (1 - exp(-Z))
      } else {
        catch_num_fleet <- rep(0, nfleets)
      }
      YPR_fleet <- YPR_fleet + catch_num_fleet * waa_mat[a, s]

      if (s == spawn_season) {
        SBPR <- SBPR + Nseason * exp(-Z * spawn_frac) * fec_mat[a, s]
      }

      Nseason <- Nseason * exp(-Z)   # survivors into next season
    }
  }

  list(SPR = SBPR,
       YPR_total = sum(YPR_fleet),
       YPR_fleet = YPR_fleet,
       BPR = BPR_start,
       N_eq = N_eq,
       Z_mat = Z_mat,
       F_arr = F_arr)
}

# ------------------------------------------------------------------------
# Equilibrium recruitment from Beverton-Holt stock-recruit curve,
# parameterized with steepness (h) and virgin recruitment (R0).
# ------------------------------------------------------------------------
.equil_recruitment <- function(SPR, SPR0, h, R0) {
  ratio <- SPR / SPR0
  num <- 4 * h * ratio - (1 - h)
  den <- (5 * h - 1) * ratio
  R_eq <- ifelse(den > 0, R0 * num / den, 0)
  R_eq[R_eq < 0 | !is.finite(R_eq)] <- 0
  R_eq
}

# =============================================================================
# Main user-facing function
# =============================================================================
#' Calculate MSY reference points (SS3-style) for a seasonal, multi-fleet
#' age-structured stock.
#'
#' @param ages       Numeric vector of ages, e.g. \code{0:20}. The last age
#'                    is treated as the plus-group if \code{plus_group=TRUE}.
#' @param nseasons   Number of seasons per year (e.g. 4).
#' @param nfleets    Number of fleets (e.g. 15).
#' @param M          Natural mortality. Scalar, vector by age (interpreted as
#'                    an ANNUAL rate, split evenly across seasons), or a full
#'                    \code{[nages x nseasons]} matrix of seasonal M.
#' @param waa        Weight-at-age. Scalar, vector by age (same value used
#'                    in every season), or a full \code{[nages x nseasons]}
#'                    matrix.
#' @param mat        Maturity-at-age. Scalar, vector by age, or
#'                    \code{[nages x nseasons]} matrix.
#' @param fec        Fecundity-at-age used for SSB. Defaults to
#'                    \code{mat * waa} (mature biomass) if not supplied.
#'                    Same input flexibility as \code{mat}/\code{waa}.
#' @param sel        Selectivity array, dim \code{[nages, nseasons, nfleets]}.
#'                    Required.
#' @param relF       Relative fishing-mortality apportionment,
#'                    \code{[nseasons x nfleets]} matrix. This is the fixed
#'                    "shape" of F across season/fleet (e.g. taken from F's
#'                    in a reference year); \code{Fmult} scales this whole
#'                    pattern up or down, exactly as SS3 does internally.
#' @param spawn_season Integer, season in which spawning biomass is measured.
#' @param spawn_frac Fraction of the spawning season elapsed at spawning
#'                    time (0 = start of season, used to apply partial-
#'                    season mortality before SSB is counted).
#' @param h          Beverton-Holt steepness.
#' @param R0         Virgin (unfished) recruitment.
#' @param plus_group Logical; treat the last age as a plus-group (default TRUE).
#' @param Fmult_range Search range for the F multiplier (default \code{c(0,3)}).
#'
#' @return A list with unfished reference points, MSY-based reference
#'   points, fleet-specific F's and catches at MSY, and a yield-curve
#'   data.frame for diagnostic plotting.
#'
#' @examples
#' # see accompanying example_run.R for a full worked example with
#' # 4 seasons and 15 fleets
calc_SS3_MSY <- function(ages, nseasons, nfleets,
                          M, waa, mat, fec = NULL, sel, relF,
                          spawn_season = 1, spawn_frac = 0,
                          h, R0,
                          plus_group = TRUE,
                          Fmult_range = c(0, 3)) {

  nages <- length(ages)

  # --- validate / expand inputs -------------------------------------------
  if (!is.array(sel) || length(dim(sel)) != 3 ||
      !all(dim(sel) == c(nages, nseasons, nfleets))) {
    stop(sprintf("sel must be an array with dim [nages, nseasons, nfleets] = [%d, %d, %d]",
                  nages, nseasons, nfleets))
  }
  if (!all(dim(relF) == c(nseasons, nfleets))) {
    stop(sprintf("relF must be a matrix with dim [nseasons x nfleets] = [%d x %d]",
                  nseasons, nfleets))
  }
  if (h <= 0.2 || h >= 1) {
    warning("Steepness h is outside the usual (0.2, 1) range; check inputs.")
  }

  M_mat   <- .expand_to_mat(M,   nages, nseasons, per_season_total = TRUE,  name = "M")
  waa_mat <- .expand_to_mat(waa, nages, nseasons, per_season_total = FALSE, name = "waa")
  mat_mat <- .expand_to_mat(mat, nages, nseasons, per_season_total = FALSE, name = "mat")
  if (is.null(fec)) {
    fec_mat <- mat_mat * waa_mat
  } else {
    fec_mat <- .expand_to_mat(fec, nages, nseasons, per_season_total = FALSE, name = "fec")
  }

  # --- unfished (virgin) reference points ---------------------------------
  eq0 <- .equil_per_recruit(0, M_mat, waa_mat, fec_mat, sel, relF,
                             nages, nseasons, nfleets,
                             spawn_season, spawn_frac, plus_group)
  SPR0 <- eq0$SPR
  BPR0 <- eq0$BPR
  SSB0 <- R0 * SPR0
  B0   <- R0 * BPR0

  # --- equilibrium yield as a function of Fmult ---------------------------
  eq_yield_fn <- function(Fmult) {
    eq <- .equil_per_recruit(Fmult, M_mat, waa_mat, fec_mat, sel, relF,
                              nages, nseasons, nfleets,
                              spawn_season, spawn_frac, plus_group)
    R_eq <- .equil_recruitment(eq$SPR, SPR0, h, R0)
    Yield_eq <- R_eq * eq$YPR_total
    list(Yield = Yield_eq, SPR = eq$SPR, YPR = eq$YPR_total,
         YPR_fleet = eq$YPR_fleet, BPR = eq$BPR, R_eq = R_eq,
         SSB_eq = R_eq * eq$SPR, B_eq = R_eq * eq$BPR,
         F_arr = eq$F_arr)
  }

  obj_fn <- function(Fmult) eq_yield_fn(Fmult)$Yield

  # --- search for Fmsy -----------------------------------------------------
  # The yield curve is typically dome-shaped but can be zero (or numerically
  # flat) over much of a wide search range (e.g. once F drives the stock to
  # collapse). A pure 1-D optimize() over a wide interval can get trapped at
  # a boundary in that case, so we first do a coarse grid scan to bracket
  # the peak, then refine locally with optimize().
  n_grid <- 200
  Fgrid_scan <- seq(Fmult_range[1], Fmult_range[2], length.out = n_grid)
  Yield_scan <- vapply(Fgrid_scan, obj_fn, numeric(1))
  i_best <- which.max(Yield_scan)

  lo <- Fgrid_scan[max(1, i_best - 1)]
  hi <- Fgrid_scan[min(n_grid, i_best + 1)]
  if (hi <= lo) hi <- lo + diff(Fmult_range) / n_grid

  opt <- optimize(obj_fn, interval = c(lo, hi), maximum = TRUE,
                   tol = .Machine$double.eps^0.5)

  # Guard against optimize() refinement landing on a worse point than the
  # coarse grid (can happen in very flat/noisy regions).
  if (opt$objective >= Yield_scan[i_best]) {
    Fmult_msy <- opt$maximum
  } else {
    Fmult_msy <- Fgrid_scan[i_best]
  }
  msy_eq <- eq_yield_fn(Fmult_msy)

  # --- fleet- and season-specific F at MSY --------------------------------
  F_at_msy <- msy_eq$F_arr            # [nages, nseasons, nfleets]
  # apical F per fleet at MSY (max over ages/seasons of F, common summary):
  Ffleet_msy <- apply(F_at_msy, 3, max)
  names(Ffleet_msy) <- if (!is.null(dimnames(sel)[[3]])) dimnames(sel)[[3]] else paste0("Fleet", 1:nfleets)

  # --- diagnostic yield curve ----------------------------------------------
  Fgrid <- seq(Fmult_range[1], Fmult_range[2], length.out = 100)
  curve_list <- lapply(Fgrid, eq_yield_fn)
  yield_curve <- data.frame(
    Fmult = Fgrid,
    Yield = sapply(curve_list, `[[`, "Yield"),
    SSB   = sapply(curve_list, `[[`, "SSB_eq"),
    Depletion = sapply(curve_list, `[[`, "SSB_eq") / SSB0,
    R     = sapply(curve_list, `[[`, "R_eq")
  )

  list(
    inputs = list(ages = ages, nseasons = nseasons, nfleets = nfleets,
                  h = h, R0 = R0, plus_group = plus_group),
    unfished = list(SPR0 = SPR0, BPR0 = BPR0, SSB0 = SSB0, B0 = B0, R0 = R0),
    MSY = list(
      Fmult_msy   = Fmult_msy,
      MSY         = msy_eq$Yield,
      SSBmsy      = msy_eq$SSB_eq,
      Bmsy        = msy_eq$B_eq,
      Rmsy        = msy_eq$R_eq,
      SPRmsy      = msy_eq$SPR,
      SPRmsy_ratio = msy_eq$SPR / SPR0,
      Depletion_msy = msy_eq$SSB_eq / SSB0,
      YPRmsy      = msy_eq$YPR,
      MSY_by_fleet = msy_eq$YPR_fleet * msy_eq$R_eq,
      Ffleet_msy  = Ffleet_msy,
      F_at_age_season_fleet_msy = F_at_msy
    ),
    yield_curve = yield_curve
  )
}
