################################################################################
##  Age-Structured Fish Stock Projection Model  (v3)
##  Daily time resolution | Size-based selectivity | Fleet-specific closures
##  Daily Beverton-Holt recruitment with quarterly scaling | MSY reference points
##  Maturity-at-length | Quarterly catch targets per fleet
################################################################################
##
##  OVERVIEW
##  --------
##  This script models the daily age-structured dynamics of a fish stock over a
##  10-year projection period. Key features:
##
##    AGE-LENGTH DYNAMICS
##      For each age class, individual lengths follow a normal distribution
##      N(mu_L(a), sigma_L(a)) where mu_L(a) is the von Bertalanffy mean length
##      at age a and sigma_L(a) = CV_L * mu_L(a).  The probability of an
##      individual of age a falling into length bin l is computed from the
##      cumulative normal distribution (pnorm), producing an age-length key
##      (ALK) matrix of dimensions [n_ages × n_length_bins].
##
##    SIZE-SPECIFIC SELECTIVITY
##      Each fleet's selectivity is defined directly over length bins by the
##      user (a vector of values, one per bin).  Selectivity-at-age is then
##      derived as the dot product of the ALK row for that age with the
##      length-bin selectivity vector:
##          sel(a) = sum_l [ P(l | a) * sel(l) ]
##
##    MATURITY-AT-LENGTH
##      Maturity is modelled as a logistic function of length:
##          mat(L) = 1 / (1 + exp(-mat_Lk * (L - mat_L50)))
##      The user supplies mat_L50 (length at 50% maturity, cm) and mat_Lk
##      (logistic slope).  Maturity-at-age is then derived by integrating over
##      the length distribution for each age via the ALK:
##          mat_age(a) = sum_l [ ALK(a, l) * mat(mid_l) ]
##
##    DAILY BEVERTON-HOLT RECRUITMENT
##      Recruitment is computed every day using the Beverton-Holt S-R
##      relationship applied to the current SSB:
##          R_base(d) = (BH_alpha * SSB(d)) / (BH_beta + SSB(d))
##      This base daily rate is then multiplied by a quarterly scaling factor
##      (user-supplied, one per quarter, NOT required to sum to any particular
##      value) that modulates the seasonal pattern of recruitment.  The result
##      is the number of age-1 recruits entering the population that day.
##
##    QUARTERLY CATCH TARGETS PER FLEET
##      Each fleet's catch target is specified as a matrix of dimensions
##      [10 years × 4 quarters] (tonnes).  The fishing mortality F is solved
##      independently for each fleet × quarter combination, using only the
##      open fishing days within that quarter after accounting for closures.
##      This allows precise seasonal control of fishing pressure.
##
##    OTHER FEATURES
##      - Multiple fleets with optional temporal closure windows (day-of-year)
##      - Baranov catch equation with F solved by bisection per quarter
##      - End-of-projection MSY reference point estimation (YPR/SBPR +
##        Beverton-Holt equilibrium), Kobe plot
##
##  STRUCTURE
##  ---------
##  1. USER INPUTS
##  2. HELPER FUNCTIONS
##  3. PRE-COMPUTE BIOLOGICAL VECTORS & AGE-LENGTH KEY
##  4. DAILY PROJECTION ENGINE
##  5. MSY REFERENCE POINT ESTIMATION
##  6. ANNUAL SUMMARY TABLE
##  7. PLOTS
##  8. EXPORT
##
################################################################################

## ── Dependencies ─────────────────────────────────────────────────────────────
required_packages <- c("dplyr", "tidyr", "ggplot2", "gridExtra")
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(gridExtra)
})

################################################################################
##  SECTION 1 — USER INPUTS
################################################################################

## ── 1.1  Age structure ───────────────────────────────────────────────────────
ages       <- 1:15     # Vector of modelled age classes (years)
plus_group <- TRUE     # TRUE → last age is a plus-group (accumulates older fish)

## ── 1.2  Growth parameters (von Bertalanffy) ─────────────────────────────────
Linf  <- 80     # Asymptotic length (cm)
K     <- 0.2    # Growth coefficient (yr-1)
t0    <- -0.5   # Theoretical age at length zero (yr)
a_lw  <- 0.01   # Length-weight coefficient  (W = a * L^b, W in kg, L in cm)
b_lw  <- 3.0    # Length-weight exponent

## ── 1.3  Length variability ───────────────────────────────────────────────────
##  Individual lengths within each age class are assumed normally distributed.
##  The standard deviation is defined as CV_L * mean_length_at_age.
##  CV_L ≈ 0.10–0.15 is typical for many teleosts.
CV_L <- 0.12    # Coefficient of variation of length-at-age (dimensionless)

## ── 1.4  Length bins ─────────────────────────────────────────────────────────
##  Define the size bins over which selectivity is provided.
##  bin_breaks defines the left edges of each bin plus one upper boundary.
##  E.g., seq(5, 85, by = 5) creates bins [5,10), [10,15), ..., [80,85).
##  The number of bins must match the length of each fleet's sel_by_length vector.
bin_breaks <- seq(5, 85, by = 5)   # 16 break points → 15 bins

## Convenience: bin mid-points and labels (used for plotting and display)
n_bins    <- length(bin_breaks) - 1
bin_mids  <- (bin_breaks[-length(bin_breaks)] + bin_breaks[-1]) / 2
bin_labels <- paste0("[", bin_breaks[-length(bin_breaks)], ",",
                     bin_breaks[-1], ")")

## ── 1.5  Natural mortality ───────────────────────────────────────────────────
##  Scalar (constant M) or named numeric vector of length == length(ages).
M_input <- 0.2   # yr-1

## ── 1.6  Maturity-at-length (logistic) ───────────────────────────────────────
##  Maturity is modelled as a function of length, not age directly.
##  mat(L) = 1 / (1 + exp(-mat_Lk * (L - mat_L50)))
##  mat_age is then derived internally via the ALK (Section 3).
mat_L50 <- 35.0  # Length at 50% maturity (cm)
mat_Lk  <-  0.3  # Logistic slope (steepness of maturity ogive over length)

## ── 1.7  Spawning timing ─────────────────────────────────────────────────────
spawn_doy <- 60   # Day-of-year of peak spawning (~ 1 March); used for SSB
                  # snapshot fed to the B-H relationship

## ── 1.8  Beverton-Holt stock-recruitment parameters ─────────────────────────
##
##  DAILY B-H FORMULATION
##  ---------------------
##  Each day d:
##    R_base(d) = (BH_alpha * SSB(d)) / (BH_beta + SSB(d))
##
##  This is then scaled by a quarterly factor (Section 1.9) and added to age-1.
##
##  BH_alpha is therefore interpreted as the *maximum daily recruitment*
##  (individuals day-1) at very high SSB.  Calibrate accordingly, e.g. by
##  dividing an annual maximum recruitment estimate by 365 * mean_quarter_factor.
##
BH_alpha <- 3000   # Maximum daily recruitment (individuals day-1)
BH_beta  <- 4000   # SSB (tonnes) at which daily R = BH_alpha / 2

## ── 1.9  Quarterly recruitment scaling factors ────────────────────────────────
##
##  One multiplier per quarter applied to R_base(d) each day.
##  These do NOT need to sum to any particular value — they are pure scaling
##  factors that amplify or dampen the B-H output seasonally.
##  A value of 1.0 means no seasonal modification in that quarter.
##  A value of 2.5 means recruitment is 2.5× the B-H base rate in that quarter.
##
##  Example interpretation: Q1 (spawning peak) → factor 3.0 means recruits
##  enter at triple the "baseline" B-H rate during Jan-Mar.
##
quarter_recruit_factor <- c(Q1 = 3.0,   # Jan–Mar  (peak recruitment season)
                             Q2 = 1.2,   # Apr–Jun
                             Q3 = 0.6,   # Jul–Sep
                             Q4 = 0.3)   # Oct–Dec  (near-zero recruitment)

## ── 1.10  Initial population (numbers-at-age, start of projection) ────────────
##  Length must equal length(ages).  Units: individuals.
N_init <- c(
  500, 420, 350, 290, 235, 185, 145, 110, 82, 60, 43, 30, 20, 13, 8
) * 1000

stopifnot("N_init must match length(ages)" = length(N_init) == length(ages))

## ── 1.11  Fleet definitions ───────────────────────────────────────────────────
##
##  Each fleet is a list with:
##
##    name            : character label
##
##    quarterly_catch : numeric matrix of dimensions [10 years × 4 quarters].
##                      Each cell is the target catch in tonnes for that
##                      year-quarter combination.  Rows = years 1–10,
##                      columns = Q1, Q2, Q3, Q4.
##                      Fishing mortality F is solved independently for each
##                      year × quarter, using only the open fishing days within
##                      that quarter after accounting for closures.
##
##    sel_by_length   : numeric vector of length n_bins (values in [0, 1]).
##                      Selectivity at the mid-point of each length bin.
##                      Will be internally normalised so max = 1.
##
##    closures        : data.frame with columns doy_start and doy_end (both
##                      inclusive, day-of-year 1–365).  NULL for no closures.
##                      Rows where doy_start > doy_end wrap around year-end.
##
##  The example below defines two fleets:
##    - Trawl    : ascending logistic-like selectivity, closed in January
##    - Longline : dome-shaped selectivity targeting larger fish, open year-round
##
##  Replace sel_by_length with your empirical or modelled gear selectivity curve.

## Helper to build a logistic selectivity curve over length bins
.logistic_len <- function(mids, L50, slope) {
  1 / (1 + exp(-slope * (mids - L50)))
}
## Helper to build a dome-shaped selectivity over length bins
.dome_len <- function(mids, L50_asc, slope_asc, L50_desc, slope_desc) {
  asc  <- 1 / (1 + exp(-slope_asc  * (mids - L50_asc)))
  desc <- 1 / (1 + exp( slope_desc * (mids - L50_desc)))
  asc * desc
}

fleets <- list(

  list(
    name            = "Trawl",
    ## quarterly_catch: matrix [10 years × 4 quarters], tonnes
    ## Rows = projection years 1-10; columns = Q1, Q2, Q3, Q4
    ## January closure means Q1 catch is lower than other quarters
    quarterly_catch = matrix(
      c( 500,  900,  900,  700,   # year 1
         550,  950,  900,  700,   # year 2
         480,  850,  870,  700,   # year 3
         550,  950,  950,  750,   # year 4
         500,  920,  920,  710,   # year 5
         450,  850,  850,  650,   # year 6
         430,  840,  840,  640,   # year 7
         480,  880,  870,  670,   # year 8
         500,  910,  900,  690,   # year 9
         520,  930,  940,  710),  # year 10
      nrow = 10, ncol = 4, byrow = TRUE,
      dimnames = list(paste0("Yr", 1:10), c("Q1","Q2","Q3","Q4"))
    ),
    ## Ascending logistic: 50% selectivity at 35 cm
    sel_by_length = .logistic_len(bin_mids, L50 = 35, slope = 0.25),
    closures      = data.frame(doy_start = 1, doy_end = 31)   # closed January
  ),

  list(
    name            = "Longline",
    quarterly_catch = matrix(
      c( 250,  250,  250,  250,   # year 1
         265,  265,  260,  260,   # year 2
         245,  245,  245,  245,   # year 3
         255,  255,  255,  255,   # year 4
         248,  248,  247,  247,   # year 5
         252,  253,  253,  252,   # year 6
         243,  242,  242,  243,   # year 7
         250,  250,  250,  250,   # year 8
         258,  258,  257,  257,   # year 9
         263,  263,  262,  262),  # year 10
      nrow = 10, ncol = 4, byrow = TRUE,
      dimnames = list(paste0("Yr", 1:10), c("Q1","Q2","Q3","Q4"))
    ),
    ## Dome-shaped: peak selectivity around 50–60 cm
    sel_by_length = .dome_len(bin_mids,
                              L50_asc = 40, slope_asc  = 0.20,
                              L50_desc= 65, slope_desc = 0.25),
    closures      = NULL
  )

)

## Validate fleet inputs
for (fl in fleets) {
  stopifnot(
    paste0("Fleet '", fl$name, "': sel_by_length must have length n_bins (", n_bins, ")") =
      length(fl$sel_by_length) == n_bins
  )
  stopifnot(
    paste0("Fleet '", fl$name, "': quarterly_catch must be a 10 × 4 matrix") =
      is.matrix(fl$quarterly_catch) &&
      nrow(fl$quarterly_catch) == 10 &&
      ncol(fl$quarterly_catch) == 4
  )
}

################################################################################
##  SECTION 2 — HELPER FUNCTIONS
################################################################################

## ── 2.1  von Bertalanffy mean length and weight at age ───────────────────────
mean_length_at_age <- function(age, Linf, K, t0) {
  Linf * (1 - exp(-K * (age - t0)))
}

weight_from_length <- function(L, a_lw, b_lw) {
  a_lw * L^b_lw   # kg
}

weight_at_age <- function(age, Linf, K, t0, a_lw, b_lw) {
  L <- mean_length_at_age(age, Linf, K, t0)
  weight_from_length(L, a_lw, b_lw)
}

## ── 2.2  Maturity-at-length (logistic) and derived maturity-at-age ───────────
##
##  User-facing function: logistic maturity over length bins.
##    mat(L) = 1 / (1 + exp(-mat_Lk * (L - mat_L50)))
##
maturity_at_length <- function(L, mat_L50, mat_Lk) {
  1 / (1 + exp(-mat_Lk * (L - mat_L50)))
}

##  mat_age_from_length(): integrate maturity-at-length over the length
##  distribution of each age class using the ALK.
##    mat_age(a) = sum_l [ ALK(a, l) * mat(mid_l) ]
##
##  This correctly accounts for the spread of lengths within each age class:
##  an age class straddling mat_L50 will have intermediate maturity rather
##  than being treated as entirely mature or immature.
##
mat_age_from_length <- function(ALK, bin_mids, mat_L50, mat_Lk) {
  mat_len <- maturity_at_length(bin_mids, mat_L50, mat_Lk)  # [n_bins]
  as.numeric(ALK %*% mat_len)                                # [n_ages]
}

## ── 2.3  Age-Length Key via cumulative normal distribution ───────────────────
##
##  Returns a matrix of dimensions [n_ages × n_bins].
##  ALK[a, l] = probability that an individual of age a falls in length bin l.
##
##  For each age a:
##    mu_a  = mean_length_at_age(a)
##    sd_a  = CV_L * mu_a
##  P(bin l) = pnorm(upper_l, mu_a, sd_a) - pnorm(lower_l, mu_a, sd_a)
##  where lower_l and upper_l are the left and right edges of bin l.
##  The distribution is truncated to [0, Inf) and renormalised so rows sum to 1.
##
build_ALK <- function(ages, Linf, K, t0, CV_L, bin_breaks) {
  n_a   <- length(ages)
  n_b   <- length(bin_breaks) - 1
  ALK   <- matrix(0, nrow = n_a, ncol = n_b)
  lows  <- bin_breaks[-length(bin_breaks)]
  highs <- bin_breaks[-1]

  for (i in seq_along(ages)) {
    mu <- mean_length_at_age(ages[i], Linf, K, t0)
    if (mu <= 0) {
      ## Edge case: age so young that mean length ≤ 0; assign all to first bin
      ALK[i, 1] <- 1
      next
    }
    sd <- CV_L * mu
    probs <- pnorm(highs, mean = mu, sd = sd) -
             pnorm(lows,  mean = mu, sd = sd)
    ## Catch any probability mass outside the defined bin range
    ## (below the lowest bin or above the highest bin) to ensure rows sum to 1
    mass_below <- pnorm(lows[1],   mean = mu, sd = sd)
    mass_above <- 1 - pnorm(highs[n_b], mean = mu, sd = sd)
    probs[1]   <- probs[1]   + mass_below
    probs[n_b] <- probs[n_b] + mass_above
    row_sum <- sum(probs)
    if (row_sum > 0) probs <- probs / row_sum   # renormalise
    ALK[i, ] <- probs
  }
  rownames(ALK) <- ages
  colnames(ALK) <- bin_labels
  ALK
}

## ── 2.4  Selectivity-at-age from size-bin selectivity and ALK ────────────────
##
##  sel_at_age(a) = sum_l [ ALK(a, l) * sel_length(l) ]
##
##  Returns a vector of length n_ages, already normalised so max = 1.
##
sel_age_from_length <- function(ALK, sel_length_vec) {
  ## ALK: [n_ages × n_bins],  sel_length_vec: [n_bins]
  sel_a <- as.numeric(ALK %*% sel_length_vec)
  if (max(sel_a) > 0) sel_a <- sel_a / max(sel_a)
  sel_a
}

## ── 2.5  Natural mortality vector ────────────────────────────────────────────
build_M_vector <- function(M_input, ages) {
  if (length(M_input) == 1) {
    setNames(rep(M_input, length(ages)), ages)
  } else {
    stopifnot(length(M_input) == length(ages))
    setNames(as.numeric(M_input), ages)
  }
}

## ── 2.6  Daily Beverton-Holt recruitment with quarterly scaling ───────────────
##
##  R(d) = quarter_factor(d) * (BH_alpha * SSB(d)) / (BH_beta + SSB(d))
##
##  quarter_factor(d) is looked up from quarter_recruit_factor based on the
##  quarter of day d (day-of-year).
##
daily_BH_recruit <- function(SSB_today, doy, BH_alpha, BH_beta,
                             quarter_recruit_factor) {
  q <- ceiling(doy / 91.25)           # quarter 1-4
  q <- min(q, 4L)                     # guard against doy = 365 rounding
  qf <- quarter_recruit_factor[q]
  base_R <- (BH_alpha * SSB_today) / (BH_beta + SSB_today)
  qf * base_R
}

## ── 2.7  Utility: days per quarter in a calendar year ────────────────────────
days_in_quarters <- function(year) {
  leap <- (year %% 4 == 0 & year %% 100 != 0) | (year %% 400 == 0)
  feb  <- if (leap) 29 else 28
  c(Q1 = 31 + feb + 31, Q2 = 30 + 31 + 30,
    Q3 = 31 + 31 + 30,  Q4 = 31 + 30 + 31)
}

## ── 2.8  Open fishing days per fleet per quarter ─────────────────────────────
##
##  Returns a 4-element integer vector: number of days in each quarter
##  (Q1–Q4) that are NOT within a closure window for the given fleet.
##  Quarter boundaries: Q1 = doy 1-90, Q2 = 91-181, Q3 = 182-273, Q4 = 274-365
##  (fixed 365-day year; adjust if leap-year precision is required).
##
QUARTER_BOUNDS <- list(
  Q1 = c(  1,  90),
  Q2 = c( 91, 181),
  Q3 = c(182, 273),
  Q4 = c(274, 365)
)

open_days_in_quarter <- function(q, closures_df) {
  doys <- seq(QUARTER_BOUNDS[[q]][1], QUARTER_BOUNDS[[q]][2])
  sum(!sapply(doys, is_closed, closures_df = closures_df))
}

## ── 2.9  Check whether a doy falls inside a fleet closure window ──────────────
is_closed <- function(doy, closures_df) {
  if (is.null(closures_df) || nrow(closures_df) == 0) return(FALSE)
  any(apply(closures_df, 1, function(row) {
    s <- as.integer(row["doy_start"])
    e <- as.integer(row["doy_end"])
    if (s <= e) doy >= s & doy <= e
    else        doy >= s | doy <= e
  }))
}

## ── 2.9  Per-recruit analysis (YPR + SBPR) for MSY estimation ────────────────
##
##  Uses size-derived selectivity-at-age (sel_vec).  Recruitment is implicitly
##  1 individual entering age 1.  The annual average quarterly factor is used
##  to convert the daily B-H into an annual-equivalent for the equilibrium
##  calculation (see Section 5).
##
per_recruit <- function(F_annual, ages, M_vec, W_age, mat_age,
                        sel_vec, spawn_fraction) {
  n_ages  <- length(ages)
  N       <- 1.0
  YPR     <- 0
  SBPR    <- 0
  for (i in seq_along(ages)) {
    F_a <- F_annual * sel_vec[i]
    M_a <- M_vec[i]
    Z_a <- F_a + M_a

    N_spawn <- N * exp(-Z_a * spawn_fraction)
    SBPR    <- SBPR + N_spawn * mat_age[i] * W_age[i]

    C_a <- ifelse(Z_a > 0, (F_a / Z_a) * N * (1 - exp(-Z_a)), 0)
    YPR <- YPR + C_a * W_age[i]

    if (i < n_ages) {
      N <- N * exp(-Z_a)
    } else if (plus_group) {
      N_plus <- N * exp(-Z_a)
      SBPR   <- SBPR + (N_plus / max(Z_a, 1e-10)) * mat_age[i] * W_age[i]
    }
  }
  list(YPR = YPR, SBPR = SBPR)
}

################################################################################
##  SECTION 3 — PRE-COMPUTE BIOLOGICAL VECTORS & AGE-LENGTH KEY
################################################################################

cat("=== Fisheries Projection Model (v3) ===\n")
cat("Projection years : 10\n")
cat("Ages modelled    :", paste(range(ages), collapse = "-"), "\n")
cat("Length bins      :", n_bins, "bins from", bin_breaks[1], "to",
    tail(bin_breaks, 1), "cm\n")
cat("Fleets           :", paste(sapply(fleets, `[[`, "name"), collapse = ", "), "\n\n")

## Biological vectors
M_vec   <- build_M_vector(M_input, ages)
M_daily <- M_vec / 365
W_age   <- weight_at_age(ages, Linf, K, t0, a_lw, b_lw)   # kg
muL_age <- mean_length_at_age(ages, Linf, K, t0)           # mean length (cm)

## ── Build Age-Length Key ──────────────────────────────────────────────────────
ALK <- build_ALK(ages, Linf, K, t0, CV_L, bin_breaks)

## ── Derive maturity-at-age from maturity-at-length via ALK ───────────────────
##  mat_age[a] = sum_l ( ALK[a,l] * mat(mid_l) )
##  mat_len_vec holds the per-bin maturity values for plotting
mat_len_vec <- maturity_at_length(bin_mids, mat_L50, mat_Lk)
mat_age     <- mat_age_from_length(ALK, bin_mids, mat_L50, mat_Lk)

cat("── Age-Length Key (probability mass per length bin) ──────────────────\n")
alk_display <- as.data.frame(round(ALK, 4))
alk_display <- cbind(Age = ages, alk_display)
print(alk_display, row.names = FALSE)
cat("\n")

## ── Normalise fleet length selectivities and derive selectivity-at-age ────────
##  Normalise raw user vectors (max = 1) before projecting through ALK.
sel_length_norm <- lapply(fleets, function(fl) {
  s <- fl$sel_by_length
  if (max(s) > 0) s / max(s) else s
})

sel_at_age_list <- lapply(seq_along(fleets), function(f)
  sel_age_from_length(ALK, sel_length_norm[[f]]))

## ── Display biological parameters ────────────────────────────────────────────
bio_df <- data.frame(
  Age      = ages,
  MeanL_cm = round(muL_age, 2),
  SD_L_cm  = round(CV_L * muL_age, 2),
  Weight_kg= round(W_age, 4),
  Maturity = round(mat_age, 4),
  M_annual = round(M_vec, 4)
)
for (f in seq_along(fleets)) {
  bio_df[[paste0("SelAge_", fleets[[f]]$name)]] <- round(sel_at_age_list[[f]], 4)
}
cat("── Biological parameters and derived maturity/selectivity-at-age ─────\n")
print(bio_df, row.names = FALSE)
cat("\n")

## ── Display maturity-at-length ogive ─────────────────────────────────────────
cat(sprintf("── Maturity-at-length: L50 = %.1f cm, slope = %.3f ──────────────────\n",
            mat_L50, mat_Lk))
mat_len_df <- data.frame(BinMid_cm = bin_mids,
                         Maturity  = round(mat_len_vec, 4))
print(mat_len_df, row.names = FALSE)
cat("\n")

## ── Display quarterly recruitment factors ────────────────────────────────────
cat("── Quarterly recruitment scaling factors ─────────────────────────────\n")
qrf_df <- data.frame(
  Quarter = names(quarter_recruit_factor),
  Factor  = quarter_recruit_factor,
  Interpretation = paste0("Daily R = ", quarter_recruit_factor, " × B-H base rate")
)
print(qrf_df, row.names = FALSE)
cat("\n")

################################################################################
##  SECTION 4 — DAILY PROJECTION ENGINE
################################################################################

n_years    <- 10
start_year <- 2025

total_days <- 365 * n_years

## ── Daily summary storage ─────────────────────────────────────────────────────
daily_summary <- data.frame(
  day          = seq_len(total_days),
  year         = rep(seq_len(n_years), each = 365),
  doy          = rep(seq_len(365), n_years),
  SSB_tonnes   = NA_real_,
  TotBiomass_t = NA_real_,
  TotN         = NA_real_,
  Recruit_day  = NA_real_
)
for (fl in fleets) {
  daily_summary[[paste0("Catch_", fl$name)]] <- NA_real_
}

## ── Initial population ────────────────────────────────────────────────────────
N_curr <- N_init

## ── Pre-compute open fishing days per fleet per quarter ───────────────────────
##  open_days_per_fleet_qtr[f, q] = open days in quarter q for fleet f
##  (constant across years unless closures are year-varying; extend here if needed)
open_days_per_fleet_qtr <- matrix(0, nrow = length(fleets), ncol = 4,
                                  dimnames = list(
                                    sapply(fleets, `[[`, "name"),
                                    c("Q1","Q2","Q3","Q4")))
for (f in seq_along(fleets)) {
  for (q in 1:4) {
    open_days_per_fleet_qtr[f, q] <- open_days_in_quarter(q, fleets[[f]]$closures)
  }
}

## ── Main year × day loop ──────────────────────────────────────────────────────
cat("── Running daily projection ──────────────────────────────────────────\n")

for (yr in seq_len(n_years)) {

  ## Solve F per fleet × quarter by bisection (using N_curr as year-start snapshot)
  ## F_annual_fleet[f, q] holds the annualised F scalar for fleet f in quarter q.
  ## It is converted to a daily rate inside the day loop.
  F_annual_fleet <- matrix(0, nrow = length(fleets), ncol = 4,
                           dimnames = list(sapply(fleets, `[[`, "name"),
                                          c("Q1","Q2","Q3","Q4")))
  for (f in seq_along(fleets)) {
    sel_f <- sel_at_age_list[[f]]
    for (q in 1:4) {
      target_kg <- fleets[[f]]$quarterly_catch[yr, q] * 1000   # tonnes → kg
      open_d    <- open_days_per_fleet_qtr[f, q]

      if (open_d == 0 || target_kg <= 0) next   # closed all quarter or zero target

      f_lo <- 0; f_hi <- 5
      for (iter in 1:60) {
        f_mid <- (f_lo + f_hi) / 2
        F_d   <- f_mid / 365 * sel_f   # daily F-at-age (scaled to year)
        Z_d   <- F_d + M_daily
        C_est <- sum(ifelse(Z_d > 0,
                            (F_d / Z_d) * N_curr * (1 - exp(-Z_d)),
                            0) * W_age) * open_d
        if (C_est < target_kg) f_lo <- f_mid else f_hi <- f_mid
      }
      F_annual_fleet[f, q] <- (f_lo + f_hi) / 2
    }
  }

  annual_R_total <- 0   # tally recruits this year for console output

  ## Day loop
  for (d in seq_len(365)) {
    global_day <- (yr - 1) * 365 + d

    ## Identify current quarter (1-4) for this day-of-year
    q_today <- min(ceiling(d / 91.25), 4L)

    ## ── SSB snapshot for daily recruitment ─────────────────────────────────
    SSB_today <- sum(N_curr * mat_age * W_age) / 1e3   # tonnes

    ## ── Daily recruitment: B-H × quarterly scaling factor ──────────────────
    R_today <- daily_BH_recruit(SSB_today, d,
                                BH_alpha, BH_beta,
                                quarter_recruit_factor)
    N_curr[1] <- N_curr[1] + R_today
    annual_R_total <- annual_R_total + R_today

    ## ── Fishing mortality (Baranov) using quarter-specific F ────────────────
    F_daily_total   <- numeric(length(ages))
    catch_day_fleet <- numeric(length(fleets))

    for (f in seq_along(fleets)) {
      if (!is_closed(d, fleets[[f]]$closures)) {
        ## Use the F solved for this fleet × quarter; divide by 365 for daily rate
        F_f_daily <- (F_annual_fleet[f, q_today] / 365) * sel_at_age_list[[f]]
        F_daily_total <- F_daily_total + F_f_daily
        Z_d <- F_f_daily + M_daily
        C_f <- sum(ifelse(Z_d > 0,
                          (F_f_daily / Z_d) * N_curr * (1 - exp(-Z_d)),
                          0) * W_age)
        catch_day_fleet[f] <- C_f / 1e3   # → tonnes
      }
    }

    ## ── Apply combined mortality ────────────────────────────────────────────
    Z_total <- F_daily_total + M_daily
    N_curr  <- N_curr * exp(-Z_total)
    ## (plus-group individuals remain in the last age class; ageing at year-end)

    ## ── Record daily output ─────────────────────────────────────────────────
    daily_summary$SSB_tonnes[global_day]   <- sum(N_curr * mat_age * W_age) / 1e3
    daily_summary$TotBiomass_t[global_day] <- sum(N_curr * W_age) / 1e3
    daily_summary$TotN[global_day]         <- sum(N_curr)
    daily_summary$Recruit_day[global_day]  <- R_today
    for (f in seq_along(fleets)) {
      daily_summary[[paste0("Catch_", fleets[[f]]$name)]][global_day] <- catch_day_fleet[f]
    }
  }  # end day loop

  ## ── Year-end ageing ─────────────────────────────────────────────────────────
  if (plus_group) {
    N_curr <- c(0,
                N_curr[1:(length(ages) - 2)],
                N_curr[length(ages) - 1] + N_curr[length(ages)])
  } else {
    N_curr <- c(0, N_curr[1:(length(ages) - 1)])
  }

  ## Console progress
  yr_catch <- sum(sapply(fleets, function(fl)
    sum(daily_summary[[paste0("Catch_", fl$name)]][(yr-1)*365 + 1:365], na.rm=TRUE)))
  cat(sprintf("  Year %2d | R_annual = %10.0f | SSB (end) = %8.1f t | Catch = %8.1f t\n",
              yr, annual_R_total,
              tail(daily_summary$SSB_tonnes[(yr-1)*365 + 1:365], 1),
              yr_catch))
}

cat("\n")

################################################################################
##  SECTION 5 — MSY REFERENCE POINT ESTIMATION
################################################################################
cat("── Computing MSY reference points ───────────────────────────────────\n")

## Combined (catch-weighted) selectivity-at-age across fleets
total_catch_wt <- sapply(fleets, function(fl) sum(fl$quarterly_catch))
fleet_wt       <- total_catch_wt / sum(total_catch_wt)
sel_combined   <- Reduce("+", lapply(seq_along(fleets), function(f)
  sel_at_age_list[[f]] * fleet_wt[f]))
sel_combined   <- sel_combined / max(sel_combined)

## Mean quarterly scaling factor (used to annualise the daily B-H for YPR)
##  Mean daily factor = mean of the four quarterly factors weighted by
##  approximate days-per-quarter (91.25 each)
mean_qf <- mean(quarter_recruit_factor)

## The daily B-H can be converted to an annual-equivalent:
##   R_annual_equiv = 365 * mean_qf * (BH_alpha * SSB) / (BH_beta + SSB)
## We use this form in the per-recruit equilibrium below.
BH_alpha_annual <- 365 * mean_qf * BH_alpha
BH_beta_annual  <- BH_beta   # same SSB scale

## YPR / SBPR grid
F_grid   <- seq(0, 2, by = 0.01)
ypr_vec  <- numeric(length(F_grid))
sbpr_vec <- numeric(length(F_grid))

for (i in seq_along(F_grid)) {
  res         <- per_recruit(F_grid[i], ages, M_vec, W_age, mat_age,
                             sel_combined, spawn_doy / 365)
  ypr_vec[i]  <- res$YPR
  sbpr_vec[i] <- res$SBPR
}

## Equilibrium recruits and SSB via annual-equivalent B-H
R_eq     <- pmax(0, BH_alpha_annual - BH_beta_annual / sbpr_vec)
SSB_eq   <- R_eq * sbpr_vec
Yield_eq <- R_eq * ypr_vec

## MSY quantities
msy_idx  <- which.max(Yield_eq)
F_msy    <- F_grid[msy_idx]
MSY      <- Yield_eq[msy_idx]
SSB_msy  <- SSB_eq[msy_idx]

R0_est   <- R_eq[1]
SSB0_est <- SSB_eq[1]
Bmsy_B0  <- SSB_msy / SSB0_est

## End-of-projection stock status
SSB_end      <- tail(na.omit(daily_summary$SSB_tonnes), 1)
Catch_end_yr <- sum(sapply(fleets, function(fl)
  sum(daily_summary[[paste0("Catch_", fl$name)]][(n_years-1)*365 + 1:365], na.rm=TRUE)))
B_mean_last  <- mean(daily_summary$TotBiomass_t[(n_years-1)*365 + 1:365], na.rm=TRUE)
F_current_approx <- Catch_end_yr / B_mean_last

cat(sprintf("  F_MSY              = %.4f yr-1\n",  F_msy))
cat(sprintf("  MSY                = %.1f  tonnes\n", MSY))
cat(sprintf("  SSB_MSY            = %.1f  tonnes\n", SSB_msy))
cat(sprintf("  SSB_0 (est)        = %.1f  tonnes\n", SSB0_est))
cat(sprintf("  B_MSY / B_0        = %.3f\n",         Bmsy_B0))
cat("\n")
cat("── End-of-projection stock status ───────────────────────────────────\n")
cat(sprintf("  SSB (end)          = %.1f  tonnes\n",   SSB_end))
cat(sprintf("  SSB / SSB_MSY      = %.3f\n",            SSB_end / SSB_msy))
cat(sprintf("  SSB / SSB_0        = %.3f\n",            SSB_end / SSB0_est))
cat(sprintf("  Annual catch (yr10)= %.1f  tonnes\n",   Catch_end_yr))
cat(sprintf("  Approx. F (yr10)   = %.4f yr-1\n",      F_current_approx))
cat(sprintf("  F / F_MSY          = %.3f\n",            F_current_approx / F_msy))

kobe_B    <- SSB_end / SSB_msy
kobe_F    <- F_current_approx / F_msy
kobe_zone <- dplyr::case_when(
  kobe_B >= 1 & kobe_F <= 1 ~ "Green  (not overfished, not overfishing)",
  kobe_B >= 1 & kobe_F >  1 ~ "Yellow (not overfished, overfishing)",
  kobe_B <  1 & kobe_F <= 1 ~ "Yellow (overfished, not overfishing)",
  TRUE                       ~ "Red    (overfished and overfishing)"
)
cat(sprintf("  Kobe status        = %s\n", kobe_zone))
cat("\n")

################################################################################
##  SECTION 6 — ANNUAL SUMMARY TABLE
################################################################################

annual_summary <- daily_summary %>%
  group_by(year) %>%
  summarise(
    Mean_SSB_t     = mean(SSB_tonnes,   na.rm = TRUE),
    Mean_Biomass_t = mean(TotBiomass_t, na.rm = TRUE),
    Total_Recruit  = sum(Recruit_day,   na.rm = TRUE),
    .groups = "drop"
  )
for (fl in fleets) {
  col <- paste0("Catch_", fl$name)
  annual_summary[[col]] <- daily_summary %>%
    group_by(year) %>%
    summarise(C = sum(.data[[col]], na.rm = TRUE), .groups = "drop") %>%
    pull(C)
}
annual_summary$Total_Catch <- rowSums(
  annual_summary[, paste0("Catch_", sapply(fleets, `[[`, "name"))], na.rm = TRUE)
annual_summary$SSB_SSBmsy  <- annual_summary$Mean_SSB_t / SSB_msy
annual_summary$SSB_SSB0    <- annual_summary$Mean_SSB_t / SSB0_est

cat("── Annual summary table ──────────────────────────────────────────────\n")
print(as.data.frame(annual_summary), row.names = FALSE, digits = 4)
cat("\n")

################################################################################
##  SECTION 7 — PLOTS
################################################################################
cat("── Generating plots ──────────────────────────────────────────────────\n")

fleet_colours <- setNames(
  c("#1f78b4", "#e31a1c", "#33a02c", "#ff7f00", "#6a3d9a")[seq_along(fleets)],
  sapply(fleets, `[[`, "name")
)

## 7.1  ALK heatmap (probability mass by age and length bin)
alk_long <- as.data.frame(ALK) %>%
  mutate(Age = ages) %>%
  pivot_longer(-Age, names_to = "LengthBin", values_to = "Prob") %>%
  mutate(LengthBin = factor(LengthBin, levels = bin_labels))

p_alk <- ggplot(alk_long, aes(x = LengthBin, y = factor(Age), fill = Prob)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  scale_fill_gradient(low = "white", high = "steelblue", name = "P(L|age)") +
  labs(title = "Age-Length Key (cumulative normal distribution)",
       x = "Length bin (cm)", y = "Age (yr)") +
  theme_bw(base_size = 10) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7))

## 7.2  Maturity-at-length ogive with derived maturity-at-age overlay
mat_len_plot_df <- data.frame(LengthMid = bin_mids, Maturity = mat_len_vec)
mat_age_plot_df <- data.frame(MeanLength = muL_age, Maturity = mat_age,
                               Age = ages)

p_mat <- ggplot() +
  geom_line(data = mat_len_plot_df,
            aes(x = LengthMid, y = Maturity),
            colour = "darkorchid", linewidth = 1.1) +
  geom_point(data = mat_age_plot_df,
             aes(x = MeanLength, y = Maturity, colour = factor(Age)),
             size = 3, shape = 17) +
  geom_vline(xintercept = mat_L50, linetype = "dashed",
             colour = "grey40", linewidth = 0.7) +
  annotate("text", x = mat_L50 + 0.5, y = 0.05,
           label = paste0("L50 = ", mat_L50, " cm"),
           hjust = 0, colour = "grey30", size = 3) +
  scale_colour_viridis_d(name = "Age") +
  labs(title = "Maturity-at-length ogive and derived maturity-at-age",
       subtitle = paste0("mat_L50 = ", mat_L50, " cm  |  mat_Lk = ", mat_Lk),
       x = "Length (cm)", y = "Proportion mature") +
  theme_bw(base_size = 11)

## 7.3  Size-based selectivity curves by fleet
sel_len_df <- data.frame(
  LengthMid = bin_mids,
  do.call(cbind, lapply(seq_along(fleets), function(f) {
    setNames(data.frame(sel_length_norm[[f]]), fleets[[f]]$name)
  }))
) %>%
  pivot_longer(-LengthMid, names_to = "Fleet", values_to = "Selectivity")

p_sel_len <- ggplot(sel_len_df, aes(x = LengthMid, y = Selectivity,
                                     colour = Fleet)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_colour_manual(values = fleet_colours) +
  labs(title = "Size-specific selectivity by fleet (user-provided, normalised)",
       x = "Length bin mid-point (cm)", y = "Selectivity") +
  theme_bw(base_size = 11)

## 7.4  Derived selectivity-at-age by fleet
sel_age_df <- data.frame(
  Age = ages,
  do.call(cbind, lapply(seq_along(fleets), function(f) {
    setNames(data.frame(sel_at_age_list[[f]]), fleets[[f]]$name)
  }))
) %>%
  pivot_longer(-Age, names_to = "Fleet", values_to = "Selectivity")

p_sel_age <- ggplot(sel_age_df, aes(x = Age, y = Selectivity, colour = Fleet)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_colour_manual(values = fleet_colours) +
  labs(title = "Derived selectivity-at-age (ALK × size selectivity)",
       x = "Age (yr)", y = "Selectivity") +
  theme_bw(base_size = 11)

## 7.5  Daily recruitment time series with quarterly factor annotations
recruit_df <- daily_summary %>% select(day, year, doy, Recruit_day)
qf_df <- data.frame(
  xmin  = c(1, 92, 183, 274) / 365,
  xmax  = c(91, 182, 273, 365) / 365,
  label = paste0("×", quarter_recruit_factor),
  y     = max(recruit_df$Recruit_day, na.rm=TRUE) * 0.92
)

p_rec <- ggplot(recruit_df, aes(x = day / 365, y = Recruit_day)) +
  geom_line(colour = "purple", linewidth = 0.3, alpha = 0.8) +
  labs(title = "Daily recruitment (B-H × quarterly factor)",
       x = "Projection year", y = "Recruits day-1") +
  theme_bw(base_size = 11)

## 7.6  Quarterly catch targets vs realised catch by fleet
##  Build a long data.frame of target and realised quarterly catches
qtr_catch_target <- do.call(rbind, lapply(seq_along(fleets), function(f) {
  mat <- fleets[[f]]$quarterly_catch
  data.frame(
    Fleet   = fleets[[f]]$name,
    Year    = rep(seq_len(n_years), times = 4),
    Quarter = rep(1:4, each = n_years),
    Target  = as.numeric(mat)
  )
}))

## Realised quarterly catch from daily_summary
qtr_catch_actual <- daily_summary %>%
  mutate(Quarter = min(ceiling(doy / 91.25), 4L)) %>%
  group_by(year, Quarter) %>%
  summarise(across(starts_with("Catch_"), sum, na.rm = TRUE), .groups = "drop") %>%
  pivot_longer(starts_with("Catch_"), names_to = "Fleet", values_to = "Realised") %>%
  mutate(Fleet = sub("Catch_", "", Fleet),
         Year  = year)

qtr_catch_comb <- left_join(qtr_catch_target,
                             qtr_catch_actual[, c("Year","Quarter","Fleet","Realised")],
                             by = c("Year","Quarter","Fleet")) %>%
  mutate(Quarter = paste0("Q", Quarter))

p_qtr_catch <- ggplot(qtr_catch_comb,
                      aes(x = Year, group = interaction(Fleet, Quarter))) +
  geom_col(aes(y = Target / 1e3, fill = Fleet),
           position = position_dodge(width = 0.8), width = 0.7, alpha = 0.4) +
  geom_point(aes(y = Realised / 1e3, colour = Fleet),
             position = position_dodge(width = 0.8), size = 1.5) +
  facet_wrap(~ Quarter, nrow = 2) +
  scale_fill_manual(values  = fleet_colours) +
  scale_colour_manual(values = fleet_colours) +
  labs(title = "Quarterly catch: target (bars) vs realised (points) by fleet",
       x = "Projection year", y = "Catch (× 10³ tonnes)") +
  theme_bw(base_size = 10)

## 7.7  SSB trajectory with reference lines
p_ssb <- ggplot(daily_summary, aes(x = day / 365, y = SSB_tonnes)) +
  geom_line(colour = "steelblue", linewidth = 0.4, alpha = 0.8) +
  geom_hline(yintercept = SSB_msy,   linetype = "dashed", colour = "darkorange", linewidth = 0.8) +
  geom_hline(yintercept = SSB0_est,  linetype = "dotted", colour = "darkgreen",  linewidth = 0.8) +
  geom_hline(yintercept = SSB_msy/2, linetype = "dashed", colour = "red",        linewidth = 0.8) +
  annotate("text", x=n_years*0.97, y=SSB_msy   *1.05, label="SSB_MSY",    hjust=1, colour="darkorange", size=3) +
  annotate("text", x=n_years*0.97, y=SSB0_est  *1.05, label="SSB_0",      hjust=1, colour="darkgreen",  size=3) +
  annotate("text", x=n_years*0.97, y=SSB_msy/2*1.05,  label="0.5·SSB_MSY",hjust=1, colour="red",        size=3) +
  labs(title = "Spawning Stock Biomass (SSB) trajectory",
       x = "Projection year", y = "SSB (tonnes)") +
  theme_bw(base_size = 11)

## 7.8  Annual catch by fleet
catch_long <- annual_summary %>%
  select(year, all_of(paste0("Catch_", sapply(fleets, `[[`, "name")))) %>%
  pivot_longer(-year, names_to = "Fleet", values_to = "Catch") %>%
  mutate(Fleet = sub("Catch_", "", Fleet))

p_catch <- ggplot(catch_long, aes(x = year, y = Catch / 1e3, fill = Fleet)) +
  geom_col(position = "stack", colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = fleet_colours) +
  labs(title = "Annual catch by fleet",
       x = "Projection year", y = "Catch (× 10³ tonnes)", fill = "Fleet") +
  theme_bw(base_size = 11)

## 7.9  SSB / SSB_MSY ratio
p_ratio <- ggplot(annual_summary, aes(x = year, y = SSB_SSBmsy)) +
  geom_line(colour = "steelblue", linewidth = 1) +
  geom_point(colour = "steelblue", size = 2) +
  geom_hline(yintercept = 1,   linetype = "dashed", colour = "darkorange", linewidth=0.8) +
  geom_hline(yintercept = 0.5, linetype = "dashed", colour = "red",        linewidth=0.8) +
  annotate("text", x=n_years, y=1.05,  label="B_MSY",     hjust=1, colour="darkorange", size=3) +
  annotate("text", x=n_years, y=0.55,  label="0.5·B_MSY", hjust=1, colour="red",        size=3) +
  labs(title = expression(SSB / SSB[MSY] ~ "by year"),
       x = "Projection year", y = expression(SSB / SSB[MSY])) +
  theme_bw(base_size = 11)

## 7.10  Equilibrium yield curve
eq_df <- data.frame(F = F_grid, EqYield = Yield_eq / 1e3)
p_ypr <- ggplot(eq_df, aes(x = F, y = EqYield)) +
  geom_line(colour = "darkgreen", linewidth = 1) +
  geom_vline(xintercept = F_msy, linetype = "dashed", colour = "darkorange", linewidth=0.8) +
  annotate("text", x = F_msy + 0.03, y = max(eq_df$EqYield, na.rm=TRUE) * 0.97,
           label = paste0("F_MSY = ", round(F_msy, 3)),
           hjust = 0, colour = "darkorange", size = 3) +
  labs(title = "Equilibrium yield curve",
       x = "Fishing mortality F (yr-1)", y = "Equilibrium yield (× 10³ tonnes)") +
  theme_bw(base_size = 11)

## 7.11  Kobe plot
kobe_df <- data.frame(
  B_ratio = annual_summary$SSB_SSBmsy,
  F_ratio = annual_summary$Total_Catch / annual_summary$Mean_Biomass_t / F_msy,
  year    = annual_summary$year
)
p_kobe <- ggplot() +
  annotate("rect", xmin=1,   xmax=Inf, ymin=-Inf, ymax=1,   fill="#66c2a5", alpha=0.3) +
  annotate("rect", xmin=-Inf,xmax=1,   ymin=-Inf, ymax=1,   fill="#fdae61", alpha=0.3) +
  annotate("rect", xmin=1,   xmax=Inf, ymin=1,    ymax=Inf, fill="#fdae61", alpha=0.3) +
  annotate("rect", xmin=-Inf,xmax=1,   ymin=1,    ymax=Inf, fill="#f46d43", alpha=0.3) +
  geom_path(data=kobe_df,  aes(x=B_ratio, y=F_ratio), colour="grey30", linewidth=0.5) +
  geom_point(data=kobe_df, aes(x=B_ratio, y=F_ratio, colour=year), size=3) +
  geom_text(data=kobe_df[c(1,nrow(kobe_df)),],
            aes(x=B_ratio, y=F_ratio, label=year), vjust=-0.8, size=3) +
  scale_colour_gradient(low="navy", high="gold") +
  geom_hline(yintercept=1, linetype="dashed") +
  geom_vline(xintercept=1, linetype="dashed") +
  labs(title="Kobe plot", x=expression(B/B[MSY]), y=expression(F/F[MSY]),
       colour="Year") +
  theme_bw(base_size = 11)

## Compose panels
panel1 <- grid.arrange(p_alk, p_mat, p_sel_len, p_sel_age,
                       ncol = 1,
                       top = "Age-length dynamics, maturity-at-length and size-structured selectivity")

panel2 <- grid.arrange(p_qtr_catch, p_rec,
                       p_ssb, p_catch,
                       p_ratio, p_ypr, p_kobe,
                       ncol = 2,
                       top = "Population dynamics and MSY reference points")

ggsave("fisheries_selectivity_alk.png",   plot = panel1,
       width = 10, height = 18, dpi = 150)
ggsave("fisheries_projection_plots.png",  plot = panel2,
       width = 14, height = 22, dpi = 150)

cat("Plots saved:\n")
cat("  fisheries_selectivity_alk.png\n")
cat("  fisheries_projection_plots.png\n")

################################################################################
##  SECTION 8 — EXPORT RESULTS
################################################################################

write.csv(daily_summary,  "daily_projection_output.csv",  row.names = FALSE)
write.csv(annual_summary, "annual_projection_summary.csv", row.names = FALSE)

## ALK export
alk_export <- as.data.frame(ALK)
alk_export <- cbind(Age = ages, MeanLength_cm = round(muL_age, 2), alk_export)
write.csv(alk_export, "age_length_key.csv", row.names = FALSE)

## Maturity-at-length export
mat_len_export <- data.frame(
  BinMid_cm   = bin_mids,
  BinLabel    = bin_labels,
  Maturity_at_length = round(mat_len_vec, 4)
)
write.csv(mat_len_export, "maturity_at_length.csv", row.names = FALSE)

## Maturity-at-age (derived) + selectivity export
write.csv(data.frame(
  Age       = ages,
  MeanL_cm  = round(muL_age, 2),
  Maturity  = round(mat_age, 4),
  do.call(cbind, lapply(seq_along(fleets), function(f)
    setNames(data.frame(round(sel_at_age_list[[f]], 4)),
             paste0("SelAge_", fleets[[f]]$name))))),
  "maturity_selectivity_at_age.csv", row.names = FALSE)

## Quarterly catch targets export
qtr_catch_export <- do.call(rbind, lapply(seq_along(fleets), function(f) {
  mat <- fleets[[f]]$quarterly_catch
  data.frame(Fleet = fleets[[f]]$name,
             Year  = rep(seq_len(n_years), times = 4),
             Quarter = rep(c("Q1","Q2","Q3","Q4"), each = n_years),
             Target_tonnes = as.numeric(mat))
}))
write.csv(qtr_catch_export, "quarterly_catch_targets.csv", row.names = FALSE)

msy_table <- data.frame(
  Parameter = c("F_MSY (yr-1)", "MSY (tonnes)", "SSB_MSY (tonnes)",
                "SSB_0 (tonnes)", "B_MSY/B_0",
                "SSB_end (tonnes)", "SSB_end/SSB_MSY", "SSB_end/SSB_0",
                "Catch yr10 (tonnes)", "F_approx yr10 (yr-1)", "F/F_MSY yr10",
                "Kobe status",
                "Mean quarterly recruit factor", "BH_alpha (daily)", "BH_beta (SSB tonnes)",
                "mat_L50 (cm)", "mat_Lk"),
  Value = c(round(F_msy, 4), round(MSY, 1), round(SSB_msy, 1),
            round(SSB0_est, 1), round(Bmsy_B0, 4),
            round(SSB_end, 1), round(SSB_end/SSB_msy, 4), round(SSB_end/SSB0_est, 4),
            round(Catch_end_yr, 1), round(F_current_approx, 4),
            round(F_current_approx/F_msy, 4),
            kobe_zone, round(mean_qf, 4), BH_alpha, BH_beta,
            mat_L50, mat_Lk)
)
write.csv(msy_table, "msy_reference_points.csv", row.names = FALSE)

cat("\nOutput files written:\n")
cat("  daily_projection_output.csv\n")
cat("  annual_projection_summary.csv\n")
cat("  age_length_key.csv\n")
cat("  maturity_at_length.csv\n")
cat("  maturity_selectivity_at_age.csv\n")
cat("  quarterly_catch_targets.csv\n")
cat("  msy_reference_points.csv\n")
cat("\n=== Model run complete ===\n")
