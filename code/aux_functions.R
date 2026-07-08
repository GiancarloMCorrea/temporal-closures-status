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

