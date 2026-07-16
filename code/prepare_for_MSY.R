require(r4ss)
require(dplyr)
source("code/aux_functions.R")

# Read model using SS3:
mymod = SS_output(dir = file.path("SS_proj", "SKJ", "noBuoy_25thGrowth_h0.7"), verbose = FALSE, printstats = FALSE)

# Extract relevant information:
N_fleets = mymod$nfishfleets
N_seas = max(mymod$endgrowth$Seas)
N_morph = max(mymod$endgrowth$Morph)
agePlus = max(mymod$endgrowth$int_Age)
N_ages = agePlus + 1

# -------------------------------------------------------------------------
# Weight-at-age for fleets (use last year):
wt_dat = mymod$wtatage %>% filter(year %in% mymod$endyr, fleet %in% 1:N_fleets)

wtatage_flt = array(NA, dim = c(N_fleets, N_seas, N_morph, N_ages))
for(s in 1:N_seas) {
  for(m in 1:N_morph) {
    wtatage_flt[,s,m,] = wt_dat %>% filter(seas == s, birthseas == m) %>% arrange(fleet) %>% 
      select(as.character(0:agePlus)) %>% as.matrix
  }
}


# -------------------------------------------------------------------------
# Fecundity at age for SSB:
fec_dat = mymod$wtatage %>% filter(year %in% mymod$endyr, fleet == -2)
fecatage = fec_dat %>% filter(fleet == -2) %>% arrange(birthseas) %>% 
      select(as.character(0:agePlus)) %>% as.matrix


# -------------------------------------------------------------------------
# Selectivity at age:
sel_dat = mymod$ageselex %>% filter(Yr %in% mymod$endyr, Factor == "Asel2",
                                    Fleet %in% 1:N_fleets)

selatage_flt = array(NA, dim = c(N_fleets, N_seas, N_morph, N_ages))
for(s in 1:N_seas) {
  for(m in 1:N_morph) {
    selatage_flt[,s,m,] = sel_dat %>% filter(Seas == s, Morph == m) %>% arrange(Fleet) %>% 
      select(as.character(0:agePlus)) %>% as.matrix
  }
}


# -------------------------------------------------------------------------
# M at age:
Matage = array(NA, dim = c(N_seas, N_morph, N_ages))
for(s in 1:N_seas) {
  for(m in 1:N_morph) {
    Matage[s,m,] = mymod$endgrowth %>% filter(Seas == s, Morph == m) %>% arrange(int_Age) %>% pull(M)
  }
}

# -------------------------------------------------------------------------
# relative F per fleet/season:
last_yrs = 1
seas_prop_yrs = 2020

F_rel = array(NA, dim = c(N_seas, N_fleets))
# First, find F per fleet:
F_fleet = mymod$catch %>% filter(Yr %in% (mymod$endyr - last_yrs + 1):mymod$endyr) %>% 
  group_by(Yr, Fleet) %>% summarise(F = sum(F), .groups = "drop") %>% # sum over seasons
  group_by(Fleet) %>% summarise(F = mean(F), .groups = "drop") %>% # find annual mean
  mutate(Fprop = F/sum(F))
# Second, find F prop per season per fleet:
F_fleet_seas = mymod$catch %>% filter(Yr %in% seas_prop_yrs) %>% 
  group_by(Seas, Fleet) %>% summarise(F = sum(F), .groups = "drop")

# Fill F_rel matrix:
for(f in 1:N_fleets) {
  Fpropseas = F_fleet_seas %>% filter(Fleet == f) %>% arrange(Seas) %>% pull(F)
  Fpropseas = Fpropseas/sum(Fpropseas)
  Fpropseas[is.nan(Fpropseas)] = 0 # when F is zero for all seasons
  F_rel[,f] = Fpropseas * (F_fleet %>% filter(Fleet == f) %>% pull(Fprop))
}


# -------------------------------------------------------------------------
Rseas_prop = mymod$recruitment_dist$recruit_dist$recr_dist_F
h = mymod$parameters["SR_BH_steep", "Value"]
R0 = exp(mymod$parameters["SR_LN(R0)", "Value"])

msy_out = calc_SS_MSY(
  N_fleets = N_fleets, N_seas = N_seas, N_morph = N_morph,
  N_ages = N_ages,
  wtatage_flt = wtatage_flt, selatage_flt = selatage_flt,
  Matage = Matage, fecatage = fecatage,
  F_rel = F_rel, Rseas_prop = Rseas_prop, birth_season = 1:N_morph,
  h = h, R0 = R0, 
  Fmult_range = c(0.001, 5)
)
msy_out$MSY
msy_out$SSBmsy
msy_out$Fmsy_byfleetseason

yc = SS_yield_curve(
  Fmult_vec = seq(0, 2 * msy_out$Fmsy_mult, length.out = 30),
  N_fleets = N_fleets, N_seas = N_seas, N_morph = N_morph,
  N_ages = N_ages,
  wtatage_flt = wtatage_flt, selatage_flt = selatage_flt,
  Matage = Matage, fecatage = fecatage,
  F_rel = F_rel, Rseas_prop = Rseas_prop, birth_season = 1:N_morph,
  h = h, R0 = R0
)
plot(yc$Fmult, yc$Yield, type = "l", xlab = "F multiplier", ylab = "Equilibrium yield")
abline(v = msy_out$Fmsy_mult, lty = 2)
