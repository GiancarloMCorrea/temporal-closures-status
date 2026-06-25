
# Define simulation parameters:

last_yrs = 3 # last N years for status quo and ref point estimation
n_yrs = 10 # number of projection years
n_days_yr = 364 # number of days in a year for the simulation
n_qtrs = 4 # number of quarters (or whatever) in a year
n_days_qtr = n_days_yr/n_qtrs # should be integer
dt = 1/n_days_yr # time step as frac year in proj period

# fleet categories (check data.ss file in each model)
fleet_cat = list("BET" = c(rep("PS", times = 4),
                           rep("BB", times = 5),
                           rep("LL", times = 6),
                           "OTH", "PS",
                           rep("LL", times = 3),
                           rep("OTH", times = 2)),
                 "YFT" = c(rep("PS", times = 4),
                           rep("BB", times = 5),
                           rep("LL", times = 6),
                           rep("OTH", times = 2), "PS", "OTH"),
                 "SKJ" = c(rep("PS", times = 4),
                           rep("BB", times = 5), "LL"))
